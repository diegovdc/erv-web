const crypto = require('crypto');
const { MongoClient } = require('mongodb');

const DEFAULT_DB = 'erv-web';
const MAX_PAYLOAD_LENGTH = 5_000_000;
const HASH_LENGTHS = [8, 12, 16, 32, 64];
const COLLECTION_BASES = {
  scale: 'scale_links',
  session: 'session_links',
};

let clientPromise = null;
const indexedCollections = new Set();

function jsonResponse(statusCode, body) {
  return {
    statusCode,
    headers: {
      'Content-Type': 'application/json; charset=utf-8',
      'Cache-Control': 'no-store',
    },
    body: JSON.stringify(body),
  };
}

function normalizeKind(kind) {
  return kind === 'scale' || kind === 'session' ? kind : null;
}

function selectedEnvironment(env = process.env) {
  const appEnv = String(env.APP_ENV || '').toLowerCase();
  if (appEnv === 'prod' || appEnv === 'production') {
    return 'prod';
  }
  if (appEnv === 'dev' || appEnv === 'development') {
    return 'dev';
  }
  return env.CONTEXT === 'production' ? 'prod' : 'dev';
}

function collectionName(kind, environment) {
  return `${COLLECTION_BASES[kind]}_${environment}`;
}

function databaseName(env = process.env) {
  return String(env.MONGODB_DB || '').trim() || DEFAULT_DB;
}

function slugifyName(name, fallback = 'share') {
  const slug = String(name || '')
    .normalize('NFKD')
    .replace(/[\u0300-\u036f]/g, '')
    .replace(/[^A-Za-z0-9]+/g, '-')
    .replace(/^-+|-+$/g, '')
    .slice(0, 64);
  return slug || fallback;
}

function shareHash(kind, name, payload) {
  return crypto
    .createHash('sha256')
    .update(kind)
    .update('\0')
    .update(name)
    .update('\0')
    .update(payload)
    .digest('hex');
}

function buildShortcode(name, hash, kind) {
  return `${slugifyName(name, kind)}-${hash}`;
}

async function getDatabase(env = process.env) {
  const uri = String(env.MONGODB_URI || '').trim();
  if (!uri) {
    throw new Error('MONGODB_URI is not configured');
  }
  if (!clientPromise) {
    clientPromise = new MongoClient(uri, {
      serverSelectionTimeoutMS: 15000,
    })
      .connect()
      .catch((error) => {
        clientPromise = null;
        throw error;
      });
  }
  const client = await clientPromise;
  return {
    client,
    db: client.db(databaseName(env)),
    dbName: databaseName(env),
  };
}

async function getCollection(kind, environment = selectedEnvironment()) {
  const { db, dbName } = await getDatabase();
  const name = collectionName(kind, environment);
  const collection = db.collection(name);
  const indexKey = `${dbName}.${name}`;
  if (!indexedCollections.has(indexKey)) {
    await collection.createIndex(
      { shortcode: 1 },
      { unique: true, name: 'shortcode_unique' },
    );
    indexedCollections.add(indexKey);
  }
  return collection;
}

async function allocateShare(collection, { kind, name, payload }) {
  const fullHash = shareHash(kind, name, payload);
  for (const length of HASH_LENGTHS) {
    const id = fullHash.slice(0, length);
    const shortcode = buildShortcode(name, id, kind);
    const existing = await collection.findOne({ _id: id });
    if (existing) {
      if (existing.kind === kind
          && existing.name === name
          && existing.payload === payload) {
        return { id: existing._id, shortcode: existing.shortcode };
      }
      continue;
    }

    const document = {
      _id: id,
      kind,
      name,
      slug: slugifyName(name, kind),
      payload,
      shortcode,
      createdAt: new Date(),
    };
    try {
      await collection.insertOne(document);
      return { id, shortcode };
    } catch (error) {
      if (error && error.code === 11000) {
        const conflicting = await collection.findOne({ _id: id });
        if (conflicting
            && conflicting.kind === kind
            && conflicting.name === name
            && conflicting.payload === payload) {
          return { id: conflicting._id, shortcode: conflicting.shortcode };
        }
        continue;
      }
      throw error;
    }
  }
  throw new Error('Unable to allocate a unique share id');
}

async function findShareByShortcode(shortcode, environment = selectedEnvironment()) {
  const { db } = await getDatabase();
  const matches = [];
  for (const kind of ['scale', 'session']) {
    const collection = db.collection(collectionName(kind, environment));
    const document = await collection.findOne({ shortcode });
    if (document) {
      matches.push({ kind, document });
    }
  }
  return matches;
}

function parseBody(event) {
  if (!event.body) {
    return {};
  }
  const body = event.isBase64Encoded
    ? Buffer.from(event.body, 'base64').toString('utf8')
    : event.body;
  return JSON.parse(body);
}

async function handler(event) {
  try {
    const method = String(event.httpMethod || 'GET').toUpperCase();
    const environment = selectedEnvironment();

    if (method === 'POST') {
      let body;
      try {
        body = parseBody(event);
      } catch (error) {
        return jsonResponse(400, { error: 'Invalid JSON body' });
      }

      const kind = normalizeKind(body.kind);
      const name = String(body.name || '').trim();
      const payload = body.payload;

      if (!kind) {
        return jsonResponse(400, { error: 'kind must be scale or session' });
      }
      if (!name) {
        return jsonResponse(400, { error: 'name is required' });
      }
      if (typeof payload !== 'string'
          || payload.length === 0
          || payload.length > MAX_PAYLOAD_LENGTH) {
        return jsonResponse(400, { error: 'payload is invalid' });
      }

      const collection = await getCollection(kind, environment);
      const result = await allocateShare(collection, { kind, name, payload });
      return jsonResponse(200, {
        id: result.id,
        shortcode: result.shortcode,
        kind,
        name,
      });
    }

    if (method === 'GET') {
      const shortcode = event.queryStringParameters
        && event.queryStringParameters.shortcode;
      if (!shortcode) {
        return jsonResponse(400, { error: 'shortcode is required' });
      }

      const matches = await findShareByShortcode(shortcode, environment);
      if (matches.length === 0) {
        return jsonResponse(404, { error: 'Share not found' });
      }
      if (matches.length > 1) {
        return jsonResponse(409, { error: 'Share shortcode is ambiguous' });
      }

      const { kind, document } = matches[0];
      return jsonResponse(200, {
        id: document._id,
        shortcode: document.shortcode,
        kind,
        name: document.name,
        payload: document.payload,
      });
    }

    return jsonResponse(405, { error: 'Method not allowed' });
  } catch (error) {
    const message = error && error.message
      ? String(error.message).replace(/mongodb:\/\/[^\s]+/g, 'mongodb://<redacted>')
      : 'Unknown error';
    console.error('share function error:', message);
    return jsonResponse(500, { error: 'Share service unavailable' });
  }
}

exports.handler = handler;
exports.__test = {
  HASH_LENGTHS,
  allocateShare,
  buildShortcode,
  collectionName,
  databaseName,
  normalizeKind,
  selectedEnvironment,
  shareHash,
  slugifyName,
};
