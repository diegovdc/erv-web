import { test } from 'node:test';
import assert from 'node:assert/strict';
import { __test } from '../netlify/functions/share.mjs';

const {
  allocateShare,
  buildShortcode,
  collectionName,
  databaseName,
  normalizeKind,
  selectedEnvironment,
  shareHash,
  slugifyName,
} = __test;

function makeCollection(initialDocuments = []) {
  const documents = new Map(initialDocuments.map((document) => [document._id, document]));
  return {
    async findOne(query) {
      for (const document of documents.values()) {
        if (query._id !== undefined && document._id !== query._id) {
          continue;
        }
        if (query.shortcode !== undefined
            && document.shortcode !== query.shortcode) {
          continue;
        }
        return document;
      }
      return null;
    },
    async insertOne(document) {
      if (documents.has(document._id)) {
        const error = new Error('duplicate key');
        error.code = 11000;
        throw error;
      }
      documents.set(document._id, document);
      return { insertedId: document._id };
    },
    documents,
  };
}

test('environment and collection selection', () => {
  assert.equal(selectedEnvironment({ CONTEXT: 'production' }), 'prod');
  assert.equal(selectedEnvironment({ CONTEXT: 'deploy-preview' }), 'dev');
  assert.equal(selectedEnvironment({ CONTEXT: 'production', APP_ENV: 'dev' }), 'dev');
  assert.equal(selectedEnvironment({ CONTEXT: 'deploy-preview', APP_ENV: 'prod' }), 'prod');
  assert.equal(selectedEnvironment(
    { APP_ENV: 'dev' },
    { deploy: { context: 'production' } },
  ), 'prod');
  assert.equal(selectedEnvironment(
    { APP_ENV: 'prod' },
    { deploy: { context: 'deploy-preview' } },
  ), 'dev');
  assert.equal(collectionName('scale', 'dev'), 'scale_links_dev');
  assert.equal(collectionName('session', 'prod'), 'session_links_prod');
  assert.equal(databaseName({}), 'erv-web');
  assert.equal(databaseName({ MONGODB_DB: 'custom-db' }), 'custom-db');
});

test('hash and shortcode inputs', () => {
  assert.equal(normalizeKind('scale'), 'scale');
  assert.equal(normalizeKind('session'), 'session');
  assert.equal(normalizeKind('other'), null);
  assert.equal(slugifyName('My Scale / Test'), 'My-Scale-Test');
  assert.equal(slugifyName('', 'scale'), 'scale');

  const payload = 'encoded-scale-state';
  const hash = shareHash('scale', 'My Scale', payload);
  assert.match(hash, /^[0-9a-f]{64}$/);
  assert.notEqual(shareHash('scale', 'My Scale', payload),
    shareHash('scale', 'My Scale', `${payload}-changed`));
  assert.equal(buildShortcode('My Scale', hash.slice(0, 8), 'scale'),
    `My-Scale-${hash.slice(0, 8)}`);
});

test('share allocation uses an eight-character custom id and is idempotent', async () => {
  const collection = makeCollection();
  const first = await allocateShare(collection, {
    kind: 'scale',
    name: 'My Scale',
    payload: 'encoded-scale-state',
  });
  const second = await allocateShare(collection, {
    kind: 'scale',
    name: 'My Scale',
    payload: 'encoded-scale-state',
  });

  assert.equal(first.id.length, 8);
  assert.equal(first.shortcode, `My-Scale-${first.id}`);
  assert.deepEqual(second, first);
  assert.equal(collection.documents.size, 1);
});

test('shortcode hash extends when an id prefix is already used by different content', async () => {
  const kind = 'scale';
  const name = 'Colliding Scale';
  const payload = 'encoded-scale-state';
  const fullHash = shareHash(kind, name, payload);
  const collection = makeCollection([{
    _id: fullHash.slice(0, 8),
    kind,
    name: 'Different Scale',
    payload: 'different-state',
    shortcode: `Different-Scale-${fullHash.slice(0, 8)}`,
  }]);

  const result = await allocateShare(collection, { kind, name, payload });
  assert.equal(result.id.length, 12);
  assert.equal(result.shortcode, `Colliding-Scale-${result.id}`);
});
