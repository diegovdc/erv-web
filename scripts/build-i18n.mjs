import { readFile, writeFile } from 'node:fs/promises';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
export const csvPath = path.join(root, 'i18n', 'strings.csv');
export const outputPath = path.join(root, 'src', 'wilson_tunings', 'i18n_data.cljs');

const requiredColumns = ['id', 'en', 'es'];
const idPattern = /^[a-z][a-z0-9]*([._-][a-z0-9]+)*$/;

/**
 * Parse CSV using the RFC 4180 quoting rules.
 * Records include the physical line on which they start.
 */
export function parseCsv(text) {
  const source = text.charCodeAt(0) === 0xfeff ? text.slice(1) : text;
  const records = [];
  let fields = [];
  let field = '';
  let fieldWasQuoted = false;
  let justClosedQuote = false;
  let inQuotes = false;
  let line = 1;
  let recordLine = 1;
  let index = 0;

  function finishField() {
    fields.push(field);
    field = '';
    fieldWasQuoted = false;
    justClosedQuote = false;
  }

  function finishRecord() {
    finishField();
    records.push({ line: recordLine, fields });
    fields = [];
  }

  function finishLineBreak(length) {
    finishRecord();
    index += length;
    line += 1;
    recordLine = line;
  }

  while (index < source.length) {
    const character = source[index];

    if (inQuotes) {
      if (character === '"') {
        if (source[index + 1] === '"') {
          field += '"';
          index += 2;
          continue;
        }
        inQuotes = false;
        justClosedQuote = true;
        index += 1;
        continue;
      }
      field += character;
      if (character === '\n') line += 1;
      index += 1;
      continue;
    }

    if (justClosedQuote) {
      if (character === ',') {
        finishField();
        index += 1;
        continue;
      }
      if (character === '\r' || character === '\n') {
        const length = character === '\r' && source[index + 1] === '\n' ? 2 : 1;
        finishLineBreak(length);
        continue;
      }
      throw new Error(
        `unexpected character after a closing quote on line ${line}`,
      );
    }

    if (character === '"') {
      if (field.length > 0 || fieldWasQuoted) {
        throw new Error(`unexpected quote inside an unquoted field on line ${line}`);
      }
      fieldWasQuoted = true;
      inQuotes = true;
      index += 1;
      continue;
    }
    if (character === ',') {
      finishField();
      index += 1;
      continue;
    }
    if (character === '\r' || character === '\n') {
      const length = character === '\r' && source[index + 1] === '\n' ? 2 : 1;
      finishLineBreak(length);
      continue;
    }
    field += character;
    index += 1;
  }

  if (inQuotes) {
    throw new Error(`unterminated quoted field starting on line ${recordLine}`);
  }
  if (field.length > 0 || fieldWasQuoted || fields.length > 0 || justClosedQuote) {
    finishRecord();
  }
  return records;
}

function isBlankRecord(record) {
  return record.fields.every((field) => field.trim() === '');
}

/**
 * Parse and validate the CSV data. Returns both the rows ready for generation
 * and any validation errors.
 */
export function validateCsv(text) {
  const records = parseCsv(text).filter((record) => !isBlankRecord(record));
  if (records.length === 0) {
    return {
      errors: [{ line: 1, message: 'CSV file is empty or has no header row' }],
      rows: [],
    };
  }

  const [headerRecord, ...dataRecords] = records;
  const header = headerRecord.fields.map((name) => name.trim());
  const columns = new Map(header.map((name, index) => [name, index]));
  const errors = [];

  for (const column of requiredColumns) {
    if (!columns.has(column)) {
      errors.push({
        line: headerRecord.line,
        message: `missing required column "${column}"`,
      });
    }
  }
  if (errors.length > 0) {
    return { errors, rows: [] };
  }

  const seen = new Map();
  const rows = [];
  for (const record of dataRecords) {
    const value = (column) => {
      const columnIndex = columns.get(column);
      return record.fields[columnIndex] ?? '';
    };
    const id = value('id').trim();
    const en = value('en');
    const es = value('es');

    if (id === '') {
      errors.push({ line: record.line, message: 'empty id' });
    } else if (!idPattern.test(id)) {
      errors.push({
        line: record.line,
        message: `invalid id "${id}" (must match ${idPattern})`,
      });
    } else if (seen.has(id)) {
      errors.push({
        line: record.line,
        message: `duplicate id "${id}" (first used on line ${seen.get(id)})`,
      });
    } else {
      seen.set(id, record.line);
    }

    if (en.trim() === '') {
      errors.push({
        line: record.line,
        message: `empty English translation for id "${id || '<empty>'}"`,
      });
    }
    if (es.trim() === '') {
      errors.push({
        line: record.line,
        message: `empty Spanish translation for id "${id || '<empty>'}"`,
      });
    }
    rows.push({ id, en, es, line: record.line });
  }

  return { errors, rows };
}

function renderLocaleRows(rows, locale) {
  if (rows.length === 0) {
    return ['   {}'];
  }
  return rows.map((row, index) => {
    const prefix = index === 0 ? '   {' : '    ';
    const suffix = index === rows.length - 1 ? '}' : '';
    return `${prefix}:${row.id} ${JSON.stringify(row[locale])}${suffix}`;
  });
}

/**
 * Generate the CLJS data namespace from validated rows in a deterministic
 * order.
 */
export function generateCljs(rows) {
  const sorted = [...rows].sort((a, b) => {
    if (a.id < b.id) return -1;
    if (a.id > b.id) return 1;
    return 0;
  });
  const lines = [
    '(ns wilson-tunings.i18n-data',
    '  "Generated from i18n/strings.csv by `npm run i18n:build`',
    '  (scripts/build-i18n.mjs). Do not edit by hand.")',
    '',
    '(def strings',
    '  {:en',
    ...renderLocaleRows(sorted, 'en'),
    '   :es',
    ...renderLocaleRows(sorted, 'es'),
  ];
  lines[lines.length - 1] = lines[lines.length - 1].slice(0, -1) + '}}' + ')';
  return `${lines.join('\n')}\n`;
}

function relative(file) {
  return path.relative(root, file);
}

function printErrors(errors) {
  for (const error of errors) {
    console.error(`${relative(csvPath)}:${error.line}: ${error.message}`);
  }
}

export async function build({ check = false } = {}) {
  let csv;
  try {
    csv = await readFile(csvPath, 'utf8');
  } catch (error) {
    console.error(`Could not read ${relative(csvPath)}: ${error.message}`);
    return 1;
  }

  let result;
  try {
    result = validateCsv(csv);
  } catch (error) {
    console.error(`${relative(csvPath)}: ${error.message}`);
    return 1;
  }
  if (result.errors.length > 0) {
    printErrors(result.errors);
    return 1;
  }

  const generated = generateCljs(result.rows);
  if (check) {
    let current;
    try {
      current = await readFile(outputPath, 'utf8');
    } catch (error) {
      console.error(`Could not read ${relative(outputPath)}: ${error.message}`);
      return 1;
    }
    if (current !== generated) {
      console.error(
        `${relative(outputPath)} is out of date; run \`npm run i18n:build\`.`,
      );
      return 1;
    }
    console.log('i18n data is up to date.');
    return 0;
  }

  await writeFile(outputPath, generated, 'utf8');
  console.log(`Generated ${relative(outputPath)} from ${relative(csvPath)}.`);
  return 0;
}

async function main(argv) {
  if (argv.length > 1 || (argv.length === 1 && argv[0] !== '--check')) {
    console.error('Usage: node scripts/build-i18n.mjs [--check]');
    return 2;
  }
  return build({ check: argv[0] === '--check' });
}

if (process.argv[1]
    && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  main(process.argv.slice(2)).then((code) => {
    process.exitCode = code;
  }).catch((error) => {
    console.error(error.message);
    process.exitCode = 1;
  });
}
