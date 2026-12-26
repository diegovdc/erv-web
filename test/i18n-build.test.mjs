import { test } from 'node:test';
import assert from 'node:assert/strict';
import { generateCljs, parseCsv, validateCsv } from '../scripts/build-i18n.mjs';

test('CSV parsing handles commas, doubled quotes, embedded newlines, and UTF-8', () => {
  const csv = [
    'id,en,es,notes',
    'greeting,"Hello, world","Hola, mundo","said ""hi"""',
    'multiline,"Line one\nline two","Línea uno\nlínea dos",',
    '',
  ].join('\r\n');

  const records = parseCsv(`\uFEFF${csv}`);

  assert.deepEqual(records[0].fields, ['id', 'en', 'es', 'notes']);
  assert.deepEqual(records[1].fields, [
    'greeting',
    'Hello, world',
    'Hola, mundo',
    'said "hi"',
  ]);
  assert.equal(records[1].line, 2);
  assert.deepEqual(records[2].fields, [
    'multiline',
    'Line one\nline two',
    'Línea uno\nlínea dos',
    '',
  ]);
});

test('CSV validation accepts the header order and extra columns', () => {
  const result = validateCsv([
    'en,notes,id,es,unused',
    'Hello,note,test.greeting,Hola,extra',
    '',
  ].join('\n'));

  assert.deepEqual(result.errors, []);
  assert.deepEqual(result.rows.map(({ id, en, es }) => ({ id, en, es })), [
    { id: 'test.greeting', en: 'Hello', es: 'Hola' },
  ]);
});

test('CSV validation reports missing columns and malformed rows with line numbers', () => {
  const missing = validateCsv('id,en\nfoo,Foo\n');
  assert.equal(missing.errors.length, 1);
  assert.match(missing.errors[0].message, /missing required column "es"/);
  assert.equal(missing.errors[0].line, 1);

  const malformed = validateCsv([
    'id,en,es',
    'foo,Foo,',
    'Bad ID,Bad,Bad',
    'dup,One,One',
    'dup,Two,Two',
    '',
  ].join('\n'));
  assert.equal(malformed.errors.length, 3);
  assert.match(malformed.errors[0].message, /empty Spanish translation for id "foo"/);
  assert.match(malformed.errors[1].message, /invalid id "Bad ID"/);
  assert.match(malformed.errors[2].message, /duplicate id "dup"/);
  assert.equal(malformed.errors[0].line, 2);
  assert.equal(malformed.errors[2].line, 5);
});

test('CSV parsing rejects malformed quoting', () => {
  assert.throws(
    () => parseCsv('id,en,es\nfoo,"unterminated,Foo\n'),
    /unterminated quoted field/,
  );
  assert.throws(
    () => parseCsv('id,en,es\nfoo,"bad"trailing,Foo\n'),
    /unexpected character after a closing quote/,
  );
});

test('generated data is sorted, deterministic, and correctly escaped', () => {
  const rows = [
    { id: 'b.one', en: 'Line "x"\\\nñ', es: 'Línea "x"\\\nñ' },
    { id: 'a.one', en: 'Alpha', es: 'Alfa' },
  ];

  const output = generateCljs(rows);
  assert.equal(output, generateCljs([...rows].reverse()));
  assert.ok(output.includes('   {:a.one "Alpha"'));
  assert.ok(output.includes('    :b.one "Line \\"x\\"\\\\\\nñ"}'));
  assert.ok(output.includes('   {:a.one "Alfa"'));
  assert.ok(output.includes('    :b.one "Línea \\"x\\"\\\\\\nñ"}})'));
});
