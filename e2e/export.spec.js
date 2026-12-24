const fs = require('fs');
const { test, expect } = require('./fixtures');
const {
  openEditor,
  useEdo,
  useCustomRatios,
  addStep,
} = require('./helpers');

test.beforeEach(async ({ page }) => {
  await openEditor(page);
});

async function readDownload(download) {
  return fs.promises.readFile(await download.path(), 'utf8');
}

test('Exporting the current scale downloads a named .scl file', async ({ page }) => {
  await useEdo(page, { divisions: 12, period: 1200 });
  await page.getByRole('button', { name: 'Export scale', exact: true }).click();

  const modal = page.locator('[data-wilson-modal]');
  await expect(modal.getByRole('heading', {
    name: 'Export scale',
    exact: true,
  })).toBeVisible();

  const name = modal.getByRole('textbox', { name: 'SCL name', exact: true });
  const description = modal.getByRole('textbox', {
    name: 'Description',
    exact: true,
  });
  await expect(name).toHaveValue('scale.scl');
  await expect(description).toHaveValue('EDO 12 · period 1200c · 12 notes');

  await name.fill('my-scale');
  await description.fill('My description');

  const [download] = await Promise.all([
    page.waitForEvent('download'),
    modal.getByRole('button', { name: 'Download .scl', exact: true }).click(),
  ]);
  expect(download.suggestedFilename()).toBe('my-scale.scl');

  const content = await readDownload(download);
  expect(content).toMatch(/^! my-scale\.scl\n!\nMy description\n 12\n/);
  expect(content).toContain('\n2/1\n');
});

test('SCL export preserves small fractions and converts large ratios', async ({ page }) => {
  await useCustomRatios(page, { ratios: '1, 5/4, 1000001/1000000', period: '2' });
  await page.getByRole('button', { name: 'Export scale', exact: true }).click();
  const modal = page.locator('[data-wilson-modal]');
  await modal.getByRole('textbox', { name: 'Description', exact: true })
    .fill('Fraction test');

  const [download] = await Promise.all([
    page.waitForEvent('download'),
    modal.getByRole('button', { name: 'Download .scl', exact: true }).click(),
  ]);
  const content = await readDownload(download);

  expect(content).toContain('\n5/4\n');
  expect(content).toContain('\n0.001731');
  expect(content).not.toContain('1000001/1000000');
  expect(content).toContain('\n2/1\n');
  expect(content).not.toContain('\n1/1\n');
});

test('SCL + KBM export includes added notes in the supertuning', async ({ page }) => {
  await useCustomRatios(page, { ratios: '1, 5/4, 3/2', period: '2' });
  await addStep(page, 'Add notes');
  await page.getByLabel('Notes', { exact: true }).fill('7/4');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();
  await addStep(page, 'Select degrees');
  await page.getByLabel('Degrees', { exact: true }).fill('0, 2');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(2);

  await page.getByRole('button', { name: 'Export scale', exact: true }).click();
  const modal = page.locator('[data-wilson-modal]');
  await modal.getByRole('combobox', { name: 'Format', exact: true })
    .selectOption('scl-kbm');

  const description = modal.getByRole('textbox', {
    name: 'Description',
    exact: true,
  });
  await expect(description).toHaveValue(
    'Custom (ratios->scale) 1, 5/4, 3/2 · period 2 · 3 notes\n'
    + 'Added notes: 7/4',
  );
  await expect(modal.getByRole('textbox', {
    name: 'Mapping degrees',
    exact: true,
  })).toHaveValue('0, 2');

  await modal.getByRole('spinbutton', {
    name: 'Middle/reference note (MIDI)',
    exact: true,
  }).fill('69');
  await modal.getByRole('spinbutton', {
    name: 'Reference frequency (Hz)',
    exact: true,
  }).fill('440');

  const downloads = [];
  page.on('download', (download) => downloads.push(download));
  await modal.getByRole('button', {
    name: 'Download .scl + .kbm',
    exact: true,
  }).click();
  await expect.poll(() => downloads.length).toBe(2);

  const files = {};
  for (const download of downloads) {
    files[download.suggestedFilename()] = await readDownload(download);
  }
  expect(Object.keys(files).sort()).toEqual(['scale.kbm', 'scale.scl']);

  expect(files['scale.scl']).toContain('Added notes: 7/4');
  expect(files['scale.scl']).toContain('\n 4\n');
  expect(files['scale.kbm']).toContain('Added notes: 7/4');
  expect(files['scale.kbm']).toContain('\n69\n');
  expect(files['scale.kbm']).toContain('\n440\n');
  expect(files['scale.kbm']).toContain('\n0\n2\n! Made with');
});

test('Missing 1/1 prompts for and focuses a normalization step', async ({ page }) => {
  await useCustomRatios(page, { ratios: '3, 5/4', period: '2' });
  await page.getByRole('button', { name: 'Export scale', exact: true }).click();

  const modal = page.locator('[data-wilson-modal]');
  await modal.getByRole('button', { name: 'Download .scl', exact: true }).click();
  await expect(modal.getByRole('alert')).toContainText(
    'This scale has no 1/1 (period) note. Normalize the scale first.',
  );

  await modal.getByRole('button', {
    name: 'Add normalize step',
    exact: true,
  }).click();
  await expect(page.locator('[data-wilson-modal]')).toHaveCount(0);

  const noteSelect = page.getByRole('combobox', {
    name: 'Note to normalize',
    exact: true,
  });
  await expect(noteSelect).toBeVisible();
  await expect(noteSelect).toBeFocused();
  await noteSelect.selectOption('0');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();
  await expect(page.getByTestId('scale-ratios-entry').first())
    .toHaveText('0: 1 · 0.00c');

  await page.getByRole('button', { name: 'Export scale', exact: true }).click();
  const [download] = await Promise.all([
    page.waitForEvent('download'),
    page.locator('[data-wilson-modal]')
      .getByRole('button', { name: 'Download .scl', exact: true })
      .click(),
  ]);
  expect(download.suggestedFilename()).toBe('scale.scl');
});

test('SCL + KBM requires 1/1 in the final scale as well as the supertuning', async ({ page }) => {
  await useCustomRatios(page, { ratios: '1, 5/4, 3/2', period: '2' });
  await addStep(page, 'Select degrees');
  await page.getByLabel('Degrees', { exact: true }).fill('1, 2');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(2);

  await page.getByRole('button', { name: 'Export scale', exact: true }).click();
  const modal = page.locator('[data-wilson-modal]');
  await modal.getByRole('combobox', { name: 'Format', exact: true })
    .selectOption('scl-kbm');
  await modal.getByRole('button', {
    name: 'Download .scl + .kbm',
    exact: true,
  }).click();

  await expect(modal.getByRole('alert')).toContainText(
    'This scale has no 1/1 (period) note. Normalize the scale first.',
  );
  await expect(modal.getByRole('button', {
    name: 'Add normalize step',
    exact: true,
  })).toBeVisible();
});
