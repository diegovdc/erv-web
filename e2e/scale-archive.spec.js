const fs = require('fs');
const { test, expect } = require('./fixtures');
const { openEditor, chooseGenerator } = require('./helpers');

test.beforeEach(async ({ page }) => {
  await openEditor(page);
});

async function readDownload(download) {
  return fs.promises.readFile(await download.path(), 'utf8');
}

const fokker12Original = [
  '! fokker_12.scl',
  '!',
  "Fokker's 7-limit 12-tone just scale",
  ' 12',
  '!',
  ' 15/14',
  ' 9/8',
  ' 7/6',
  ' 5/4',
  ' 4/3',
  ' 45/32',
  ' 3/2',
  ' 45/28',
  ' 5/3',
  ' 7/4',
  ' 15/8',
  ' 2/1',
  '',
].join('\r\n');

test('Scale Archive filters, paginates, previews, and loads an exact scale', async ({ page }) => {
  await chooseGenerator(page, 'scale-archive');
  const modal = page.locator('[data-wilson-modal]');

  await expect(modal.getByRole('heading', { name: 'Scale Archive' })).toBeVisible();
  await modal.getByTestId('scale-archive-archive')
    .selectOption('scala-archive');
  await expect(modal.getByTestId('scale-archive-count')).toHaveText('5353 scales');

  await expect(modal).toContainText('Page 1 of 536');
  await modal.getByRole('button', { name: 'Next page' }).click();
  await expect(modal).toContainText('Page 2 of 536');

  await modal.getByLabel('Size', { exact: true }).fill('12');
  await modal.getByRole('combobox', { name: 'Rational?', exact: true })
    .selectOption({ label: 'Rational' });
  await modal.getByLabel('Description', { exact: true }).fill('Fokker');
  await modal.getByLabel('File name', { exact: true }).fill('fokker_12.scl');

  await expect(modal.getByTestId('scale-archive-count')).toHaveText('1 scale');
  await expect(modal).toContainText('Page 1 of 1');

  const row = modal.getByTestId('scale-archive-row');
  await expect(row).toContainText('Fokker\'s 7-limit 12-tone just scale');
  await expect(row).toContainText('fokker_12.scl');
  await expect(row).toContainText('15/14');

  await modal.getByRole('button', { name: 'Preview fokker_12.scl' }).click();
  const detail = modal.getByTestId('scale-archive-detail');
  await expect(detail).toContainText('Fokker\'s 7-limit 12-tone just scale');
  const preview = modal.getByTestId('scale-archive-preview');
  await expect(preview.locator('table tbody tr')).toHaveCount(12);
  await expect(preview).toContainText('15/14');
  await expect(preview).toContainText('3/2');

  await modal.getByRole('button', { name: 'Use this scale' }).click();
  await expect(page.locator('[data-wilson-modal]')).toHaveCount(0);
  await expect(page.getByText(
    'Scale Archive fokker_12.scl · 12 notes',
    { exact: true },
  )).toBeVisible();
});

test('Scale Archive picker requires an archive and switches datasets', async ({ page }) => {
  await chooseGenerator(page, 'scale-archive');
  const modal = page.locator('[data-wilson-modal]');
  const archiveSelect = modal.getByTestId('scale-archive-archive');

  await expect(modal.getByRole('heading', { name: 'Scale Archive' })).toBeVisible();
  await expect(archiveSelect).toHaveValue('');
  await expect(modal.getByText('Choose an archive first', { exact: true }))
    .toBeVisible();
  await expect(modal.getByTestId('scale-archive-count')).toHaveCount(0);

  await archiveSelect.selectOption('semantic-danielou-53');
  await expect(modal.getByTestId('scale-archive-count')).toHaveText('183 scales');
  await expect(modal).toContainText('Page 1 of 19');
  await modal.getByLabel('File name', { exact: true }).fill('semantic-12.scl');
  await expect(modal.getByTestId('scale-archive-count')).toHaveText('1 scale');
  await expect(modal.getByTestId('scale-archive-row'))
    .toContainText('semantic-12.scl');

  await modal.getByTestId('scale-archive-clear-filters').click();
  await archiveSelect.selectOption('narenratan-scale-library');
  await expect(modal.getByTestId('scale-archive-count')).toHaveText('4550 scales');
  await modal.getByLabel('File name', { exact: true }).fill('12_prism.scl');
  await expect(modal.getByTestId('scale-archive-count')).toHaveText('1 scale');
  await expect(modal.getByTestId('scale-archive-row'))
    .toContainText('12_prism.scl');
});

test('Scale Archive favorites are remembered and can be filtered', async ({ page }) => {
  await chooseGenerator(page, 'scale-archive');
  const modal = page.locator('[data-wilson-modal]');
  await expect(modal.getByRole('heading', { name: 'Scale Archive' })).toBeVisible();
  await modal.getByTestId('scale-archive-archive')
    .selectOption('scala-archive');
  await modal.getByLabel('File name', { exact: true }).fill('fokker_12.scl');

  const row = modal.getByTestId('scale-archive-row');
  await expect(row).toHaveCount(1);
  const favorite = row.getByTestId('scale-archive-favorite');
  await expect(favorite).toHaveAttribute('aria-pressed', 'false');
  await favorite.click();
  await expect(favorite).toHaveAttribute('aria-pressed', 'true');

  const favoritesOnly = modal.getByTestId('scale-archive-filter-favorites');
  await favoritesOnly.click();
  await expect(favoritesOnly).toBeChecked();
  await modal.getByLabel('File name', { exact: true }).fill('');
  await expect(modal.getByTestId('scale-archive-count')).toHaveText('1 scale');
  await expect(modal.getByTestId('scale-archive-row')).toHaveCount(1);

  await page.reload();
  await expect(page.locator('#editor-generator-type')).toBeVisible();
  await chooseGenerator(page, 'scale-archive');
  const reopened = page.locator('[data-wilson-modal]');
  await expect(reopened.getByRole('heading', { name: 'Scale Archive' }))
    .toBeVisible();
  await reopened.getByTestId('scale-archive-archive')
    .selectOption('scala-archive');
  await reopened.getByLabel('File name', { exact: true }).fill('fokker_12.scl');
  const reopenedRow = reopened.getByTestId('scale-archive-row');
  await expect(reopenedRow).toHaveCount(1);
  await expect(reopenedRow.getByTestId('scale-archive-favorite'))
    .toHaveAttribute('aria-pressed', 'true');
  const reopenedFavoritesOnly = reopened
    .getByTestId('scale-archive-filter-favorites');
  await reopenedFavoritesOnly.click();
  await expect(reopenedFavoritesOnly).toBeChecked();
  await reopened.getByLabel('File name', { exact: true }).fill('');
  await expect(reopened.getByTestId('scale-archive-count')).toHaveText('1 scale');
});

test('Scale Archive mini browser commits keyboard selections and rotations', async ({
  page,
}) => {
  await page.locator('#editor-generator-type').selectOption('scale-archive');

  const mini = page.getByTestId('scale-archive-mini');
  await expect(mini).toBeVisible();

  await mini.getByTestId('scale-archive-mini-archive')
    .selectOption('scala-archive');
  await mini.getByLabel('Size', { exact: true }).fill('12');
  await mini.getByRole('combobox', { name: 'Rational?' })
    .selectOption({ label: 'Rational' });

  const select = mini.getByTestId('scale-archive-mini-select');
  await expect(select).toBeEnabled();
  await expect(select.locator('option', { hasText: 'fokker_12.scl' }))
    .toHaveCount(1);
  await expect(select.locator('option', { hasText: '12-17.scl' }))
    .toHaveCount(0);

  await select.selectOption({ label: 'fokker_12.scl' });
  await expect(mini).toContainText("Fokker's 7-limit 12-tone just scale");
  await expect(page.getByText(
    'Scale Archive fokker_12.scl · 12 notes',
    { exact: true },
  )).toBeVisible();

  await select.focus();
  await page.keyboard.press('ArrowDown');
  await expect(page.getByText(
    'Scale Archive fokker_12a.scl · 12 notes',
    { exact: true },
  )).toBeVisible();

  await page.keyboard.press('ArrowUp');
  await expect(page.getByText(
    'Scale Archive fokker_12.scl · 12 notes',
    { exact: true },
  )).toBeVisible();

  await page.keyboard.press('ArrowRight');
  await expect(mini.getByTestId('scale-archive-mini-rotation'))
    .toHaveValue('1');
  await expect(page.getByText(
    'Scale Archive fokker_12.scl · 12 notes · rotation 1',
    { exact: true },
  )).toBeVisible();

  await page.keyboard.press('ArrowLeft');
  await expect(mini.getByTestId('scale-archive-mini-rotation'))
    .toHaveValue('0');
  await expect(page.getByText(
    'Scale Archive fokker_12.scl · 12 notes',
    { exact: true },
  )).toBeVisible();

  await mini.getByTestId('scale-archive-mini-rotation').fill('3');
  await expect(page.getByText(
    'Scale Archive fokker_12.scl · 12 notes · rotation 3',
    { exact: true },
  )).toBeVisible();
});

test('Scale Archive mini browser switches archives before choosing a tuning', async ({
  page,
}) => {
  await page.locator('#editor-generator-type').selectOption('scale-archive');
  const mini = page.getByTestId('scale-archive-mini');
  const archiveSelect = mini.getByTestId('scale-archive-mini-archive');
  const select = mini.getByTestId('scale-archive-mini-select');

  await expect(archiveSelect).toHaveValue('');
  await expect(select).toBeDisabled();
  await mini.getByLabel('Size', { exact: true }).fill('12');
  await expect(select).toBeDisabled();

  await archiveSelect.selectOption('semantic-danielou-53');
  await expect(select).toBeEnabled({ timeout: 15_000 });
  await expect(select.locator('option', { hasText: 'semantic-12.scl' }))
    .toHaveCount(1);
  await expect(select.locator('option', { hasText: 'fokker_12.scl' }))
    .toHaveCount(0);
  await select.selectOption({ label: 'semantic-12.scl' });
  await expect(page.getByText(
    'Scale Archive semantic-12.scl · 12 notes',
    { exact: true },
  )).toBeVisible();

  await archiveSelect.selectOption('narenratan-scale-library');
  await expect(select).toBeEnabled({ timeout: 15_000 });
  await expect(select.locator('option', { hasText: '12_prism.scl' }))
    .toHaveCount(1);
  await expect(select.locator('option', { hasText: 'semantic-12.scl' }))
    .toHaveCount(0);
  await select.selectOption({ label: '12_prism.scl' });
  await expect(page.getByText(
    'Scale Archive 12_prism.scl · 12 notes',
    { exact: true },
  )).toBeVisible();
});

test('Scale Archive mini browser can favorite the selected scale', async ({
  page,
}) => {
  await page.locator('#editor-generator-type').selectOption('scale-archive');
  const mini = page.getByTestId('scale-archive-mini');
  await mini.getByTestId('scale-archive-mini-archive')
    .selectOption('scala-archive');
  await mini.getByLabel('Size', { exact: true }).fill('12');
  await mini.getByRole('combobox', { name: 'Rational?' })
    .selectOption({ label: 'Rational' });

  const select = mini.getByTestId('scale-archive-mini-select');
  await select.selectOption({ label: 'fokker_12.scl' });
  const favorite = mini.getByTestId('scale-archive-mini-favorite');
  await expect(favorite).toHaveAttribute('aria-pressed', 'false');
  await favorite.click();
  await expect(favorite).toHaveAttribute('aria-pressed', 'true');

  const favoritesOnly = mini.getByTestId('scale-archive-mini-favorites-only');
  await favoritesOnly.click();
  await expect(favoritesOnly).toBeChecked();
  await expect(select.locator('option', { hasText: 'fokker_12.scl' }))
    .toHaveCount(1);
  await expect(select.locator('option')).toHaveCount(2);
});

test('unnamed Scala scales are listed and selected by ID', async ({ page }) => {
  await page.locator('#editor-generator-type').selectOption('scale-archive');
  const mini = page.getByTestId('scale-archive-mini');
  await mini.getByTestId('scale-archive-mini-archive')
    .selectOption('scala-archive');
  await mini.getByLabel('Size', { exact: true }).fill('31');
  await mini.getByRole('combobox', { name: 'Rational?' })
    .selectOption({ label: 'Non-rational' });

  const id = '0a804292e6a50147418dbcb0863c0448f62c07306414768ad737712a17f87933';
  const select = mini.getByTestId('scale-archive-mini-select');
  await expect(select).toBeEnabled({ timeout: 15_000 });
  await expect(select.locator('option', { hasText: id })).toHaveCount(1);
  await select.selectOption({ label: id });
  await expect(page.getByText(
    `Scale Archive ${id} · 31 notes`,
    { exact: true },
  )).toBeVisible();
});

test('Scale Archive loads native-period non-rational scales and keeps ratios visible', async ({
  page,
}) => {
  await page.locator('#editor-generator-type').selectOption('scale-archive');

  const mini = page.getByTestId('scale-archive-mini');
  await mini.getByTestId('scale-archive-mini-archive')
    .selectOption('scala-archive');
  await mini.getByLabel('Size', { exact: true }).fill('22');
  await mini.getByRole('combobox', { name: 'Rational?' })
    .selectOption({ label: 'Non-rational' });
  await mini.getByTestId('scale-archive-mini-select')
    .selectOption({ label: 'carlos_beta.scl' });

  await expect(page.getByText(
    'Scale Archive carlos_beta.scl · 22 notes',
    { exact: true },
  )).toBeVisible();
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(22);
  await expect(page.getByTestId('scale-ratios-entry').first())
    .toHaveText('0: 1.000000 · 0.00c');
  await expect(page.locator('#editor-pitch-wheel canvas')).toBeVisible();
});

test('exports an untouched archive scale from the original file', async ({
  page,
}) => {
  await page.locator('#editor-generator-type').selectOption('scale-archive');
  const mini = page.getByTestId('scale-archive-mini');
  await mini.getByTestId('scale-archive-mini-archive')
    .selectOption('scala-archive');
  await mini.getByLabel('Size', { exact: true }).fill('12');
  await mini.getByRole('combobox', { name: 'Rational?' })
    .selectOption({ label: 'Rational' });
  await mini.getByTestId('scale-archive-mini-select')
    .selectOption({ label: 'fokker_12.scl' });

  await expect(page.getByText(
    'Scale Archive fokker_12.scl · 12 notes',
    { exact: true },
  )).toBeVisible();

  await page.getByRole('button', { name: 'Export scale', exact: true }).click();
  const modal = page.locator('[data-wilson-modal]');
  const name = modal.getByRole('textbox', { name: 'SCL name', exact: true });
  await expect(name).toHaveValue('fokker_12.scl');

  const [download] = await Promise.all([
    page.waitForEvent('download'),
    modal.getByRole('button', { name: 'Download .scl', exact: true }).click(),
  ]);
  expect(download.suggestedFilename()).toBe('fokker_12.scl');
  expect(await readDownload(download)).toBe(fokker12Original);
});

test('regenerates an archive scale after rotation', async ({ page }) => {
  await page.locator('#editor-generator-type').selectOption('scale-archive');
  const mini = page.getByTestId('scale-archive-mini');
  await mini.getByTestId('scale-archive-mini-archive')
    .selectOption('scala-archive');
  await mini.getByLabel('Size', { exact: true }).fill('12');
  await mini.getByRole('combobox', { name: 'Rational?' })
    .selectOption({ label: 'Rational' });
  await mini.getByTestId('scale-archive-mini-select')
    .selectOption({ label: 'fokker_12.scl' });
  await mini.getByTestId('scale-archive-mini-rotation').fill('1');
  await expect(page.getByText(
    'Scale Archive fokker_12.scl · 12 notes · rotation 1',
    { exact: true },
  )).toBeVisible();

  await page.getByRole('button', { name: 'Export scale', exact: true }).click();
  const modal = page.locator('[data-wilson-modal]');
  const [download] = await Promise.all([
    page.waitForEvent('download'),
    modal.getByRole('button', { name: 'Download .scl', exact: true }).click(),
  ]);
  const content = await readDownload(download);
  expect(content).not.toBe(fokker12Original);
  expect(content).not.toContain('\r\n');
  expect(content).toContain(
    'Scale Archive fokker_12.scl · 12 notes · rotation 1',
  );
});
