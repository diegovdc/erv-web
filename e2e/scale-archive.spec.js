const { test, expect } = require('./fixtures');
const { openEditor, chooseGenerator } = require('./helpers');

test.beforeEach(async ({ page }) => {
  await openEditor(page);
});

test('Scale Archive filters, paginates, previews, and loads an exact scale', async ({ page }) => {
  await chooseGenerator(page, 'scale-archive');
  const modal = page.locator('[data-wilson-modal]');

  await expect(modal.getByRole('heading', { name: 'Scale Archive' })).toBeVisible();
  await expect(modal.getByTestId('scale-archive-count')).toHaveText('5343 scales');

  await expect(modal).toContainText('Page 1 of 535');
  await modal.getByRole('button', { name: 'Next page' }).click();
  await expect(modal).toContainText('Page 2 of 535');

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

test('Scale Archive mini browser commits keyboard selections and rotations', async ({
  page,
}) => {
  await page.locator('#editor-generator-type').selectOption('scale-archive');

  const mini = page.getByTestId('scale-archive-mini');
  await expect(mini).toBeVisible();

  await mini.getByLabel('Size', { exact: true }).fill('12');
  await mini.getByRole('combobox', { name: 'Rational?' })
    .selectOption({ label: 'Rational' });

  const select = mini.getByTestId('scale-archive-mini-select');
  await expect(select).toBeEnabled();
  await expect(select.locator('option', { hasText: 'fokker_12.scl' }))
    .toHaveCount(1);
  await expect(select.locator('option', { hasText: '12-17.scl' }))
    .toHaveCount(0);

  await select.selectOption('fokker_12.scl');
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

test('Scale Archive loads native-period non-rational scales and keeps ratios visible', async ({
  page,
}) => {
  await page.locator('#editor-generator-type').selectOption('scale-archive');

  const mini = page.getByTestId('scale-archive-mini');
  await mini.getByLabel('Size', { exact: true }).fill('22');
  await mini.getByRole('combobox', { name: 'Rational?' })
    .selectOption({ label: 'Non-rational' });
  await mini.getByTestId('scale-archive-mini-select')
    .selectOption('carlos_beta.scl');

  await expect(page.getByText(
    'Scale Archive carlos_beta.scl · 22 notes',
    { exact: true },
  )).toBeVisible();
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(22);
  await expect(page.getByTestId('scale-ratios-entry').first())
    .toHaveText('0: 1.000000 · 0.00c');
  await expect(page.locator('#editor-pitch-wheel canvas')).toBeVisible();
});
