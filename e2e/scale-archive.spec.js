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
