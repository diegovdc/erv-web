const { test, expect } = require('./fixtures');

test('A loaded Meru scale can be reopened from the catalog', async ({ page }) => {
  const formula = 'Hn = Hn-2 + Hn-1';
  await page.goto(`/meru-catalog?formula=${encodeURIComponent(formula)}`);
  const modal = page.locator('[data-wilson-modal]');
  await expect(modal.getByRole('button', {
    name: 'Share this formula',
    exact: true,
  })).toBeVisible();

  const canvas = modal.locator('canvas');
  await expect(canvas).toBeVisible();
  await page.waitForTimeout(1200);
  const box = await canvas.boundingBox();
  if (!box) throw new Error('Meru horogram canvas has no bounding box');
  const radius = 150;
  const angle = 0.37;
  await page.mouse.click(
    box.x + box.width / 2 + radius * Math.cos(angle),
    box.y + box.height / 2 + radius * Math.sin(angle),
  );
  await expect(modal.getByText(/Loaded in MIDI:/)).toBeVisible();

  await modal.getByRole('button', { name: 'Close dialog', exact: true })
    .click();
  await expect(page.locator('[data-wilson-modal]')).toHaveCount(0);

  const reopen = page.getByTestId('meru-loaded-scale-open');
  await expect(reopen).toBeVisible();
  await expect(page.getByTestId('meru-loaded-scale-reopen'))
    .toContainText(formula);
  await reopen.click();
  await expect(page.locator('[data-wilson-modal]')).toBeVisible();
  await expect(page.locator('[data-wilson-modal]')
    .getByRole('heading', { name: formula, exact: true })).toBeVisible();
});
