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

test('Seeding keeps the default Meru horogram colors', async ({ page }) => {
  await page.addInitScript(() => {
    Math.random = () => 0.99;
  });
  const formula = 'Hn = Hn-2 + Hn-1';
  await page.goto(`/meru-catalog?formula=${encodeURIComponent(formula)}`);
  await expect(page.locator('[data-visualizer-theme]'))
    .toHaveAttribute('data-visualizer-theme', 'terrain');
  const modal = page.locator('[data-wilson-modal]');
  await expect(modal.getByRole('button', {
    name: 'Share this formula',
    exact: true,
  })).toBeVisible();
  await expect(modal.locator('canvas')).toBeVisible();
  await page.waitForTimeout(1200);

  await modal.getByLabel('Seed', { exact: true }).fill('1, 1');
  await modal.getByLabel('Start index', { exact: true }).fill('0');
  await modal.getByRole('button', {
    name: 'Generate horogram',
    exact: true,
  }).click();
  await page.waitForTimeout(1200);

  const colors = await page.evaluate(() => {
    const canvas = document.querySelector('[data-wilson-modal] canvas');
    if (!canvas) return null;
    const { data } = canvas.getContext('2d')
      .getImageData(0, 0, canvas.width, canvas.height);
    const counts = {};
    for (let i = 0; i < data.length; i += 4) {
      const key = `${data[i]},${data[i + 1]},${data[i + 2]}`;
      counts[key] = (counts[key] || 0) + 1;
    }
    return counts;
  });
  expect(colors).not.toBeNull();
  expect(colors['255,135,60']).toBeGreaterThan(1000);
  expect(colors['0,140,255']).toBeGreaterThan(1000);
  expect(colors['0,135,60'] || 0).toBeLessThan(100);
  expect(colors['255,135,0'] || 0).toBeLessThan(100);
});

test('System presets remain linked to their Meru formulas', async ({ page }) => {
  const formula = 'Hn = Hn-17 + 3Hn-14';
  await page.goto(`/meru-catalog?formula=${encodeURIComponent(formula)}`);
  await expect(page.getByText('Synth presets for this formula', {
    exact: true,
  })).toBeVisible();
  await expect(page.getByText('Bouncy', { exact: true })).toBeVisible();
  await expect(page.getByText('FM Mallet', { exact: true })).toBeVisible();
});

test('near-integer growth ratios use the normalized ring list', async ({ page }) => {
  const formula = 'Hn = 2Hn-18 + 3Hn-1';
  await page.goto(`/meru-catalog?formula=${encodeURIComponent(formula)}`);
  const modal = page.locator('[data-wilson-modal]');
  await expect(modal.getByRole('button', {
    name: 'Share this formula',
    exact: true,
  })).toBeVisible();
  await expect(modal.getByText(/g = .* 10 MOS/)).toBeVisible();

  await modal.getByRole('button', {
    name: 'Generate horogram',
    exact: true,
  }).click();
  await expect(modal.getByRole('button', {
    name: 'Use converged horogram',
    exact: true,
  })).toBeVisible();
  await expect(modal.getByText(/g = .* 10 MOS/)).toBeVisible();
});
