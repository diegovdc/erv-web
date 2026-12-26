const { test, expect } = require('./fixtures');

const MOS_PAGES = [
  { name: 'MOS', path: '/moments-of-symmetry' },
  { name: 'MOS v2', path: '/moments-of-symmetry-v2' },
];

async function calculate(page, path) {
  await page.goto(path);
  await page.getByRole('button', { name: 'Calculate', exact: true }).click();
  await expect(page.getByRole('radio', { name: 'Horogram' })).toBeChecked();
  const host = page.getByTestId('mos-horogram');
  await expect(host.locator('canvas')).toBeVisible();
  return host;
}

for (const { name, path } of MOS_PAGES) {
  test(`${name} defaults to horogram and switches to compact tables`, async ({ page }) => {
    await calculate(page, path);
    await expect(page.locator('table.ui-table')).toHaveCount(0);

    await page.getByRole('radio', { name: 'Table' }).click();
    await expect(page.getByRole('radio', { name: 'Table' })).toBeChecked();
    await expect(page.getByTestId('mos-horogram')).toHaveCount(0);
    await expect(page.locator('table.ui-table.ui-table--compact')).toHaveCount(6);
    await expect(page.getByRole('button', {
      name: 'Generate Secondary MOS',
      exact: true,
    })).toHaveCount(6);
    await expect(page.getByRole('button', {
      name: 'Marwa Permutations',
      exact: true,
    })).toHaveCount(6);

    await page.getByRole('radio', { name: 'Horogram' }).click();
    await expect(page.getByTestId('mos-horogram').locator('canvas')).toBeVisible();
  });
}

for (const { name, path } of MOS_PAGES) {
  test(`${name} ring selection offers and runs Secondary MOS and Marwa actions`, async ({ page }) => {
    const host = await calculate(page, path);
    await host.scrollIntoViewIfNeeded();
    await page.waitForTimeout(750);

    const box = await host.boundingBox();
    if (!box) throw new Error('MOS horogram has no bounding box');
    await page.mouse.click(
      box.x + box.width / 2 + 140,
      box.y + box.height / 2,
    );

    const selected = page.getByTestId('mos-pattern');
    await expect(selected).toBeVisible();
    const selectedText = await selected.textContent();
    const pattern = selectedText.match(/\[([^\]]+)\]/);
    if (!pattern) throw new Error(`Unexpected selected ring label: ${selectedText}`);
    const patternText = pattern[1].replace(/\s+/g, '');

    await expect(page.getByRole('button', {
      name: 'Generate Secondary MOS',
      exact: true,
    })).toBeVisible();
    await expect(page.getByRole('button', {
      name: 'Marwa Permutations',
      exact: true,
    })).toBeVisible();

    const canvasBox = await host.boundingBox();
    const patternBox = await page.getByTestId('mos-pattern').boundingBox();
    const actionsBox = await page.getByTestId('mos-ring-actions').boundingBox();
    expect(canvasBox.width).toBe(500);
    expect(canvasBox.height).toBe(500);
    expect(patternBox.y + patternBox.height).toBeLessThanOrEqual(canvasBox.y);
    expect(actionsBox.y + actionsBox.height).toBeLessThanOrEqual(canvasBox.y);

    await page.getByRole('button', {
      name: 'Generate Secondary MOS',
      exact: true,
    }).click();
    await expect(page.getByText('Viewing data for:')).toBeVisible();

    await page.getByRole('button', {
      name: 'Marwa Permutations',
      exact: true,
    }).click();
    await expect(page).toHaveURL(/\/marwa-permutations$/);
    await expect(page.locator('#marwa-input-scale')).toHaveValue(patternText);
  });
}

for (const { name, path } of MOS_PAGES) {
  test(`${name} table rows select a pattern and keep their action buttons`, async ({ page }) => {
    await calculate(page, path);
    await page.getByRole('radio', { name: 'Table' }).click();
    const rows = page.locator('table.ui-table tbody tr');
    await expect(rows).toHaveCount(6);

    await rows.nth(1).locator('td').first().click();
    await expect(page.getByRole('button', {
      name: 'Generate Secondary MOS',
      exact: true,
    })).toHaveCount(6);
    await expect(page.getByRole('button', {
      name: 'Marwa Permutations',
      exact: true,
    })).toHaveCount(6);

    await page.getByRole('button', {
      name: 'Generate Secondary MOS',
      exact: true,
    }).nth(1).click();
    await expect(page.getByText('Viewing data for:')).toBeVisible();

    await page.getByRole('radio', { name: 'Horogram' }).click();
    await expect(page.getByTestId('mos-pattern')).toContainText('[5, 7]');
  });
}

test('CPS scale and analysis tables use the shared table class', async ({ page }) => {
  await page.goto('/cps');
  await page.getByRole('button', { name: 'Generate CPS' }).click();
  const tables = page.locator('table.ui-table');
  await expect(tables).toHaveCount(2);
  await expect(tables.nth(0).locator('thead th')).toHaveCount(4);
  await expect(tables.nth(1).locator('thead th')).toHaveCount(3);
});
