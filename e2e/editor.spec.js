const { test, expect } = require('./fixtures');
const {
  openEditor,
  chooseGenerator,
  generateEdo,
  prepareTransformer,
} = require('./helpers');

test.beforeEach(async ({ page }) => {
  await openEditor(page);
});

test('generator menu exposes EDO, Ratio MOS, CPS, and Meru', async ({ page }) => {
  await expect(page.locator('#editor-generator-type option'))
    .toHaveText(['EDO', 'Ratio MOS', 'CPS', 'Meru']);
  await expect(page.locator('#editor-generator-type option[value="mos"]'))
    .toHaveCount(0);
});

test('EDO uses divisions and period in cents', async ({ page }) => {
  const modal = await generateEdo(page, { divisions: 31, period: 700 });

  await expect(modal.locator('table tbody tr')).toHaveCount(31);
  await expect(modal.locator('table tbody tr').nth(1)).toContainText('22.5806');

  const testNote = modal.getByRole('button', { name: 'Test note' });
  await expect(testNote).toBeDisabled();
  await modal.getByRole('button', { name: 'Preview scale' }).click();
  await expect(testNote).toBeEnabled();
  await expect(modal).toContainText('Preview loaded into MIDI.');

  await modal.getByRole('button', { name: 'Use this scale' }).click();
  await expect(page.locator('[data-wilson-modal]')).toHaveCount(0);
  await expect(page.getByText('EDO 31 · period 700c · 31 notes', { exact: true }))
    .toBeVisible();
});

test('Ratio MOS shows L:s in cents and commits the selected scale', async ({ page }) => {
  await chooseGenerator(page, 'ratio-mos');
  const modal = page.locator('[data-wilson-modal]');

  await modal.getByRole('button', { name: 'Generate Ratio MOS' }).click();

  const scaleSelect = modal.getByRole('combobox', {
    name: 'Scale',
    exact: true,
  });
  await expect(scaleSelect.locator('option')).toHaveCount(10);
  await expect(scaleSelect.locator('option').first())
    .toHaveText('2 - 1L1s - L:s 203.9c');

  await scaleSelect.selectOption({ label: '12 - 5L7s - L:s 23.5c' });
  await expect(modal.locator('table tbody tr')).toHaveCount(12);

  const testNote = modal.getByRole('button', { name: 'Test note' });
  await expect(testNote).toBeDisabled();
  await modal.getByRole('button', { name: 'Preview scale' }).click();
  await expect(testNote).toBeEnabled();

  await modal.getByRole('button', { name: 'Use this scale' }).click();
  await expect(page.getByText(
    'Ratio MOS 3/2 · period 2 · 12 - 5L7s - L:s 23.5c',
    { exact: true },
  )).toBeVisible();
});

test('CPS preview controls load the preview without committing early', async ({ page }) => {
  await chooseGenerator(page, 'cps');
  const modal = page.locator('[data-wilson-modal]');

  await modal.getByRole('button', { name: 'Generate CPS' }).click();
  const testNote = modal.getByRole('button', { name: 'Test note' });
  await expect(testNote).toBeDisabled();
  await modal.getByRole('button', { name: 'Preview scale' }).click();
  await expect(testNote).toBeEnabled();
  await expect(modal).toContainText('Preview loaded into MIDI.');

  await modal.getByRole('button', { name: 'Use this scale' }).click();
  await expect(page.getByText(
    'CPS set 2 · [1, 3, 5, 7] · period 2 · 6 notes',
    { exact: true },
  )).toBeVisible();
});

test('Meru favorites can select a ring by clicking the horogram', async ({ page }) => {
  await page.evaluate(() => {
    localStorage.setItem(
      'wilson-tunings.meru-catalog/favorites',
      JSON.stringify(['Hn = Hn-2 + Hn-1']),
    );
    localStorage.setItem(
      'wilson-tunings.meru-catalog/seed-favorites',
      JSON.stringify([{ formula: 'Hn = Hn-2 + Hn-1', seed: [1, 1], index: 0 }]),
    );
  });
  await page.reload();
  await chooseGenerator(page, 'meru');

  await expect(page.getByRole('heading', { name: 'Meru favorites' })).toBeVisible();
  await page.getByRole('button', { name: 'Show horogram' }).click();

  const modal = page.locator('[data-wilson-modal]');
  const useButton = modal.getByRole('button', { name: 'Use selected ring as tuning' });
  await expect(useButton).toBeDisabled();

  const canvas = modal.locator('canvas');
  await expect(canvas).toBeVisible();
  await canvas.scrollIntoViewIfNeeded();
  await page.waitForTimeout(750);

  const box = await canvas.boundingBox();
  if (!box) throw new Error('Meru horogram canvas has no bounding box');
  const radius = 85;
  const theta = 0.37;
  await page.mouse.click(
    box.x + 180 + radius * Math.cos(theta),
    box.y + 180 + radius * Math.sin(theta),
  );

  await expect(modal.locator('select[aria-label="Ring to preview"]')).not.toHaveValue('');
  await expect(modal.getByText(/Previewing ring \d+ from center/)).toBeVisible();
  await expect(useButton).toBeEnabled();

  const ringInfo = await modal.getByText(/Previewing ring \d+ from center/).textContent();
  const match = ringInfo.match(/ring (\d+) from center \((\d+) notes\)/);
  if (!match) throw new Error(`Unexpected ring info: ${ringInfo}`);

  await useButton.click();
  await expect(page.getByText(
    `Meru Hn = Hn-2 + Hn-1 · ring ${match[1]} · ${match[2]} notes`,
    { exact: true },
  )).toBeVisible();
});

test('MOS transformer applies a chosen MOS row', async ({ page }) => {
  await prepareTransformer(page);
  await page.getByRole('combobox', {
    name: 'MOS pattern',
    exact: true,
  }).selectOption('4');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();
  await expect(page.locator('body')).toContainText(
    'MOS [1, 2, 2, 1, 2, 2, 2] → degrees [0, 1, 3, 5, 6, 8, 10]',
  );
});

test('SubMOS workflow separates secondary and traverse results', async ({ page }) => {
  await prepareTransformer(page);
  await page.getByRole('combobox', {
    name: 'MOS pattern',
    exact: true,
  }).selectOption('4');
  await page.getByRole('combobox', {
    name: 'Workflow',
    exact: true,
  }).selectOption('submos');

  const typeSelect = page.getByRole('combobox', {
    name: 'SubMOS type',
    exact: true,
  });
  await expect(typeSelect.locator('option'))
    .toHaveText(['Secondary MOS', 'Traverse MOS']);

  const submosSelect = page.getByRole('combobox', {
    name: 'SubMOS',
    exact: true,
  });
  await expect(submosSelect.getByRole('option', {
    name: '2 notes · [5 7]',
    exact: true,
  })).toHaveCount(1);

  await typeSelect.selectOption('traverse');
  await expect(submosSelect.getByRole('option', {
    name: '2 notes · [1 11]',
    exact: true,
  })).toHaveCount(1);
  await submosSelect.selectOption({ label: '2 notes · [1 11]' });

  await page.getByRole('button', { name: 'Transform', exact: true }).click();
  await expect(page.locator('body')).toContainText(
    'SubMOS [1, 11] → degrees [0, 1]',
  );
});

test('Marwa workflow applies a generator-sequence permutation', async ({ page }) => {
  await prepareTransformer(page);
  await page.getByRole('combobox', {
    name: 'MOS pattern',
    exact: true,
  }).selectOption('4');
  await page.getByRole('combobox', {
    name: 'Workflow',
    exact: true,
  }).selectOption('marwa');

  const sequenceSelect = page.getByRole('combobox', {
    name: 'Generator sequence',
    exact: true,
  });
  await sequenceSelect.selectOption({ label: '3 · [5 5 5 5 5 5 6]' });

  const permutationSelect = page.getByRole('combobox', {
    name: 'Permutation',
    exact: true,
  });
  await expect(permutationSelect).toBeEnabled();
  await expect(permutationSelect.getByRole('option', {
    name: 'Permutation 1 · [1 2 1 2 2 2 2]',
    exact: true,
  })).toHaveCount(1);
  await permutationSelect.selectOption({
    label: 'Permutation 1 · [1 2 1 2 2 2 2]',
  });

  await page.getByRole('button', { name: 'Transform', exact: true }).click();
  await expect(page.locator('body')).toContainText(
    'Marwa [1, 2, 1, 2, 2, 2, 2] → degrees [0, 1, 3, 4, 6, 8, 10]',
  );
});
