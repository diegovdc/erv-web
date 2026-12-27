const { test, expect } = require('./fixtures');
const {
  openEditor,
  chooseGenerator,
  generateEdo,
  useEdo,
  useCustomRatios,
  addStep,
  prepareTransformer,
} = require('./helpers');

async function openVisualizerSettings(page) {
  await page.getByTestId('visualizer-settings-button').click();
  await expect(page.getByTestId('visualizer-settings-menu')).toBeVisible();
}

async function closeVisualizerSettings(page) {
  await page.getByTestId('visualizer-settings-backdrop').click({
    position: { x: 5, y: 5 },
  });
  await expect(page.getByTestId('visualizer-settings-menu')).toHaveCount(0);
}

test.beforeEach(async ({ page }) => {
  await openEditor(page);
});

test('generator menu exposes every generator type', async ({ page }) => {
  await expect(page.locator('#editor-generator-type option'))
    .toHaveText([
      'EDO',
      'Ratio MOS',
      'CPS',
      'Custom (ratios->scale)',
      'Tritriadic',
      'Cross-set',
      'Diamond',
      'Meru',
      'Scale Archive',
    ]);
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

test('Custom ratios mix integers and fractions without adding 1/1', async ({ page }) => {
  await chooseGenerator(page, 'custom-ratios');
  const modal = page.locator('[data-wilson-modal]');

  await expect(modal.getByLabel('Ratios', { exact: true })).toHaveValue('1, 3, 5/4');
  await expect(modal.getByLabel('Period', { exact: true })).toHaveValue('2');

  await modal.getByLabel('Ratios', { exact: true }).fill('3 5/4');
  await modal.getByRole('button', { name: 'Generate Custom' }).click();

  await expect(modal.locator('table tbody tr')).toHaveCount(2);
  await expect(modal.locator('table tbody')).not.toContainText('1.000000');

  await modal.getByRole('button', { name: 'Use this scale' }).click();
  await expect(page.getByText(
    'Custom (ratios->scale) 3 5/4 · period 2 · 2 notes',
    { exact: true },
  )).toBeVisible();
});

test('Tritriadic generates its default seven-note scale', async ({ page }) => {
  await chooseGenerator(page, 'tritriadic');
  const modal = page.locator('[data-wilson-modal]');

  await expect(modal.getByLabel('Triad ratios', { exact: true })).toHaveValue('1, 7/6, 3/2');
  await expect(modal.getByLabel('Period', { exact: true })).toHaveValue('2');
  await modal.getByRole('button', { name: 'Generate Tritriadic' }).click();

  await expect(modal.locator('table tbody tr')).toHaveCount(7);
  await modal.getByRole('button', { name: 'Use this scale' }).click();
  await expect(page.getByText(
    'Tritriadic 1, 7/6, 3/2 · period 2 · 7 notes',
    { exact: true },
  )).toBeVisible();
});

test('Cross-set generates the default three-set scale', async ({ page }) => {
  await chooseGenerator(page, 'cross-set');
  const modal = page.locator('[data-wilson-modal]');

  await expect(modal.getByLabel('Ratio set 1', { exact: true })).toHaveValue('1, 3, 9');
  await expect(modal.getByLabel('Ratio set 2', { exact: true })).toHaveValue('1, 5, 25');
  await expect(modal.getByLabel('Ratio set 3', { exact: true })).toHaveValue('1, 7, 49');
  await expect(modal.getByLabel('Period', { exact: true })).toHaveValue('2');

  await modal.getByRole('button', { name: '+ Add ratio set' }).click();
  await expect(modal.getByLabel('Ratio set 4', { exact: true })).toBeVisible();
  await modal.getByRole('button', { name: 'Remove' }).last().click();
  await expect(modal.getByLabel('Ratio set 4', { exact: true })).toHaveCount(0);

  await modal.getByRole('button', { name: 'Generate Cross-set' }).click();
  await expect(modal.locator('table tbody tr')).toHaveCount(27);
  await modal.getByRole('button', { name: 'Use this scale' }).click();
  await expect(page.getByText(
    'Cross-set 3 sets · period 2 · 27 notes',
    { exact: true },
  )).toBeVisible();
});

test('Diamond generates the default factor scale', async ({ page }) => {
  await chooseGenerator(page, 'diamond');
  const modal = page.locator('[data-wilson-modal]');

  await expect(modal.getByLabel('Factors', { exact: true })).toHaveValue('1, 3, 5, 7, 9');
  await expect(modal.getByLabel('Period', { exact: true })).toHaveValue('2');
  await modal.getByRole('button', { name: 'Generate Diamond' }).click();

  await expect(modal.locator('table tbody tr')).toHaveCount(19);
  await modal.getByRole('button', { name: 'Use this scale' }).click();
  await expect(page.getByText(
    'Diamond 1, 3, 5, 7, 9 · period 2 · 19 notes',
    { exact: true },
  )).toBeVisible();
});

test('Add step popup creates a fixed-type transformation step', async ({ page }) => {
  await useEdo(page, { divisions: 12, period: 1200 });
  await page.getByRole('button', { name: '+ Add new step' }).click();

  const picker = page.locator('[data-wilson-modal]');
  await expect(picker.getByRole('heading', { name: 'Add transformation step' }))
    .toBeVisible();
  await expect(picker.getByRole('button', { name: 'MOS transformation', exact: true }))
    .toBeVisible();
  await expect(picker.getByRole('button', { name: 'Add notes', exact: true }))
    .toBeVisible();

  await picker.getByRole('button', { name: 'Add notes', exact: true }).click();
  await expect(page.locator('[data-wilson-modal]')).toHaveCount(0);
  await expect(page.getByText('Transformation type', { exact: true })).toBeVisible();
  await expect(page.getByRole('combobox', { name: 'Transformation type' }))
    .toHaveCount(0);
});

test('Add notes accepts cents and deduplicates existing notes', async ({ page }) => {
  await chooseGenerator(page, 'custom-ratios');
  const generatorModal = page.locator('[data-wilson-modal]');
  await generatorModal.getByRole('button', { name: 'Generate Custom' }).click();
  await generatorModal.getByRole('button', { name: 'Use this scale' }).click();

  await expect(page.getByText(
    'Custom (ratios->scale) 1, 3, 5/4 · period 2 · 3 notes',
    { exact: true },
  )).toBeVisible();
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(3);

  await addStep(page, 'Add notes');
  await page.getByLabel('Notes', { exact: true }).fill('5/4, 1.5, 700c');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();

  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(4);
  await expect(page.getByText('Add notes: 5/4, 1.5, 700c', { exact: true }).first())
    .toBeVisible();
  await expect(page.getByTestId('step-duplicates-removed'))
    .toContainText('Duplicate notes removed.');
});

test('Transformation steps deduplicate inherited notes', async ({ page }) => {
  await useCustomRatios(page, {
    ratios: '1, 3/2, 5/4, 5/4',
    period: '2',
  });
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(4);

  await addStep(page, 'Invert scale');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();

  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(3);
  await expect(page.getByTestId('step-duplicates-removed'))
    .toContainText('Duplicate notes removed.');
});

test('Transformation steps can be disabled with dependency handling', async ({
  page,
}) => {
  await useEdo(page, { divisions: 12, period: 1200 });

  await addStep(page, 'Add notes');
  await page.getByLabel('Notes', { exact: true }).fill('5/4');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();
  await addStep(page, 'Remove degrees');
  await page.getByLabel('Degrees', { exact: true }).fill('0');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();
  await addStep(page, 'Invert scale');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();

  await expect(page.getByTestId('editor-generator-step')
    .locator('[data-testid^="step-toggle-"]')).toHaveCount(0);
  for (const id of [1, 2, 3]) {
    await expect(page.locator(`#editor-step-${id}`))
      .toHaveAttribute('data-enabled', 'true');
  }

  await page.getByTestId('step-toggle-1').click();
  await expect(page.locator('#editor-step-1'))
    .toHaveAttribute('data-enabled', 'false');
  await expect(page.locator('#editor-step-2'))
    .toHaveAttribute('data-enabled', 'false');
  await expect(page.locator('#editor-step-3'))
    .toHaveAttribute('data-enabled', 'true');
  await expect(page.getByTestId('step-toggle-1')).toHaveText('Enable');
  await expect(page.getByTestId('step-toggle-2')).toHaveText('Enable');
  await expect(page.getByTestId('step-toggle-3')).toHaveText('Disable');

  await page.getByTestId('step-toggle-1').click();
  await expect(page.locator('#editor-step-1'))
    .toHaveAttribute('data-enabled', 'true');
  await expect(page.locator('#editor-step-2'))
    .toHaveAttribute('data-enabled', 'false');
  await expect(page.locator('#editor-step-3'))
    .toHaveAttribute('data-enabled', 'true');
});

test('Adding an exact note to a native scale keeps the pitch wheel working', async ({ page }) => {
  await useEdo(page, { divisions: 12, period: 1200 });
  await addStep(page, 'Add notes');
  await page.getByLabel('Notes', { exact: true }).fill('5/4');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();

  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(13);
  await expect(page.locator('#editor-pitch-wheel canvas')).toBeVisible();
});

test('Select degrees keeps only the listed degrees', async ({ page }) => {
  await useEdo(page, { divisions: 12, period: 1200 });
  await addStep(page, 'Select degrees');
  await page.getByLabel('Degrees', { exact: true }).fill('0, 2, 5');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();

  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(3);
  await expect(page.getByText('Select degrees: 0, 2, 5', { exact: true }).first())
    .toBeVisible();
});

test('Remove degrees removes the listed degrees', async ({ page }) => {
  await useEdo(page, { divisions: 12, period: 1200 });
  await addStep(page, 'Remove degrees');
  await page.getByLabel('Degrees', { exact: true }).fill('1, 3');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();

  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(10);
  await expect(page.getByText('Remove degrees: 1, 3', { exact: true }).first())
    .toBeVisible();
});

test('Normalize scale uses a selected note', async ({ page }) => {
  await useEdo(page, { divisions: 12, period: 1200 });
  await addStep(page, 'Normalize scale');
  await page.getByRole('combobox', { name: 'Note to normalize' })
    .selectOption('7');

  await expect(page.getByText(
    'Normalize to degree 7 · 1.498307',
    { exact: true },
  ).first()).toBeVisible();

  await page.getByRole('button', { name: 'Transform', exact: true }).click();
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(12);
  await expect(page.getByTestId('scale-ratios-entry').first())
    .toHaveText('0: 1.000000 · 0.00c');
});

test('Normalize scale accepts a custom cents value', async ({ page }) => {
  await useEdo(page, { divisions: 12, period: 1200 });
  await addStep(page, 'Normalize scale');
  await page.getByRole('combobox', { name: 'Note to normalize' })
    .selectOption('custom');
  await page.getByLabel('Custom ratio or cents', { exact: true }).fill('700c');

  await page.getByRole('button', { name: 'Transform', exact: true }).click();
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(12);
  await expect(page.getByTestId('scale-ratios-entry').first())
    .toHaveText('0: 1.000000 · 0.00c');
  await expect(page.getByText('Normalize to custom 700c', { exact: true }).first())
    .toBeVisible();
});

test('Lattice is disabled for non-ratio scales and enabled for ratio scales', async ({ page }) => {
  await useEdo(page, { divisions: 12, period: 1200 });
  const visualizer = page.getByRole('combobox', {
    name: 'Visualizer',
    exact: true,
  });
  await expect(visualizer).toHaveValue('pitch-wheel');
  await expect(visualizer.locator('option[value="lattice"]')).toBeDisabled();
  await expect(visualizer.locator('option[value="both"]')).toBeDisabled();
  await expect(visualizer.locator('option[value="intervalic-table"]')).toBeEnabled();

  await useCustomRatios(page);
  await expect(visualizer.locator('option[value="lattice"]')).toBeEnabled();
  await expect(visualizer.locator('option[value="both"]')).toBeEnabled();
});

test('Visualizer settings are collapsed behind the gear menu', async ({ page }) => {
  await useCustomRatios(page);
  const visualizer = page.getByRole('combobox', {
    name: 'Visualizer',
    exact: true,
  });
  await visualizer.selectOption('lattice');
  await expect(page.locator('#editor-lattice canvas')).toBeVisible();
  await expect(page.getByRole('combobox', {
    name: 'Lattice coordinates',
    exact: true,
  })).toHaveCount(0);
  await expect(page.getByTestId('visualizer-settings-button')).toBeVisible();

  await openVisualizerSettings(page);
  await expect(page.getByRole('combobox', {
    name: 'Lattice coordinates',
    exact: true,
  })).toBeVisible();
  await expect(page.getByText('Custom edges', { exact: true })).toHaveCount(0);
  await closeVisualizerSettings(page);

  await expect(page.getByRole('combobox', {
    name: 'Lattice coordinates',
    exact: true,
  })).toHaveCount(0);
  await expect(visualizer).toBeVisible();
  await visualizer.selectOption('intervalic-table');
  await expect(page.getByTestId('visualizer-settings-button')).toHaveCount(0);
});

test('Lattice switches back to pitch wheel when the scale is not ratio based', async ({ page }) => {
  await useCustomRatios(page);
  const visualizer = page.getByRole('combobox', {
    name: 'Visualizer',
    exact: true,
  });
  await visualizer.selectOption('lattice');

  await expect(page.locator('#editor-lattice canvas')).toBeVisible();
  await expect(page.getByTestId('lattice-error')).toHaveCount(0);
  await openVisualizerSettings(page);
  await expect(page.getByText('Prime limit: 5', { exact: true })).toBeVisible();
  await expect(page.getByRole('combobox', {
    name: 'Lattice coordinates',
    exact: true,
  })).toHaveValue('default');
  await closeVisualizerSettings(page);

  await useEdo(page, { divisions: 12, period: 1200 });
  await expect(visualizer).toHaveValue('pitch-wheel');
  await expect(visualizer.locator('option[value="lattice"]')).toBeDisabled();
  await expect(page.locator('#editor-lattice canvas')).toHaveCount(0);
});

test('Lattice coordinates follow the prime limit and remember manual selection', async ({ page }) => {
  await useCustomRatios(page, {
    ratios: '1, 31/28, 3/2',
    period: '2',
  });
  const visualizer = page.getByRole('combobox', {
    name: 'Visualizer',
    exact: true,
  });
  await visualizer.selectOption('lattice');

  await openVisualizerSettings(page);
  const coords = page.getByRole('combobox', {
    name: 'Lattice coordinates',
    exact: true,
  });
  await expect(coords).toHaveValue('limitless');
  await expect(page.getByText('Prime limit: 31', { exact: true })).toBeVisible();
  await expect(page.locator('#editor-lattice canvas')).toBeVisible();
  await expect(page.getByTestId('lattice-error')).toHaveCount(0);

  await coords.selectOption('default');
  await expect(page.getByText(
    /above the default coordinates' 23-prime limit/,
  ).first()).toBeVisible();
  await expect(page.locator('#editor-lattice canvas')).toHaveCount(0);

  await closeVisualizerSettings(page);
  await useCustomRatios(page);
  await openVisualizerSettings(page);
  await expect(coords).toHaveValue('default');
  await expect(page.getByText('Prime limit: 5', { exact: true })).toBeVisible();
  await expect(page.getByText(
    /above the default coordinates' 23-prime limit/,
  )).toHaveCount(0);
  await expect(page.locator('#editor-lattice canvas')).toBeVisible();
});

// Custom edges are intentionally hidden for now.
test.skip('Custom edges can be picked from the scale intervals', async ({ page }) => {
  await useCustomRatios(page);
  await page.getByRole('combobox', { name: 'Visualizer', exact: true })
    .selectOption('lattice');
  await expect(page.getByText('Custom edges', { exact: true })).toBeVisible();
  await expect(page.locator('#editor-lattice canvas')).toBeVisible();
  await expect(page.getByTestId('lattice-error')).toHaveCount(0);

  const edge = page.getByRole('checkbox', { name: /5\/4/ });
  await expect(edge).not.toBeChecked();
  await edge.click();
  await expect(edge).toBeChecked();
  await expect(page.getByTestId('lattice-error')).toHaveCount(0);
});

test('Lattice redraws cleanly when coordinates change', async ({ page }) => {
  await useCustomRatios(page);
  await page.getByRole('combobox', { name: 'Visualizer', exact: true })
    .selectOption('lattice');
  await expect(page.locator('#editor-lattice canvas')).toBeVisible();
  await expect(page.getByTestId('lattice-error')).toHaveCount(0);

  await openVisualizerSettings(page);
  const coords = page.getByRole('combobox', {
    name: 'Lattice coordinates',
    exact: true,
  });
  await coords.selectOption('limitless');
  await expect(page.locator('#editor-lattice canvas')).toBeVisible();
  await expect(page.getByTestId('lattice-error')).toHaveCount(0);
  await coords.selectOption('default');
  await expect(page.locator('#editor-lattice canvas')).toBeVisible();
  await expect(page.getByTestId('lattice-error')).toHaveCount(0);
});

test('CPS scales can switch to the lattice', async ({ page }) => {
  await chooseGenerator(page, 'cps');
  const modal = page.locator('[data-wilson-modal]');
  await modal.getByRole('button', { name: 'Generate CPS' }).click();
  await modal.getByRole('button', { name: 'Use this scale' }).click();

  const visualizer = page.getByRole('combobox', {
    name: 'Visualizer',
    exact: true,
  });
  await expect(visualizer.locator('option[value="lattice"]')).toBeEnabled();
  await visualizer.selectOption('lattice');
  await expect(page.locator('#editor-lattice canvas')).toBeVisible();
  await expect(page.getByTestId('lattice-error')).toHaveCount(0);
});

test('Lattice renders composite non-2 periods with default coordinates', async ({ page }) => {
  await useCustomRatios(page, { ratios: '1, 5/4, 3/2', period: '3/2' });
  const visualizer = page.getByRole('combobox', {
    name: 'Visualizer',
    exact: true,
  });
  await expect(visualizer.locator('option[value="lattice"]')).toBeEnabled();
  await visualizer.selectOption('lattice');
  await expect(page.locator('#editor-lattice canvas')).toBeVisible();
  await expect(page.getByTestId('lattice-error')).toHaveCount(0);

  await openVisualizerSettings(page);
  const coords = page.getByRole('combobox', {
    name: 'Lattice coordinates',
    exact: true,
  });
  await expect(coords).toHaveValue('default');
});

test('Lattice renders composite non-2 periods with generated coordinates', async ({ page }) => {
  await useCustomRatios(page, { ratios: '1, 31/28, 3/2', period: '3/2' });
  const visualizer = page.getByRole('combobox', {
    name: 'Visualizer',
    exact: true,
  });
  await expect(visualizer.locator('option[value="lattice"]')).toBeEnabled();
  await visualizer.selectOption('lattice');
  await expect(page.locator('#editor-lattice canvas')).toBeVisible();
  await expect(page.getByTestId('lattice-error')).toHaveCount(0);
  await openVisualizerSettings(page);
  await expect(page.getByText('Prime limit: 31', { exact: true })).toBeVisible();
  await expect(page.getByRole('combobox', {
    name: 'Lattice coordinates',
    exact: true,
  })).toHaveValue('limitless');
});

test('Source tuning adds virtual source notes to lattice and pitch wheel', async ({
  page,
}) => {
  await useCustomRatios(page, {
    ratios: '1, 9/8, 5/4, 4/3, 3/2, 7/4',
    period: '2',
  });
  await addStep(page, 'Select degrees');
  await page.getByLabel('Degrees', { exact: true }).fill('0, 1, 2');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();

  const visualizer = page.getByRole('combobox', {
    name: 'Visualizer',
    exact: true,
  });
  await visualizer.selectOption('lattice');
  await openVisualizerSettings(page);
  await expect(page.getByText('Prime limit: 5', { exact: true })).toBeVisible();

  const sourceTuning = page.getByTestId('visualizer-source-tuning');
  await expect(sourceTuning).toBeVisible();
  await expect(sourceTuning).not.toBeChecked();

  const hideVirtualLabels =
    page.getByTestId('lattice-hide-virtual-node-labels');
  await expect(hideVirtualLabels).toBeVisible();
  await expect(hideVirtualLabels).not.toBeChecked();
  await hideVirtualLabels.click();
  await expect(hideVirtualLabels).toBeChecked();

  await sourceTuning.click();
  await expect(sourceTuning).toBeChecked();
  await expect(page.getByText('Prime limit: 7', { exact: true })).toBeVisible();
  await expect(page.locator('#editor-lattice canvas')).toBeVisible();
  await expect(page.getByTestId('lattice-error')).toHaveCount(0);

  await closeVisualizerSettings(page);
  await visualizer.selectOption('pitch-wheel');
  await openVisualizerSettings(page);
  await expect(sourceTuning).toBeChecked();
  await expect(page.locator('#editor-pitch-wheel canvas')).toBeVisible();
  await expect(page.getByTestId('lattice-error')).toHaveCount(0);
  await expect(hideVirtualLabels).toHaveCount(0);

  await closeVisualizerSettings(page);
  await visualizer.selectOption('intervalic-table');
  await expect(sourceTuning).toHaveCount(0);
  await expect(page.getByTestId('visualizer-settings-button')).toHaveCount(0);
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

test('Meru picker can show all catalog formulas', async ({ page }) => {
  await chooseGenerator(page, 'meru');
  await expect(page.getByRole('heading', { name: 'Meru favorites' })).toBeVisible();
  const showAll = page.getByTestId('meru-picker-show-all');
  await expect(showAll).not.toBeChecked();

  await showAll.click();
  await expect(showAll).toBeChecked();
  await expect(page.getByRole('heading', { name: 'Meru catalog' }))
    .toBeVisible();
  await expect(page.getByRole('button', { name: 'Show horogram' }).first())
    .toBeVisible();

  await showAll.click();
  await expect(showAll).not.toBeChecked();
  await expect(page.getByRole('heading', { name: 'Meru favorites' }))
    .toBeVisible();
  await expect(page.getByText(
    "You haven't favorited any Meru formulas yet.",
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

test('Scale ratios show exact and native ratio strings with cents', async ({ page }) => {
  await useCustomRatios(page, {
    ratios: '1, 3/2, 5/4',
    period: '2',
  });
  const entries = page.getByTestId('scale-ratios-entry');
  await expect(entries).toHaveCount(3);
  await expect(entries.nth(0)).toHaveText('0: 1 · 0.00c');
  await expect(entries.nth(1)).toHaveText('1: 5/4 · 386.31c');
  await expect(entries.nth(2)).toHaveText('2: 3/2 · 701.96c');

  await useEdo(page, { divisions: 12, period: 1200 });
  await expect(page.getByTestId('scale-ratios-entry').first())
    .toHaveText('0: 1.000000 · 0.00c');
});

test('Invert scale reflects intervals within the period', async ({ page }) => {
  await useCustomRatios(page, {
    ratios: '1, 3/2, 5/4',
    period: '2',
  });
  await addStep(page, 'Invert scale');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();
  const entries = page.getByTestId('scale-ratios-entry');
  await expect(entries).toHaveCount(3);
  await expect(entries.nth(1)).toHaveText('1: 4/3 · 498.04c');
  await expect(entries.nth(2)).toHaveText('2: 8/5 · 813.69c');
});

test('Normalize scale accepts a custom ratio', async ({ page }) => {
  await useCustomRatios(page, {
    ratios: '1, 3/2, 5/4',
    period: '2',
  });
  await addStep(page, 'Normalize scale');
  await page.getByRole('combobox', { name: 'Note to normalize' })
    .selectOption('custom');
  await page.getByLabel('Custom ratio or cents', { exact: true }).fill('3/2');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();
  await expect(page.getByText('Normalize to custom 3/2', { exact: true })
    .first()).toBeVisible();
  await expect(page.getByTestId('scale-ratios-entry').first())
    .toHaveText('0: 1 · 0.00c');
});

test('Tuning generator rotation input commits a rotated generator scale', async ({ page }) => {
  await useCustomRatios(page, {
    ratios: '1, 3/2, 5/4',
    period: '2',
  });
  const rotation = page.getByTestId('editor-generator-rotation');
  await expect(rotation).toBeVisible();
  await rotation.fill('1');
  await expect(rotation).toHaveValue('1');
  const entries = page.getByTestId('scale-ratios-entry');
  await expect(entries.nth(1)).toHaveText('1: 6/5 · 315.64c');
  await expect(entries.nth(2)).toHaveText('2: 8/5 · 813.69c');
});

test('MOS transformer rotates the selected degree pattern', async ({ page }) => {
  await prepareTransformer(page);
  await page.getByRole('combobox', {
    name: 'MOS pattern',
    exact: true,
  }).selectOption('4');
  await page.getByLabel('Rotate degrees', { exact: true }).fill('1');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();
  await expect(page.locator('body')).toContainText(
    'MOS [2, 2, 1, 2, 2, 2, 1] → degrees [0, 2, 4, 5, 7, 9, 11]',
  );
});

test('Pitch wheel and lattice can be viewed together', async ({ page }) => {
  await useCustomRatios(page);
  const visualizer = page.getByRole('combobox', {
    name: 'Visualizer',
    exact: true,
  });
  await visualizer.selectOption('both');
  await expect(page.locator('#editor-lattice canvas')).toBeVisible();
  await expect(page.locator('#editor-pitch-wheel canvas')).toBeVisible();
  await expect(page.getByTestId('pitch-wheel-inset')).toBeVisible();
  await expect(page.getByTestId('editor-pitch-wheel-compact')).toBeVisible();
  await expect(page.getByTestId('lattice-error')).toHaveCount(0);
  const box = await page.getByTestId('editor-pitch-wheel-compact').boundingBox();
  expect(box.width).toBeLessThan(300);

  await visualizer.selectOption('pitch-wheel');
  await expect(page.locator('#editor-lattice canvas')).toHaveCount(0);
  await expect(page.locator('#editor-pitch-wheel canvas')).toBeVisible();
});

test('Intervalic table marks repeated intervals and highlights played notes', async ({
  page,
}) => {
  await useCustomRatios(page, {
    ratios: '1, 9/8, 5/4, 11/8, 3/2, 5/3',
    period: '2',
  });
  const visualizer = page.getByRole('combobox', {
    name: 'Visualizer',
    exact: true,
  });
  await visualizer.selectOption('intervalic-table');
  const table = page.getByTestId('intervalic-table');
  await expect(table).toBeVisible();
  await expect(table.locator('.wt-intervalic-table tbody tr')).toHaveCount(6);
  const repeated = table.locator('.wt-intervalic-cell.is-repeated');
  await expect(repeated).toHaveCount(10);
  const outline = await repeated.first().evaluate((cell) => {
    const style = window.getComputedStyle(cell);
    return {
      style: style.outlineStyle,
      width: style.outlineWidth,
    };
  });
  expect(outline.style).toBe('solid');
  expect(outline.width).not.toBe('0px');

  await page.getByRole('button', { name: 'MIDI settings' }).click();
  await page.locator('[data-wilson-modal]')
    .getByRole('button', { name: 'Test note', exact: true })
    .click();
  const activeCells = await table.evaluate(async (root) => {
    const deadline = performance.now() + 5000;
    while (performance.now() < deadline) {
      const cells = [...root.querySelectorAll('.wt-intervalic-cell.is-active')];
      if (cells.length === 6) {
        return cells.map((cell) => ({
          mode: Number(cell.dataset.mode),
          column: Number(cell.dataset.column),
        }));
      }
      await new Promise((resolve) => setTimeout(resolve, 25));
    }
    return [];
  });
  expect(activeCells
    .sort((a, b) => a.mode - b.mode)
    .map((cell) => cell.column)).toEqual([0, 5, 4, 3, 2, 1]);
  await expect(table.locator('.wt-intervalic-cell.is-active'))
    .toHaveCount(0, { timeout: 5000 });
});
