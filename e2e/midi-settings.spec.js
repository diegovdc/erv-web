const { test, expect } = require('./fixtures');

async function openSettings(page) {
  await page.goto('/');
  await page.getByRole('button', { name: 'MIDI settings', exact: true }).click();
  return page.locator('[data-wilson-modal]');
}

async function expandPresets(modal) {
  const details = modal.getByTestId('midi-presets-section');
  if ((await details.getAttribute('open')) === null) {
    await details.locator('summary').click();
    await expect(details).toHaveAttribute('open', '');
  }
  return details;
}

test('System presets appear above performance without formula grouping', async ({ page }) => {
  const modal = await openSettings(page);
  const details = modal.getByTestId('midi-presets-section');
  await expect(details.locator('summary')).toContainText('Presets');
  expect(await details.getAttribute('open')).toBeNull();

  const presetY = (await details.locator('summary').boundingBox()).y;
  const performanceY = (await modal.getByRole('heading', {
    name: 'Performance',
    exact: true,
  }).boundingBox()).y;
  expect(presetY).toBeLessThan(performanceY);

  await expandPresets(modal);
  const rows = modal.locator('[data-testid^="preset-row-"]');
  await expect(rows).toHaveCount(5);
  for (const name of ['Bouncy', 'FM Clav', 'FM Mallet', 'Saw 1', 'Woody']) {
    await expect(modal.getByText(name, { exact: true })).toBeVisible();
  }
  await expect(modal.getByText('System', { exact: true })).toHaveCount(5);
  await expect(modal.getByText(/Formula:/)).toHaveCount(0);
});

test('Preset names stay unique and the selected preset can be renamed', async ({ page }) => {
  const modal = await openSettings(page);
  await expandPresets(modal);
  const rows = modal.locator('[data-testid^="preset-row-"]');
  const newName = modal.getByPlaceholder('Preset name');

  await newName.fill('Saw 1');
  await modal.getByRole('button', { name: 'Save preset', exact: true }).click();
  await expect(modal.getByRole('alert')).toContainText('already exists');
  await expect(rows).toHaveCount(5);

  await newName.fill('Custom One');
  await modal.getByRole('button', { name: 'Save preset', exact: true }).click();
  await expect(modal.getByTestId('selected-preset-name')).toHaveValue('Custom One');
  await expect(rows).toHaveCount(6);

  await modal.getByTestId('selected-preset-name').fill('Woody');
  await modal.getByTestId('update-selected-preset').click();
  await expect(modal.getByRole('alert')).toContainText('already exists');

  await modal.getByTestId('selected-preset-name').fill('Custom Two');
  await modal.getByTestId('update-selected-preset').click();
  await expect(modal.getByTestId('selected-preset-name'))
    .toHaveValue('Custom Two');
  await expect(modal.getByTestId('midi-presets-section').locator('summary'))
    .toContainText('Presets · Custom Two');
  await expect(rows).toHaveCount(6);
});

test('Updating a system preset prompts for a name and selection survives reload',
  async ({ page }) => {
    const modal = await openSettings(page);
    await expandPresets(modal);
    await modal.locator('[data-testid^="preset-row-"]')
      .filter({ hasText: 'Saw 1' })
      .getByRole('button', { name: 'Load', exact: true })
      .click();
    await expect(modal.getByTestId('selected-preset-editor'))
      .toContainText('System presets are read-only');
    await expect(modal.getByTestId('midi-presets-section').locator('summary'))
      .toContainText('Presets · Saw 1');

    let promptDefault;
    page.once('dialog', async (dialog) => {
      promptDefault = dialog.defaultValue();
      await dialog.accept('Saw 1 copy');
    });
    await modal.getByTestId('update-selected-preset').click();
    await expect(modal.getByTestId('selected-preset-name'))
      .toHaveValue('Saw 1 copy');
    expect(promptDefault).toBe('Saw 1 copy');

    await page.reload();
    await page.getByRole('button', { name: 'MIDI settings', exact: true }).click();
    const reloaded = page.locator('[data-wilson-modal]');
    await expect(reloaded.getByTestId('midi-presets-section').locator('summary'))
      .toContainText('Presets · Saw 1 copy');
    await expandPresets(reloaded);
    await expect(reloaded.getByTestId('selected-preset-name'))
      .toHaveValue('Saw 1 copy');
    await expect(reloaded.getByText('Saw 1', { exact: true })).toBeVisible();
  });

test('Presets can be filtered by tag and favorites', async ({ page }) => {
  const modal = await openSettings(page);
  await expandPresets(modal);
  const rows = modal.locator('[data-testid^="preset-row-"]');

  const woodyFavorite = modal.getByTestId(
    'preset-favorite-463f26e8-b8cb-4e73-8404-98777e3344be');
  await woodyFavorite.click();
  await expect(woodyFavorite).toHaveAttribute('aria-pressed', 'true');

  await modal.getByTestId('preset-favorites-only').click();
  await expect(rows).toHaveCount(1);
  await expect(rows.first()).toContainText('Woody');

  await modal.getByTestId('preset-favorites-only').click();
  await expect(rows).toHaveCount(5);
  await modal.getByTestId('preset-tag-filter').selectOption('percussive');
  await expect(rows).toHaveCount(2);
  await expect(rows.filter({ hasText: 'FM Clav' })).toBeVisible();
  await expect(rows.filter({ hasText: 'FM Mallet' })).toBeVisible();

  expect(await page.evaluate(
    () => JSON.parse(localStorage.getItem('erv-web/synth/presets/favorites')),
  )).toContain('463f26e8-b8cb-4e73-8404-98777e3344be');
});

test('MIDI devices are foldable checkboxes', async ({ page }) => {
  await page.addInitScript(() => {
    const port = {
      id: 'fake-midi-1',
      name: 'Fake Keyboard',
      manufacturer: 'Test',
      state: 'connected',
      connection: 'closed',
      type: 'input',
      open: async () => {
        port.connection = 'open';
      },
      close: async () => {
        port.connection = 'closed';
      },
    };
    Object.defineProperty(navigator, 'requestMIDIAccess', {
      configurable: true,
      value: async () => ({
        inputs: new Map([['fake-midi-1', port]]),
        outputs: new Map(),
        sysexEnabled: false,
      }),
    });
  });
  const modal = await openSettings(page);
  await modal.getByRole('button', { name: 'Enable MIDI', exact: true }).click();
  const devices = modal.getByTestId('midi-devices-section');
  await expect(devices.locator('summary'))
    .toContainText('Connected MIDI devices (1)');
  expect(await devices.getAttribute('open')).toBeNull();
  await devices.locator('summary').click();
  const checkbox = modal.getByLabel('Fake Keyboard');
  await expect(checkbox).toBeChecked();
  await checkbox.click();
  await expect(checkbox).not.toBeChecked();
});

test('Filter and filter envelope share one section with numeric envelope entry',
  async ({ page }) => {
    const modal = await openSettings(page);
    const filter = modal.locator('h3', { hasText: /^Filter$/ })
      .locator('xpath=..');
    const amp = modal.locator('h3', { hasText: /^Amplitude envelope$/ })
      .locator('xpath=..');

    await expect(modal.getByRole('heading', {
      name: 'Filter envelope',
      exact: true,
    })).toHaveCount(0);
    await expect(filter.getByLabel('Base frequency:')).toBeVisible();
    await expect(filter.getByLabel('Frequency:', { exact: true })).toHaveCount(0);
    await expect(amp.locator('input[type="range"]')).toHaveCount(4);
    await expect(amp.locator('input[type="number"]')).toHaveCount(4);
    await expect(amp.locator('input[type="number"]').first())
      .toHaveAttribute('max', '10');

    await filter.getByLabel('Base frequency:').fill('5');
    await expect(filter.getByLabel('Base frequency:')).toHaveValue('20');
  });

