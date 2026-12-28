const { test, expect } = require('./fixtures');
const { openEditor, useCustomRatios } = require('./helpers');

test('editor keyboard plays notes and ignores text inputs', async ({ page }) => {
  await openEditor(page);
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

  await table.click({ position: { x: 8, y: 8 } });
  await page.keyboard.down('w');
  await expect(table.locator('.wt-intervalic-cell.is-active'))
    .toHaveCount(6, { timeout: 5000 });
  await page.keyboard.up('w');
  await expect(table.locator('.wt-intervalic-cell.is-active'))
    .toHaveCount(0, { timeout: 5000 });

  const name = page.getByTestId('scale-name');
  await name.focus();
  await page.keyboard.press('w');
  await expect(name).toHaveValue('w');
  await page.waitForTimeout(100);
  await expect(table.locator('.wt-intervalic-cell.is-active')).toHaveCount(0);
});

test('Harmonic Experience keyboard plays a reference note', async ({ page }) => {
  await page.addInitScript(() => {
    window.__harmonicAnalysers = [];
    const originalConnect = AudioNode.prototype.connect;
    AudioNode.prototype.connect = function connect(destination, ...rest) {
      const result = originalConnect.call(this, destination, ...rest);
      if (destination instanceof AudioDestinationNode) {
        try {
          const analyser = this.context.createAnalyser();
          analyser.fftSize = 2048;
          originalConnect.call(this, analyser);
          window.__harmonicAnalysers.push(analyser);
        } catch (error) {
          // Ignore analyser setup errors; the test will report no sound.
        }
      }
      return result;
    };
  });

  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await page.getByRole('heading', {
    name: 'Harmonic Experience',
    exact: true,
  }).click();
  await page.keyboard.down('w');

  const maxRms = await page.evaluate(async () => {
    const deadline = performance.now() + 5000;
    let max = 0;
    while (performance.now() < deadline) {
      for (const analyser of window.__harmonicAnalysers || []) {
        const samples = new Float32Array(analyser.fftSize);
        analyser.getFloatTimeDomainData(samples);
        let sum = 0;
        for (const sample of samples) sum += sample * sample;
        max = Math.max(max, Math.sqrt(sum / samples.length));
      }
      if (max > 0.001) return max;
      await new Promise((resolve) => setTimeout(resolve, 25));
    }
    return max;
  });
  await page.keyboard.up('w');
  expect(maxRms).toBeGreaterThan(0.0005);
});
