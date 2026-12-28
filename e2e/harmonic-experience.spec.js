const { test, expect } = require('./fixtures');
const { openEditor, useCustomRatios } = require('./helpers');

const HARMONIC_STORAGE_KEY = 'erv-web/harmonic-experience/state';

async function clearHarmonicStorageOnNextLoad(page) {
  await page.addInitScript((key) => {
    try {
      localStorage.removeItem(key);
    } catch (error) {
      // Ignore storage access errors while resetting test state.
    }
  }, HARMONIC_STORAGE_KEY);
}

test('renders the Harmonic Experience tool with a black lattice', async ({ page }) => {
  await page.goto('/harmonic-experience');

  await expect(page.getByRole('heading', {
    name: 'Harmonic Experience',
    exact: true,
  })).toBeVisible();
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toContainText('Current tuning: Custom scale');
  await expect(page.locator('#harmonic-experience-lattice canvas')).toBeVisible();
  await expect(page.getByTestId('harmonic-experience-lattice'))
    .toHaveCSS('background-color', 'rgb(0, 0, 0)');
});

test('produces audible drone output', async ({ page }) => {
  await page.addInitScript(() => {
    window.__hexpAnalysers = [];
    const originalConnect = AudioNode.prototype.connect;
    AudioNode.prototype.connect = function (destination, ...rest) {
      const result = originalConnect.call(this, destination, ...rest);
      if (destination instanceof AudioDestinationNode) {
        try {
          const analyser = this.context.createAnalyser();
          analyser.fftSize = 2048;
          originalConnect.call(this, analyser);
          window.__hexpAnalysers.push(analyser);
        } catch (error) {
          window.__hexpAudioTapError = String(error);
        }
      }
      return result;
    };
  });

  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await page.getByTestId('harmonic-drone-toggle').click();
  await page.waitForTimeout(6200);

  const maxRms = await page.evaluate(() => {
    let max = 0;
    for (const analyser of window.__hexpAnalysers) {
      const samples = new Float32Array(analyser.fftSize);
      analyser.getFloatTimeDomainData(samples);
      let sum = 0;
      for (const sample of samples) sum += sample * sample;
      max = Math.max(max, Math.sqrt(sum / samples.length));
    }
    return max;
  });
  expect(maxRms).toBeGreaterThan(0.01);
});

test('applies custom ratios and updates the tuning degrees', async ({ page }) => {
  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  const latticeBefore = await page.getByTestId('harmonic-experience-lattice')
    .screenshot();

  await page.getByTestId('harmonic-custom-ratios').fill('1, 5/4, 3/2');
  await page.getByTestId('harmonic-custom-period').fill('2');
  await page.getByTestId('harmonic-custom-apply').click();

  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: Custom scale · 3 notes');
  await expect(page.locator('#harmonic-experience-lattice canvas')).toBeVisible();
  await expect(page.locator('[data-testid^="harmonic-trainer-degree-"]'))
    .toHaveCount(3);
  await expect.poll(async () => {
    const latticeAfter = await page
      .getByTestId('harmonic-experience-lattice')
      .screenshot();
    return latticeAfter.equals(latticeBefore);
  }, { timeout: 5_000 }).toBe(false);

  await page.getByTestId('harmonic-reference-note').fill('69');
  await expect(page.getByTestId('harmonic-reference-frequency'))
    .toHaveText('1/1 = 440.00 Hz');
});

test('rotates the current harmonic scale', async ({ page }) => {
  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');

  await page.getByTestId('harmonic-custom-ratios').fill('1, 5/4, 3/2');
  await page.getByTestId('harmonic-custom-period').fill('2');
  await page.getByTestId('harmonic-custom-apply').click();
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: Custom scale · 3 notes');
  await expect(page.getByTestId('harmonic-tuning-rotation')).toHaveValue('0');

  await page.getByTestId('harmonic-tuning-rotation').fill('1');
  await expect(page.getByTestId('harmonic-custom-ratios'))
    .toHaveValue('1, 6/5, 8/5');
  await expect(page.getByTestId('harmonic-tuning-rotation')).toHaveValue('1');
  await expect.poll(() => new URL(page.url()).searchParams.get('tuning'))
    .toBe('1, 6/5, 8/5');
  await expect.poll(() => new URL(page.url()).searchParams.get('mode'))
    .toBe('0');

  await page.getByTestId('harmonic-tuning-rotation').fill('0');
  await expect(page.getByTestId('harmonic-custom-ratios'))
    .toHaveValue('1, 5/4, 3/2');
  await expect(page.getByTestId('harmonic-tuning-rotation')).toHaveValue('0');
});

test('custom scale edits preserve drone and trainer performance', async ({
  page,
}) => {
  test.setTimeout(45_000);
  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');

  await page.getByTestId('harmonic-drone-add').click();
  await page.getByTestId('harmonic-drone-degree-2').selectOption('2');
  await page.getByTestId('harmonic-drone-octave-up-2').click();
  await page.getByTestId('harmonic-drone-toggle').click();
  await expect(page.getByTestId('harmonic-drone-toggle'))
    .toHaveText('Stop drone');

  await page.getByTestId('harmonic-trainer-timbre').selectOption('sine');
  await page.getByTestId('harmonic-trainer-toggle').click();
  await expect(page.getByTestId('harmonic-trainer-toggle'))
    .toHaveText('Stop trainer');

  await page.getByTestId('harmonic-custom-ratios')
    .fill('1, 5/4, 3/2, 7/4');
  await page.getByTestId('harmonic-custom-apply').click();
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: Custom scale · 4 notes');
  await expect(page.getByTestId('harmonic-drone-toggle'))
    .toHaveText('Stop drone');
  await expect(page.getByTestId('harmonic-drone-pitch-2')).toBeVisible();
  await expect(page.getByTestId('harmonic-drone-degree-2')).toHaveValue('1');
  await expect(page.getByTestId('harmonic-drone-octave-shift-2'))
    .toHaveText('+1');
  await expect(page.getByTestId('harmonic-trainer-toggle'))
    .toHaveText('Stop trainer');
  await expect(page.locator('[data-testid^="harmonic-trainer-degree-"]'))
    .toHaveCount(4);
  await expect(page.getByTestId('harmonic-trainer-degree-0')).toBeChecked();
  await expect(page.getByTestId('harmonic-trainer-degree-1')).toBeChecked();
  await expect(page.getByTestId('harmonic-trainer-degree-2')).toBeChecked();
  await expect(page.getByTestId('harmonic-trainer-degree-3')).not.toBeChecked();

  await page.getByTestId('harmonic-custom-ratios').fill('1, 3/2');
  await page.getByTestId('harmonic-custom-apply').click();
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: Custom scale · 2 notes');
  await expect(page.getByTestId('harmonic-drone-toggle'))
    .toHaveText('Stop drone');
  await expect(page.getByTestId('harmonic-drone-pitch-2')).toHaveCount(0);
  await expect(page.getByTestId('harmonic-trainer-toggle'))
    .toHaveText('Stop trainer');
  await expect(page.getByTestId('harmonic-trainer-timbre'))
    .toHaveValue('sine');
  await expect(page.locator('[data-testid^="harmonic-trainer-degree-"]'))
    .toHaveCount(2);
  await expect(page.getByTestId('harmonic-trainer-degree-0')).toBeChecked();
  await expect(page.getByTestId('harmonic-trainer-degree-1')).toBeChecked();
});

test('persists only the applied tuning in the URL', async ({ page }) => {
  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await expect.poll(() => new URL(page.url()).searchParams.get('tuning'))
    .not.toBeNull();
  const initialTuning = new URL(page.url()).searchParams.get('tuning');
  expect(new URL(page.url()).searchParams.get('mode')).toBe('0');

  await page.getByTestId('harmonic-custom-ratios').fill('1, 5/4, 3/2');
  await page.getByTestId('harmonic-custom-period').fill('2');
  await page.getByTestId('harmonic-custom-apply').click();
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: Custom scale · 3 notes');
  await expect.poll(() => new URL(page.url()).searchParams.get('tuning'))
    .not.toBe(initialTuning);
  await expect.poll(() => new URL(page.url()).searchParams.get('tuning'))
    .toBe('1, 5/4, 3/2');
  const tuningUrl = page.url();
  expect(tuningUrl).toContain('?tuning=1,%205/4,%203/2&mode=0');
  expect(new URL(tuningUrl).searchParams.has('root-midi')).toBe(false);
  expect(new URL(tuningUrl).searchParams.has('period')).toBe(false);

  await page.getByTestId('harmonic-reference-note').fill('69');
  await expect(page.getByTestId('harmonic-reference-frequency'))
    .toHaveText('1/1 = 440.00 Hz');
  await expect(page).toHaveURL(tuningUrl);

  await page.getByTestId('harmonic-drone-add').click();
  await page.getByTestId('harmonic-drone-octave-up-1').click();
  await page.getByTestId('harmonic-trainer-timbre').selectOption('sine');
  await expect(page.getByTestId('harmonic-trainer-timbre')).toHaveValue('sine');
  await expect(page).toHaveURL(tuningUrl);

  await clearHarmonicStorageOnNextLoad(page);
  await page.goto(tuningUrl);
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: Custom scale · 3 notes');
  await expect(page.getByTestId('harmonic-custom-ratios'))
    .toHaveValue('1, 5/4, 3/2');
  await expect(page.getByTestId('harmonic-custom-period')).toHaveValue('2');
  await expect(page.getByTestId('harmonic-reference-note')).toHaveValue('60');
  await expect(page.getByTestId('harmonic-reference-frequency'))
    .toHaveText('1/1 = 261.63 Hz');
  await expect(page.getByTestId('harmonic-drone-pitch-2')).toHaveCount(0);
  await expect(page.getByTestId('harmonic-trainer-timbre'))
    .toHaveValue('tuning-monitor');
});

test('rotates shared custom scales by mode', async ({ page }) => {
  await page.goto(
    '/harmonic-experience?tuning=1,%205/4,%203/2&mode=1',
  );
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: Custom scale · 3 notes');
  await expect(page.getByTestId('harmonic-custom-ratios'))
    .toHaveValue('1, 6/5, 8/5');
  await expect(page.getByTestId('harmonic-custom-period')).toHaveValue('2');
  await expect.poll(() => new URL(page.url()).searchParams.get('tuning'))
    .toBe('1, 6/5, 8/5');
  await expect.poll(() => new URL(page.url()).searchParams.get('mode'))
    .toBe('0');
});

test('rejects an invalid tuning URL', async ({ page }) => {
  await page.goto('/harmonic-experience?tuning=1,%205/4,%203/2&mode=oops');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await expect(page.getByTestId('harmonic-tuning-error'))
    .toContainText('invalid or not rational');
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: Custom scale · 7 notes');
});

test('rejects an archive URL whose scale cannot be loaded', async ({ page }) => {
  await page.goto('/harmonic-experience?tuning=missing.scl&mode=0');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await expect(page.getByTestId('harmonic-tuning-error'))
    .toContainText('invalid or not rational');
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: Custom scale · 7 notes');
});

test('restores a legacy archive URL without an archive parameter', async ({
  page,
}) => {
  test.setTimeout(60_000);
  await page.goto('/harmonic-experience?tuning=fokker_12.scl&mode=0');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: fokker_12.scl · 12 notes');
  await expect.poll(() => new URL(page.url()).searchParams.get('archive'))
    .toBe('scala-archive');
  await expect(page.getByTestId('harmonic-source-archive'))
    .toHaveAttribute('aria-selected', 'true');
});

test('opens the lattice in a full-screen view', async ({ page }) => {
  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  const inlineBox = await page.getByTestId('harmonic-experience-lattice')
    .boundingBox();

  await page.getByTestId('harmonic-lattice-fullscreen-button').click();
  const overlay = page.getByTestId('harmonic-lattice-fullscreen');
  await expect(overlay).toBeVisible();
  await expect(overlay.locator('#harmonic-experience-lattice canvas'))
    .toBeVisible();
  const fullScreenBox = await page.getByTestId('harmonic-experience-lattice')
    .boundingBox();
  expect(fullScreenBox.width).toBeGreaterThan(inlineBox.width);
  expect(fullScreenBox.height).toBeGreaterThan(inlineBox.height);

  await page.getByTestId('harmonic-lattice-exit-fullscreen').click();
  await expect(overlay).toHaveCount(0);
  await expect(page.locator('#harmonic-experience-lattice canvas')).toBeVisible();
});

test('transposes drone pitches and the whole trainer by periods', async ({ page }) => {
  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await expect(page.getByText(/Trainer period/)).toBeVisible();
  await expect(page.getByRole('button', {
    name: 'Raise this pitch by one period',
    exact: true,
  })).toBeVisible();
  await expect(page.getByRole('button', {
    name: 'Raise all trainer notes by one period',
    exact: true,
  })).toBeVisible();
  await expect(page.getByRole('button', {
    name: 'Raise this pitch by one octave',
    exact: true,
  })).toHaveCount(0);
  await expect(page.getByRole('button', {
    name: 'Raise all trainer notes by one octave',
    exact: true,
  })).toHaveCount(0);

  const droneShift1 = page.getByTestId('harmonic-drone-octave-shift-1');
  const droneUp1 = page.getByTestId('harmonic-drone-octave-up-1');
  const droneDown1 = page.getByTestId('harmonic-drone-octave-down-1');
  await expect(droneShift1).toHaveText('0');
  await droneUp1.click();
  await droneUp1.click();
  await expect(droneShift1).toHaveText('+2');
  await droneDown1.click();
  await expect(droneShift1).toHaveText('+1');

  await page.getByTestId('harmonic-drone-add').click();
  await page.getByTestId('harmonic-drone-octave-down-2').click();
  await expect(page.getByTestId('harmonic-drone-octave-shift-2')).toHaveText('-1');
  await expect(droneShift1).toHaveText('+1');

  const trainerShift = page.getByTestId('harmonic-trainer-octave-shift');
  const trainerUp = page.getByTestId('harmonic-trainer-octave-up');
  await expect(trainerShift).toHaveText('0');
  await trainerUp.click();
  await trainerUp.click();
  await expect(trainerShift).toHaveText('+2');
  await page.getByTestId('harmonic-trainer-octave-down').click();
  await expect(trainerShift).toHaveText('+1');
  await expect(page.getByTestId('harmonic-trainer-octave-down')).toHaveCount(1);

  await page.getByTestId('harmonic-drone-toggle').click();
  await expect(page.getByTestId('harmonic-drone-toggle')).toHaveText('Stop drone');
  await page.getByTestId('harmonic-trainer-toggle').click();
  await expect(page.getByTestId('harmonic-trainer-toggle')).toHaveText('Stop trainer');
  await expect(page.getByTestId('harmonic-trainer-last-note')).toBeVisible();

  await droneUp1.click();
  await expect(droneShift1).toHaveText('+2');
  await trainerUp.click();
  await expect(trainerShift).toHaveText('+2');
  await expect(page.locator('[role="alert"]')).toHaveCount(0);
});

test('loads a scale from the Scale Archive', async ({ page }) => {
  test.setTimeout(60_000);
  await page.goto('/harmonic-experience');
  await expect.poll(() => new URL(page.url()).searchParams.get('tuning'))
    .not.toBeNull();
  await page.getByTestId('harmonic-source-archive').click();

  const mini = page.getByTestId('scale-archive-mini');
  await expect(mini.getByRole('combobox', { name: 'Rational?' }))
    .toHaveCount(0);
  await mini.getByTestId('scale-archive-mini-archive')
    .selectOption('scala-archive');
  await mini.getByLabel('Size', { exact: true }).fill('12');

  const select = mini.getByTestId('scale-archive-mini-select');
  await expect(select).toBeEnabled({ timeout: 15_000 });
  await expect(select.locator('option', { hasText: 'fokker_12.scl' }))
    .toHaveCount(1);
  await expect(select.locator('option', { hasText: 'meanfifth2.scl' }))
    .toHaveCount(0);
  await select.selectOption({ label: 'fokker_12.scl' });

  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: fokker_12.scl · 12 notes');
  await expect(page.locator('#harmonic-experience-lattice canvas')).toBeVisible();
  await expect(page.getByTestId('harmonic-experience-lattice-error'))
    .toHaveCount(0);

  await expect.poll(() => new URL(page.url()).searchParams.get('tuning'))
    .toBe('fokker_12.scl');
  await expect.poll(() => new URL(page.url()).searchParams.get('mode'))
    .toBe('0');
  await expect.poll(() => new URL(page.url()).searchParams.get('archive'))
    .toBe('scala-archive');
  await mini.getByTestId('scale-archive-mini-rotation').fill('3');
  await expect.poll(() => new URL(page.url()).searchParams.get('mode'))
    .toBe('3');
  await expect.poll(() => new URL(page.url()).searchParams.get('tuning'))
    .toBe('fokker_12.scl');

  await clearHarmonicStorageOnNextLoad(page);
  await page.goto(page.url());
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: fokker_12.scl · 12 notes');
  await expect(page.getByTestId('harmonic-source-archive'))
    .toHaveAttribute('aria-selected', 'true');
  await expect(mini.getByTestId('scale-archive-mini-rotation'))
    .toHaveValue('3');
});

test('loads and shares a scale from a non-default archive', async ({ page }) => {
  test.setTimeout(60_000);
  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await page.getByTestId('harmonic-source-archive').click();

  const mini = page.getByTestId('scale-archive-mini');
  await mini.getByTestId('scale-archive-mini-archive')
    .selectOption('semantic-danielou-53');
  await mini.getByLabel('Size', { exact: true }).fill('12');
  const select = mini.getByTestId('scale-archive-mini-select');
  await expect(select).toBeEnabled({ timeout: 15_000 });
  await select.selectOption({ label: 'semantic-12.scl' });

  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: semantic-12.scl · 12 notes');
  await expect.poll(() => new URL(page.url()).searchParams.get('tuning'))
    .toBe('semantic-12.scl');
  await expect.poll(() => new URL(page.url()).searchParams.get('archive'))
    .toBe('semantic-danielou-53');

  await clearHarmonicStorageOnNextLoad(page);
  await page.goto(page.url());
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: semantic-12.scl · 12 notes');
  await expect(mini.getByTestId('scale-archive-mini-archive'))
    .toHaveValue('semantic-danielou-53');
  await expect(select).toHaveValue(
    '945272fa2cb9af7c94252026643abf13a2196a73c89e9f08e50655d9d1a80d12',
  );
});

test('loads a scale from the user library', async ({ page }) => {
  await openEditor(page);
  await useCustomRatios(page, { ratios: '1, 5/4, 3/2', period: '2' });
  await page.getByLabel('Scale name').fill('HX Library Scale');
  await page.getByRole('button', { name: 'Save to library', exact: true })
    .click();
  const dialog = page.locator('[data-wilson-modal]');
  await dialog.getByLabel('Description', { exact: true })
    .fill('Library test scale');
  await dialog.getByRole('button', { name: 'Save', exact: true }).click();
  await expect(dialog).toHaveCount(0);

  await page.goto('/harmonic-experience');
  await expect.poll(() => new URL(page.url()).searchParams.get('tuning'))
    .not.toBeNull();
  const initialTuning = new URL(page.url()).searchParams.get('tuning');
  await page.getByTestId('harmonic-source-library').click();
  await expect(page.getByTestId('harmonic-library-count'))
    .toHaveText('1 matching scale');

  const select = page.getByTestId('harmonic-library-select');
  await expect(select.locator('option', { hasText: 'HX Library Scale' }))
    .toHaveCount(1);
  await select.selectOption({ label: 'HX Library Scale' });

  const favorite = page.getByTestId('harmonic-library-favorite');
  await expect(favorite).toHaveAttribute('aria-pressed', 'false');
  await favorite.click();
  await expect(favorite).toHaveAttribute('aria-pressed', 'true');
  const favoritesOnly = page.getByTestId('harmonic-library-favorites-only');
  await favoritesOnly.click();
  await expect(favoritesOnly).toBeChecked();
  await expect(page.getByTestId('harmonic-library-count'))
    .toHaveText('1 matching scale');

  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: HX Library Scale · 3 notes');
  await expect(page.locator('#harmonic-experience-lattice canvas')).toBeVisible();

  await expect.poll(() => new URL(page.url()).searchParams.get('tuning'))
    .not.toBe(initialTuning);
  await expect.poll(() => new URL(page.url()).searchParams.get('tuning'))
    .toBe('1, 5/4, 3/2');
  await expect.poll(() => new URL(page.url()).searchParams.get('mode'))
    .toBe('0');
  await clearHarmonicStorageOnNextLoad(page);
  await page.goto(page.url());
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await expect(page.getByTestId('harmonic-source-library'))
    .toHaveAttribute('aria-selected', 'false');
  await expect(page.getByTestId('harmonic-source-custom'))
    .toHaveAttribute('aria-selected', 'true');
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: Custom scale · 3 notes');
  await expect(page.getByTestId('harmonic-custom-ratios'))
    .toHaveValue('1, 5/4, 3/2');
});

test('restores the full configuration from local storage', async ({ page }) => {
  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');

  await page.getByTestId('harmonic-source-library').click();
  await page.getByTestId('harmonic-library-size').fill('7');
  await page.getByTestId('harmonic-library-text').fill('fokker');
  await page.getByTestId('harmonic-source-custom').click();

  await page.getByTestId('harmonic-custom-ratios').fill('1, 5/4, 3/2');
  await page.getByTestId('harmonic-custom-period').fill('3');
  await page.getByTestId('harmonic-custom-apply').click();
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: Custom scale · 3 notes');

  await page.getByTestId('harmonic-custom-ratios').fill('1, 3/2');
  await page.getByTestId('harmonic-reference-note').fill('69');
  await page.getByTestId('harmonic-drone-add').click();
  await page.getByTestId('harmonic-drone-octave-up-2').click();
  await page.getByTestId('harmonic-trainer-timbre').selectOption('sine');
  await page.getByTestId('harmonic-trainer-octave-up').click();
  await page.getByTestId('harmonic-trainer-degree-0').click();
  await page.getByTestId('harmonic-trainer-period-half').click();
  await page.getByTestId('harmonic-master-volume').fill('0.25');
  await page.waitForTimeout(300);

  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await expect(page.getByTestId('harmonic-source-custom'))
    .toHaveAttribute('aria-selected', 'true');
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: Custom scale · 3 notes');
  await expect(page.getByTestId('harmonic-custom-ratios'))
    .toHaveValue('1, 3/2');
  await expect(page.getByTestId('harmonic-custom-period')).toHaveValue('3');
  await expect(page.getByTestId('harmonic-reference-note')).toHaveValue('69');
  await expect(page.getByTestId('harmonic-drone-pitch-2')).toBeVisible();
  await expect(page.getByTestId('harmonic-drone-octave-shift-2'))
    .toHaveText('+1');
  await expect(page.getByTestId('harmonic-trainer-timbre')).toHaveValue('sine');
  await expect(page.getByTestId('harmonic-trainer-octave-shift'))
    .toHaveText('+1');
  await expect(page.getByTestId('harmonic-trainer-degree-0')).not.toBeChecked();
  await expect(page.getByTestId('harmonic-trainer-period-half'))
    .not.toBeChecked();
  await expect(page.getByTestId('harmonic-master-volume')).toHaveValue('0.25');

  await page.getByTestId('harmonic-source-library').click();
  await expect(page.getByTestId('harmonic-library-size')).toHaveValue('7');
  await expect(page.getByTestId('harmonic-library-text')).toHaveValue('fokker');
  await page.waitForTimeout(300);
  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await expect(page.getByTestId('harmonic-source-library'))
    .toHaveAttribute('aria-selected', 'true');
  await expect(page.getByTestId('harmonic-library-size')).toHaveValue('7');
  await expect(page.getByTestId('harmonic-library-text')).toHaveValue('fokker');

  await page.getByTestId('harmonic-lattice-fullscreen-button').click();
  await expect(page.getByTestId('harmonic-lattice-fullscreen')).toBeVisible();
  await page.waitForTimeout(300);
  await page.goto('/harmonic-experience');
  await expect(page.getByTestId('harmonic-lattice-fullscreen')).toBeVisible();
});

test('restores an archive scale and mode from local storage', async ({ page }) => {
  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await page.getByTestId('harmonic-source-archive').click();
  const mini = page.getByTestId('scale-archive-mini');
  await mini.getByTestId('scale-archive-mini-archive')
    .selectOption('scala-archive');
  await mini.getByLabel('Size', { exact: true }).fill('12');
  const select = mini.getByTestId('scale-archive-mini-select');
  await expect(select).toBeEnabled({ timeout: 15_000 });
  await select.selectOption({ label: 'fokker_12.scl' });
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: fokker_12.scl · 12 notes');
  await mini.getByTestId('scale-archive-mini-rotation').fill('3');
  await expect(mini.getByTestId('scale-archive-mini-rotation'))
    .toHaveValue('3');
  await page.waitForTimeout(300);

  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await expect(page.getByTestId('harmonic-tuning-summary'))
    .toHaveText('Current tuning: fokker_12.scl · 12 notes');
  await expect(page.getByTestId('harmonic-source-archive'))
    .toHaveAttribute('aria-selected', 'true');
  await expect(mini.getByTestId('scale-archive-mini-rotation'))
    .toHaveValue('3');
});

test('throttles rapid configuration writes', async ({ page }) => {
  await page.addInitScript((key) => {
    window.__harmonicWrites = 0;
    const original = Storage.prototype.setItem;
    Storage.prototype.setItem = function(name, value) {
      if (name === key) window.__harmonicWrites += 1;
      return original.call(this, name, value);
    };
  }, HARMONIC_STORAGE_KEY);
  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await page.waitForFunction(() => window.__harmonicWrites > 0);
  await page.waitForTimeout(300);
  await page.evaluate(() => {
    window.__harmonicWrites = 0;
  });

  await page.getByTestId('harmonic-master-volume').evaluate((input) => {
    const setter = Object.getOwnPropertyDescriptor(
      HTMLInputElement.prototype,
      'value',
    ).set;
    for (let index = 1; index <= 20; index += 1) {
      setter.call(input, String(index / 20));
      input.dispatchEvent(new Event('input', { bubbles: true }));
    }
  });
  await expect(page.getByTestId('harmonic-master-volume')).toHaveValue('1');
  await page.waitForTimeout(400);
  expect(await page.evaluate(() => window.__harmonicWrites)).toBeLessThan(5);
  await page.goto('/harmonic-experience');
  await expect(page.getByTestId('harmonic-master-volume')).toHaveValue('1');
});

test('does not list non-rational scales from the user library', async ({
  page,
}) => {
  await openEditor(page);
  await page.locator('#editor-generator-type').selectOption('scale-archive');
  const mini = page.getByTestId('scale-archive-mini');
  await mini.getByTestId('scale-archive-mini-archive')
    .selectOption('scala-archive');
  await mini.getByLabel('Size', { exact: true }).fill('12');
  await mini.getByRole('combobox', { name: 'Rational?' })
    .selectOption({ label: 'Non-rational' });
  await mini.getByTestId('scale-archive-mini-select')
    .selectOption({ label: 'meanfifth2.scl' });
  await expect(page.getByText(
    'Scale Archive meanfifth2.scl · 12 notes',
    { exact: true },
  )).toBeVisible();

  await page.getByLabel('Scale name').fill('Non-rational Library Scale');
  await page.getByRole('button', { name: 'Save to library', exact: true })
    .click();
  const dialog = page.locator('[data-wilson-modal]');
  await dialog.getByLabel('Description', { exact: true })
    .fill('Non-rational library test');
  await dialog.getByRole('button', { name: 'Save', exact: true }).click();
  await expect(dialog).toHaveCount(0);

  await page.goto('/harmonic-experience');
  await page.getByTestId('harmonic-source-library').click();
  await expect(page.getByTestId('harmonic-library-count'))
    .toHaveText('0 matching scales');
  await expect(page.getByTestId('harmonic-library-select')).toBeDisabled();
});

test('starts a drone and trainer and shows the live interval readout', async ({ page }) => {
  test.setTimeout(45_000);
  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');

  await page.getByTestId('harmonic-drone-toggle').click();
  await expect(page.getByTestId('harmonic-drone-toggle')).toHaveText('Stop drone');
  await expect(page.locator('[role="alert"]')).toHaveCount(0);

  await page.getByTestId('harmonic-drone-add').click();
  await expect(page.getByTestId('harmonic-drone-pitch-2')).toBeVisible();
  await page.getByTestId('harmonic-drone-remove-2').click();
  await expect(page.getByTestId('harmonic-drone-pitch-2')).toHaveCount(0);

  const timbre = page.getByTestId('harmonic-trainer-timbre');
  await expect(timbre.locator('option'))
    .toHaveText(['Tuning monitor', 'Sine', 'Sine + octaves']);
  await timbre.selectOption('sine-octaves');

  await page.getByTestId('harmonic-trainer-toggle').click();
  await expect(page.getByTestId('harmonic-trainer-toggle'))
    .toHaveText('Stop trainer');
  await expect(page.getByTestId('harmonic-trainer-last-note')).toBeVisible();
  await expect(page.getByTestId('harmonic-trainer-last-interval'))
    .toBeVisible({ timeout: 15_000 });
  await expect(page.getByTestId('harmonic-trainer-last-note'))
    .toHaveText(
      /^Last note: .+ \(\d+\.\d+c\) · degree \d+ · period (1\/2|1|2)$/,
    );
  await expect(page.getByTestId('harmonic-trainer-last-interval'))
    .toHaveText(/^Interval: .+ → .+ · .+ \(\d+\.\d+c\)$/);
  await expect(page.locator('[role="alert"]')).toHaveCount(0);

  await page.getByTestId('harmonic-stop-all').click();
  await expect(page.getByTestId('harmonic-drone-toggle'))
    .toHaveText('Start drone');
  await expect(page.getByTestId('harmonic-trainer-toggle'))
    .toHaveText('Start trainer');
});

test('trainer degree play buttons audition a note once', async ({ page }) => {
  await page.addInitScript(() => {
    window.__hexpAnalysers = [];
    const originalConnect = AudioNode.prototype.connect;
    AudioNode.prototype.connect = function (destination, ...rest) {
      const result = originalConnect.call(this, destination, ...rest);
      if (destination instanceof AudioDestinationNode) {
        try {
          const analyser = this.context.createAnalyser();
          analyser.fftSize = 2048;
          originalConnect.call(this, analyser);
          window.__hexpAnalysers.push(analyser);
        } catch (error) {
          window.__hexpAudioTapError = String(error);
        }
      }
      return result;
    };
  });

  await page.goto('/harmonic-experience');
  await page.waitForSelector('#harmonic-experience-lattice canvas');
  await expect(page.locator(
    '[data-testid^="harmonic-trainer-play-degree-"]',
  )).toHaveCount(7);

  const degree = page.getByTestId('harmonic-trainer-degree-0');
  const play = page.getByTestId('harmonic-trainer-play-degree-0');
  await expect(degree).toBeChecked();
  await play.click();
  await expect(degree).toBeChecked();
  await expect(page.getByTestId('harmonic-trainer-toggle'))
    .toHaveText('Start trainer');

  await expect.poll(async () => page.evaluate(() => {
    let max = 0;
    for (const analyser of window.__hexpAnalysers) {
      const samples = new Float32Array(analyser.fftSize);
      analyser.getFloatTimeDomainData(samples);
      let sum = 0;
      for (const sample of samples) sum += sample * sample;
      max = Math.max(max, Math.sqrt(sum / samples.length));
    }
    return max;
  }), { timeout: 5_000 }).toBeGreaterThan(0.005);
});

test.describe('mobile layout', () => {
  test.use({ viewport: { width: 390, height: 844 } });

  test('fits the lattice and hides the reference keyboard', async ({ page }) => {
    await page.goto('/harmonic-experience');
    await expect(page.locator('#harmonic-experience-lattice canvas')).toBeVisible();

    const latticeBox = await page.getByTestId('harmonic-experience-lattice')
      .boundingBox();
    expect(latticeBox.width).toBeGreaterThan(200);
    expect(latticeBox.width).toBeLessThanOrEqual(390);
    expect(await page.evaluate(
      () => document.documentElement.scrollWidth <= window.innerWidth,
    )).toBe(true);

    await expect(page.getByTestId('harmonic-reference-keyboard')).toBeHidden();

    const headingBox = await page.getByRole('heading', {
      name: 'Harmonic Experience',
      exact: true,
    }).boundingBox();
    const settingsBox = await page.getByRole('button', {
      name: 'MIDI settings',
      exact: true,
    }).boundingBox();
    expect(headingBox.y).toBeGreaterThan(settingsBox.y + settingsBox.height);

    await page.getByTestId('harmonic-lattice-fullscreen-button').click();
    await expect(page.getByTestId('harmonic-lattice-fullscreen')).toBeVisible();
    await expect(page.locator('#harmonic-experience-lattice canvas'))
      .toBeVisible();
    const fullScreenBox = await page.getByTestId('harmonic-experience-lattice')
      .boundingBox();
    expect(fullScreenBox.width).toBeLessThanOrEqual(390);
    expect(fullScreenBox.height).toBeGreaterThan(latticeBox.height);
    await page.getByTestId('harmonic-lattice-exit-fullscreen').click();
    await expect(page.getByTestId('harmonic-lattice-fullscreen'))
      .toHaveCount(0);
  });
});
