const crypto = require('crypto');
const fs = require('fs');
const { strFromU8, unzipSync } = require('fflate');
const { test, expect } = require('./fixtures');
const {
  openEditor,
  useEdo,
  useCustomRatios,
  addStep,
} = require('./helpers');

const editorModal = (page) => page.locator('[data-wilson-modal]');

async function openSaveScaleDialog(page) {
  await page.getByRole('button', { name: 'Save to library', exact: true })
    .click();
  const dialog = editorModal(page);
  await expect(dialog.getByRole('heading', {
    name: 'Save scale to library',
    exact: true,
  })).toBeVisible();
  return dialog;
}

async function saveScale(page, description) {
  const dialog = await openSaveScaleDialog(page);
  await dialog.getByLabel('Description', { exact: true }).fill(description);
  await dialog.getByRole('button', { name: 'Save', exact: true }).click();
  await expect(dialog).toHaveCount(0);
}

async function openScaleLibrary(page) {
  await page.getByRole('button', { name: 'Scale library', exact: true })
    .click();
  const dialog = editorModal(page);
  await expect(dialog.getByRole('heading', {
    name: 'Scale explorer',
    exact: true,
  })).toBeVisible();
  return dialog;
}

async function openSessionSaveDialog(page) {
  await page.getByRole('button', { name: 'Save session', exact: true })
    .click();
  const dialog = editorModal(page);
  await expect(dialog.getByRole('heading', {
    name: 'Save session to library',
    exact: true,
  })).toBeVisible();
  return dialog;
}

async function openSessionLibrary(page) {
  await page.getByRole('button', { name: 'Session library', exact: true })
    .click();
  const dialog = editorModal(page);
  await expect(dialog.getByRole('heading', {
    name: 'Session library',
    exact: true,
  })).toBeVisible();
  return dialog;
}

async function openShareDialog(page) {
  await page.getByRole('button', { name: 'Share', exact: true }).click();
  const dialog = editorModal(page);
  await expect(dialog.getByRole('heading', { name: 'Share', exact: true }))
    .toBeVisible();
  return dialog;
}

async function openMidiSettings(page) {
  await page.getByRole('button', { name: 'MIDI settings', exact: true }).click();
  const modal = page.locator('[data-wilson-modal]');
  await expect(modal.getByRole('heading', {
    name: 'MIDI Settings',
    exact: true,
  })).toBeVisible();
  return modal;
}

function synthVolumeInput(modal) {
  const voice = modal.locator('h3', { hasText: /^Voice$/ }).locator('xpath=..');
  return voice.locator('label', { hasText: /Volume:/ })
    .locator('input[type="number"]');
}

async function setSynthVolume(page, value) {
  const modal = await openMidiSettings(page);
  const volume = synthVolumeInput(modal);
  await volume.fill(String(value));
  await expect(volume).toHaveValue(String(value));
  await modal.getByRole('button', { name: 'Close dialog', exact: true }).click();
  await expect(page.locator('[data-wilson-modal]')).toHaveCount(0);
}

async function getSynthVolume(page) {
  const modal = await openMidiSettings(page);
  const value = await synthVolumeInput(modal).inputValue();
  await modal.getByRole('button', { name: 'Close dialog', exact: true }).click();
  await expect(page.locator('[data-wilson-modal]')).toHaveCount(0);
  return value;
}

async function closeDialog(page) {
  const dialog = editorModal(page);
  await dialog.getByRole('button', { name: 'Close dialog', exact: true }).click();
  await expect(dialog).toHaveCount(0);
}

async function switchToTab(page, number) {
  await page.getByRole('tab', { name: String(number), exact: true }).click();
}

function mockShareSlug(name) {
  return String(name || '')
    .normalize('NFKD')
    .replace(/[\u0300-\u036f]/g, '')
    .replace(/[^A-Za-z0-9]+/g, '-')
    .replace(/^-+|-+$/g, '')
    .slice(0, 64) || 'share';
}

function createShareApiMock() {
  const store = new Map();
  const requests = {
    posts: [],
    gets: [],
  };

  async function install(page) {
    await page.route('**/api/share**', async (route) => {
      const request = route.request();
      const url = new URL(request.url());
      if (request.method() === 'POST') {
        const body = request.postDataJSON();
        requests.posts.push(body);
        const hash = crypto.createHash('sha256')
          .update(body.kind)
          .update('\0')
          .update(body.name)
          .update('\0')
          .update(body.payload)
          .digest('hex')
          .slice(0, 8);
        const shortcode = `${mockShareSlug(body.name)}-${hash}`;
        const document = {
          id: hash,
          shortcode,
          kind: body.kind,
          name: body.name,
          payload: body.payload,
        };
        store.set(shortcode, document);
        await route.fulfill({
          status: 200,
          contentType: 'application/json',
          body: JSON.stringify(document),
        });
        return;
      }

      const shortcode = url.searchParams.get('shortcode');
      requests.gets.push(shortcode);
      const document = store.get(shortcode);
      await route.fulfill({
        status: document ? 200 : 404,
        contentType: 'application/json',
        body: JSON.stringify(document || { error: 'Share not found' }),
      });
    });
  }

  return { install, requests, store };
}

async function generateShareLink(dialog, kind) {
  const generateButton = kind === 'scale'
    ? 'Generate current tab link'
    : 'Generate whole session link';
  const linkLabel = kind === 'scale'
    ? 'Current tab link'
    : 'Whole session link';
  await dialog.getByRole('button', {
    name: generateButton,
    exact: true,
  }).click();
  const link = dialog.getByLabel(linkLabel, { exact: true });
  await expect(link).toBeVisible();
  return link.inputValue();
}

function expectCleanEditorUrl(page) {
  const url = new URL(page.url());
  expect(url.pathname).toBe('/editor');
  expect(url.search).toBe('');
}

function expectShortLink(url) {
  const parsed = new URL(url);
  expect(parsed.search.startsWith('?name=')).toBe(true);
  expect([...parsed.searchParams.keys()]).toEqual(['name', 'shortcode']);
  return parsed;
}

test.beforeEach(async ({ page }) => {
  await openEditor(page);
});

test('Scale name, description, save, load, delete, and persistence', async ({ page }) => {
  await useEdo(page, { divisions: 12, period: 1200 });
  await page.getByLabel('Scale name').fill('Test Scale');
  await saveScale(page, 'A saved scale');

  await page.reload();
  await page.locator('#editor-generator-type').waitFor();

  let library = await openScaleLibrary(page);
  const firstEntry = library.getByTestId('scale-library-entry-0');
  await expect(library.locator('[data-testid^="scale-library-entry-"]'))
    .toHaveCount(1);
  await expect(firstEntry).toContainText('#1');
  await expect(firstEntry).toContainText('Test Scale');
  await expect(firstEntry).toContainText('12 notes');
  await expect(firstEntry).toContainText('A saved scale');
  await closeDialog(page);

  await useEdo(page, { divisions: 5, period: 1200 });
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(5);

  library = await openScaleLibrary(page);
  await library.getByRole('button', { name: 'Load', exact: true }).click();
  await expect(editorModal(page)).toHaveCount(0);
  await expect(page.getByLabel('Scale name')).toHaveValue('Test Scale');
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(12);
  await expect(page.getByText(
    'EDO 12 · period 1200c · 12 notes',
    { exact: true },
  )).toBeVisible();

  library = await openScaleLibrary(page);
  await library.getByRole('button', { name: 'Delete', exact: true }).click();
  await expect(library.getByText('No saved scales yet.')).toBeVisible();
});

test('Scale names are case-sensitive and duplicate names require replacement', async ({ page }) => {
  await useEdo(page, { divisions: 5, period: 1200 });
  await page.getByLabel('Scale name').fill('Test Scale');
  await saveScale(page, 'First');
  await page.getByLabel('Scale name').fill('test scale');
  await saveScale(page, 'Lower');

  let library = await openScaleLibrary(page);
  await expect(library.locator('[data-testid^="scale-library-entry-"]'))
    .toHaveCount(2);
  await closeDialog(page);

  await useEdo(page, { divisions: 7, period: 1200 });
  await page.getByLabel('Scale name').fill('Test Scale');
  const dialog = await openSaveScaleDialog(page);
  await dialog.getByLabel('Description', { exact: true }).fill('Second');
  await dialog.getByRole('button', { name: 'Save', exact: true }).click();

  await expect(dialog.getByRole('heading', {
    name: 'Replace saved scale?',
    exact: true,
  })).toBeVisible();
  await expect(dialog).toContainText(
    'A scale named "Test Scale" already exists. Replace it?',
  );
  await dialog.getByRole('button', { name: 'Replace', exact: true }).click();
  await expect(dialog).toHaveCount(0);

  library = await openScaleLibrary(page);
  await expect(library.locator('[data-testid^="scale-library-entry-"]'))
    .toHaveCount(2);
  const firstEntry = library.getByTestId('scale-library-entry-0');
  const secondEntry = library.getByTestId('scale-library-entry-1');
  await expect(firstEntry).toContainText('Test Scale');
  await expect(firstEntry).toContainText('7 notes');
  await expect(firstEntry).toContainText('Second');
  await expect(secondEntry).toContainText('test scale');
  await expect(secondEntry).toContainText('5 notes');
  await expect(secondEntry).toContainText('Lower');
});

test('Tabs are independent editors and the current tab can be deleted', async ({ page }) => {
  await useEdo(page, { divisions: 12, period: 1200 });
  await page.getByLabel('Scale name').fill('First tab');
  await expect(page.getByRole('tab')).toHaveCount(1);

  await page.getByRole('button', { name: '+', exact: true }).click();
  await expect(page.getByRole('tab')).toHaveCount(2);
  await expect(page.getByRole('tab', {
    name: '2',
    exact: true,
  })).toHaveAttribute('aria-selected', 'true');
  await expect(page.getByLabel('Scale name')).toHaveValue('');
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(0);

  await useEdo(page, { divisions: 5, period: 1200 });
  await page.getByLabel('Scale name').fill('Second tab');
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(5);

  await switchToTab(page, 1);
  await expect(page.getByLabel('Scale name')).toHaveValue('First tab');
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(12);

  await switchToTab(page, 2);
  await expect(page.getByLabel('Scale name')).toHaveValue('Second tab');
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(5);

  await page.getByRole('button', { name: 'Delete tab', exact: true }).click();
  await expect(page.getByRole('tab')).toHaveCount(1);
  await expect(page.getByLabel('Scale name')).toHaveValue('First tab');
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(12);
  await expect(page.getByRole('button', {
    name: 'Delete tab',
    exact: true,
  })).toBeDisabled();
});

test('Sessions save all tabs, replace by name, load, and delete', async ({ page }) => {
  await useEdo(page, { divisions: 12, period: 1200 });
  await page.getByLabel('Scale name').fill('First tab');
  await page.getByRole('button', { name: '+', exact: true }).click();
  await expect(page.getByRole('tab')).toHaveCount(2);
  await useEdo(page, { divisions: 5, period: 1200 });
  await page.getByLabel('Scale name').fill('Second tab');

  let dialog = await openSessionSaveDialog(page);
  await dialog.getByLabel('Session name', { exact: true }).fill('Session One');
  await dialog.getByLabel('Description', { exact: true })
    .fill('Two scales');
  await dialog.getByRole('button', { name: 'Save', exact: true }).click();
  await expect(dialog).toHaveCount(0);

  let library = await openSessionLibrary(page);
  await expect(library.locator('[data-testid^="session-library-entry-"]'))
    .toHaveCount(1);
  let firstEntry = library.getByTestId('session-library-entry-0');
  await expect(firstEntry).toContainText('#1');
  await expect(firstEntry).toContainText('Session One');
  await expect(firstEntry).toContainText('2 tabs');
  await expect(firstEntry).toContainText('Two scales');
  await closeDialog(page);

  dialog = await openSessionSaveDialog(page);
  await dialog.getByLabel('Session name', { exact: true })
    .fill('Session One');
  await dialog.getByLabel('Description', { exact: true }).fill('Updated');
  await dialog.getByRole('button', { name: 'Save', exact: true }).click();
  await expect(dialog.getByRole('heading', {
    name: 'Replace saved session?',
    exact: true,
  })).toBeVisible();
  await dialog.getByRole('button', { name: 'Replace', exact: true }).click();
  await expect(dialog).toHaveCount(0);

  library = await openSessionLibrary(page);
  await expect(library.locator('[data-testid^="session-library-entry-"]'))
    .toHaveCount(1);
  firstEntry = library.getByTestId('session-library-entry-0');
  await expect(firstEntry).toContainText('Updated');
  await closeDialog(page);

  await page.getByRole('button', { name: 'Delete tab', exact: true }).click();
  await expect(page.getByRole('tab')).toHaveCount(1);

  library = await openSessionLibrary(page);
  await library.getByRole('button', { name: 'Load', exact: true }).click();
  await expect(editorModal(page)).toHaveCount(0);
  await expect(page.getByRole('tab')).toHaveCount(2);
  await expect(page.getByRole('tab', {
    name: '2',
    exact: true,
  })).toHaveAttribute('aria-selected', 'true');
  await expect(page.getByLabel('Scale name')).toHaveValue('Second tab');
  await expect(page.getByTestId('scale-ratios-entry')).toHaveCount(5);

  library = await openSessionLibrary(page);
  await library.getByRole('button', { name: 'Delete', exact: true }).click();
  await expect(library.getByText('No saved sessions yet.')).toBeVisible();
});

test('Saved sessions preserve synth settings', async ({ page }) => {
  await useEdo(page, { divisions: 12, period: 1200 });
  await page.getByLabel('Scale name').fill('Synth Session');
  await setSynthVolume(page, -17);

  let dialog = await openSessionSaveDialog(page);
  await dialog.getByLabel('Session name', { exact: true })
    .fill('Synth Session');
  await dialog.getByRole('button', { name: 'Save', exact: true }).click();
  await expect(dialog).toHaveCount(0);

  await setSynthVolume(page, -21);
  await page.reload();
  expect(await getSynthVolume(page)).toBe('-6');

  const library = await openSessionLibrary(page);
  await library.getByRole('button', { name: 'Load', exact: true }).click();
  await expect(editorModal(page)).toHaveCount(0);
  expect(await getSynthVolume(page)).toBe('-17');
});

test('Share links are generated only on request and the editor URL stays clean', async ({ page }) => {
  const shareApi = createShareApiMock();
  await shareApi.install(page);

  await useEdo(page, { divisions: 12, period: 1200 });
  await page.getByLabel('Scale name').fill('First tab');
  await page.getByRole('button', { name: '+', exact: true }).click();
  await expect(page.getByRole('tab')).toHaveCount(2);
  await useEdo(page, { divisions: 5, period: 1200 });
  await page.getByLabel('Scale name').fill('Second tab');

  expectCleanEditorUrl(page);

  const dialog = await openShareDialog(page);
  expect(shareApi.requests.posts).toHaveLength(0);
  await expect(dialog.getByLabel('Current tab link', {
    exact: true,
  })).toHaveCount(0);

  const currentUrl = await generateShareLink(dialog, 'scale');
  expect(shareApi.requests.posts).toHaveLength(1);
  expect(shareApi.requests.posts[0]).toMatchObject({
    kind: 'scale',
    name: 'Second tab',
  });
  expect(shareApi.requests.posts[0].payload.length).toBeGreaterThan(0);
  const current = expectShortLink(currentUrl);
  expect(current.searchParams.get('name')).toBe('Second tab');
  expect(current.searchParams.has('scale-data')).toBe(false);
  expect(current.searchParams.has('session-data')).toBe(false);

  const sessionUrl = await generateShareLink(dialog, 'session');
  expect(shareApi.requests.posts).toHaveLength(2);
  expect(shareApi.requests.posts[1]).toMatchObject({
    kind: 'session',
    name: 'Second tab',
  });
  const whole = expectShortLink(sessionUrl);
  expect(whole.searchParams.get('name')).toBe('Second tab');
  expect(whole.searchParams.get('shortcode'))
    .not.toBe(current.searchParams.get('shortcode'));
  expect(whole.searchParams.has('scale-data')).toBe(false);
  expect(whole.searchParams.has('session-data')).toBe(false);

  expectCleanEditorUrl(page);
  await closeDialog(page);

  await switchToTab(page, 1);
  await expect(page.getByLabel('Scale name')).toHaveValue('First tab');
  expectCleanEditorUrl(page);
});

test('Short shared links restore full state and do not carry saved libraries', async ({
  page,
  browser,
}) => {
  await useCustomRatios(page, { ratios: '1, 5/4, 3/2', period: '2' });
  await page.getByLabel('Scale name').fill('First tab');
  await addStep(page, 'Add notes');
  await page.getByLabel('Notes', { exact: true }).fill('7/4');
  await page.getByRole('button', { name: 'Transform', exact: true }).click();
  await page.getByRole('combobox', { name: 'Visualizer', exact: true })
    .selectOption('lattice');
  await expect(page.locator('#editor-lattice canvas')).toBeVisible();
  await page.getByRole('button', { name: '+', exact: true }).click();
  await expect(page.getByRole('tab')).toHaveCount(2);
  await useEdo(page, { divisions: 5, period: 1200 });
  await page.getByLabel('Scale name').fill('Second tab');

  await saveScale(page, 'Library only');
  let dialog = await openSessionSaveDialog(page);
  await dialog.getByLabel('Session name', { exact: true })
    .fill('Saved Session');
  await dialog.getByLabel('Description', { exact: true })
    .fill('Do not share the stored session library');
  await dialog.getByRole('button', { name: 'Save', exact: true }).click();
  await expect(dialog).toHaveCount(0);

  const shareApi = createShareApiMock();
  await shareApi.install(page);
  dialog = await openShareDialog(page);
  const currentUrl = await generateShareLink(dialog, 'scale');
  const sessionUrl = await generateShareLink(dialog, 'session');
  expect(shareApi.requests.posts[0].name).toBe('Second tab');
  expect(shareApi.requests.posts[1].name).toBe('Saved Session');
  const current = expectShortLink(currentUrl);
  const whole = expectShortLink(sessionUrl);
  expect(current.searchParams.get('name')).toBe('Second tab');
  expect(whole.searchParams.get('name')).toBe('Saved Session');
  await closeDialog(page);

  const freshContext = await browser.newContext({
    viewport: { width: 1280, height: 900 },
  });
  const freshPage = await freshContext.newPage();
  const browserErrors = [];
  freshPage.on('pageerror', (error) => browserErrors.push(error.stack || error.message));
  await shareApi.install(freshPage);

  try {
    await freshPage.goto(currentUrl);
    await expect(freshPage.locator('#editor-generator-type')).toBeVisible();
    await expect(freshPage.getByRole('tab')).toHaveCount(1);
    await expect(freshPage.getByLabel('Scale name')).toHaveValue('Second tab');
    await expect(freshPage.getByTestId('scale-ratios-entry')).toHaveCount(5);
    const currentBar = new URL(freshPage.url());
    expect(currentBar.searchParams.get('shortcode'))
      .toBe(current.searchParams.get('shortcode'));
    expect(currentBar.searchParams.has('scale-data')).toBe(false);
    expect(currentBar.searchParams.has('session-data')).toBe(false);

    let library = await openScaleLibrary(freshPage);
    await expect(library.getByText('No saved scales yet.')).toBeVisible();
    await closeDialog(freshPage);
    let sessionLibrary = await openSessionLibrary(freshPage);
    await expect(sessionLibrary.getByText('No saved sessions yet.'))
      .toBeVisible();
    await closeDialog(freshPage);

    await freshPage.goto(sessionUrl);
    await expect(freshPage.locator('#editor-generator-type')).toBeVisible();
    await expect(freshPage.getByRole('tab')).toHaveCount(2);
    await expect(freshPage.getByRole('tab', {
      name: '2',
      exact: true,
    })).toHaveAttribute('aria-selected', 'true');
    await expect(freshPage.getByLabel('Scale name')).toHaveValue('Second tab');
    await expect(freshPage.getByTestId('scale-ratios-entry')).toHaveCount(5);
    const sessionBar = freshPage.url();
    const loadedSessionBar = new URL(sessionBar);
    expect(loadedSessionBar.searchParams.get('shortcode'))
      .toBe(whole.searchParams.get('shortcode'));
    expect(loadedSessionBar.searchParams.get('name')).toBe('Saved Session');
    expect(loadedSessionBar.searchParams.has('scale-data')).toBe(false);
    expect(loadedSessionBar.searchParams.has('session-data')).toBe(false);

    library = await openScaleLibrary(freshPage);
    await expect(library.getByText('No saved scales yet.')).toBeVisible();
    await closeDialog(freshPage);
    sessionLibrary = await openSessionLibrary(freshPage);
    await expect(sessionLibrary.getByText('No saved sessions yet.'))
      .toBeVisible();
    await closeDialog(freshPage);

    await switchToTab(freshPage, 1);
    await expect(freshPage.getByLabel('Scale name')).toHaveValue('First tab');
    await expect(freshPage.getByTestId('scale-ratios-entry')).toHaveCount(4);
    await expect(freshPage.getByRole('combobox', {
      name: 'Visualizer',
      exact: true,
    })).toHaveValue('lattice');
    await expect(freshPage.getByText('Add notes: 7/4', { exact: true })
      .first()).toBeVisible();
    expect(freshPage.url()).toBe(sessionBar);
  } finally {
    await freshContext.close();
  }

  expect(browserErrors).toEqual([]);
});

test('Editor shares include synth settings and the external-storage notice', async ({
  page,
  browser,
}) => {
  const shareApi = createShareApiMock();
  await shareApi.install(page);
  await useEdo(page, { divisions: 12, period: 1200 });
  await page.getByLabel('Scale name').fill('Synth Share');
  await setSynthVolume(page, -17);

  const dialog = await openShareDialog(page);
  const intro = dialog.getByText(
    'Share links are generated only when requested.',
    { exact: true },
  );
  const persistence = dialog.getByText(
    'Sharing this will persist the session data in an external database.',
    { exact: true },
  );
  await expect(intro).toBeVisible();
  await expect(persistence).toBeVisible();
  expect((await persistence.boundingBox()).y)
    .toBeGreaterThan((await intro.boundingBox()).y);
  await expect(dialog.getByText(/MongoDB/i)).toHaveCount(0);

  const currentUrl = await generateShareLink(dialog, 'scale');
  const sessionUrl = await generateShareLink(dialog, 'session');
  await closeDialog(page);

  const freshContext = await browser.newContext({
    viewport: { width: 1280, height: 900 },
  });
  const freshPage = await freshContext.newPage();
  const browserErrors = [];
  freshPage.on('pageerror', (error) => {
    browserErrors.push(error.stack || error.message);
  });
  await shareApi.install(freshPage);

  try {
    await freshPage.goto(currentUrl);
    await expect(freshPage.locator('#editor-generator-type')).toBeVisible();
    await expect(freshPage.getByLabel('Scale name')).toHaveValue('Synth Share');
    expect(await getSynthVolume(freshPage)).toBe('-17');

    await freshPage.goto(sessionUrl);
    await expect(freshPage.locator('#editor-generator-type')).toBeVisible();
    await expect(freshPage.getByLabel('Scale name')).toHaveValue('Synth Share');
    expect(await getSynthVolume(freshPage)).toBe('-17');
  } finally {
    await freshContext.close();
  }

  expect(browserErrors).toEqual([]);
});

test('Scale explorer filters saved scales by size, text, and rational status', async ({
  page,
}) => {
  await useEdo(page, { divisions: 12, period: 1200 });
  await page.getByLabel('Scale name').fill('EDO Explorer');
  await saveScale(page, 'Equal divisions');

  await useCustomRatios(page, {
    ratios: '1, 3/2, 5/4',
    period: '2',
  });
  await page.getByLabel('Scale name').fill('JI Explorer');
  await saveScale(page, 'Just scale');

  const explorer = await openScaleLibrary(page);
  await expect(explorer.getByTestId('scale-explorer-count'))
    .toHaveText('2 matching scales');

  await explorer.getByLabel('Name or description', { exact: true }).fill('just');
  await expect(explorer.locator('[data-testid^="scale-library-entry-"]'))
    .toHaveCount(1);
  await expect(explorer.getByTestId('scale-library-entry-0'))
    .toContainText('JI Explorer');
  await expect(explorer.getByTestId('scale-library-entry-0'))
    .toContainText('rational');

  await explorer.getByLabel('Name or description', { exact: true }).fill('');
  await explorer.getByLabel('Size', { exact: true }).fill('12');
  await expect(explorer.locator('[data-testid^="scale-library-entry-"]'))
    .toHaveCount(1);
  await expect(explorer.getByTestId('scale-library-entry-0'))
    .toContainText('EDO Explorer');
  await expect(explorer.getByTestId('scale-library-entry-0'))
    .toContainText('non-rational');

  await explorer.getByLabel('Size', { exact: true }).fill('');
  await explorer.getByLabel('Rational?', { exact: true })
    .selectOption({ label: 'Rational' });
  await expect(explorer.locator('[data-testid^="scale-library-entry-"]'))
    .toHaveCount(1);
  await expect(explorer.getByTestId('scale-library-entry-0'))
    .toContainText('JI Explorer');
});

test('Scale explorer favorites can be marked, filtered, and persisted', async ({
  page,
}) => {
  await useEdo(page, { divisions: 12, period: 1200 });
  await page.getByLabel('Scale name').fill('EDO Favorites');
  await saveScale(page, 'Equal divisions');

  await useCustomRatios(page, {
    ratios: '1, 3/2, 5/4',
    period: '2',
  });
  await page.getByLabel('Scale name').fill('JI Favorites');
  await saveScale(page, 'Just scale');

  const explorer = await openScaleLibrary(page);
  const jiEntry = explorer
    .locator('[data-testid^="scale-library-entry-"]')
    .filter({ hasText: 'JI Favorites' });
  const favorite = jiEntry.getByTestId('scale-library-favorite');
  await expect(favorite).toHaveAttribute('aria-pressed', 'false');
  await favorite.click();
  await expect(favorite).toHaveAttribute('aria-pressed', 'true');

  const favoritesOnly = explorer.getByTestId('scale-explorer-favorites-only');
  await favoritesOnly.click();
  await expect(favoritesOnly).toBeChecked();
  await expect(explorer.getByTestId('scale-explorer-count'))
    .toHaveText('1 matching scale');
  await expect(explorer.locator('[data-testid^="scale-library-entry-"]'))
    .toHaveCount(1);
  await expect(explorer.getByTestId('scale-library-entry-0'))
    .toContainText('JI Favorites');

  await page.reload();
  await expect(page.locator('#editor-generator-type')).toBeVisible();
  const reopened = await openScaleLibrary(page);
  const reopenedJi = reopened
    .locator('[data-testid^="scale-library-entry-"]')
    .filter({ hasText: 'JI Favorites' });
  await expect(reopenedJi.getByTestId('scale-library-favorite'))
    .toHaveAttribute('aria-pressed', 'true');
});

test('Scale explorer exports the collection as EDN, JSON, and scl/kbm zip', async ({
  page,
}) => {
  await useEdo(page, { divisions: 12, period: 1200 });
  await page.getByLabel('Scale name').fill('EDO Collection');
  await saveScale(page, 'Equal divisions');

  await useCustomRatios(page, {
    ratios: '1, 3/2, 5/4',
    period: '2',
  });
  await page.getByLabel('Scale name').fill('JI Collection');
  await saveScale(page, 'Just intervals');

  const explorer = await openScaleLibrary(page);

  const [ednDownload] = await Promise.all([
    page.waitForEvent('download'),
    explorer.getByRole('button', {
      name: 'Export collection as EDN',
      exact: true,
    }).click(),
  ]);
  expect(ednDownload.suggestedFilename()).toBe('erv-scale-collection.edn');
  const ednText = await fs.promises.readFile(await ednDownload.path(), 'utf8');
  expect(ednText).toContain(':format :erv-web/scale-collection');
  expect(ednText).toContain('EDO Collection');
  expect(ednText).toContain('JI Collection');
  expect(ednText).toContain(':rational? false');
  expect(ednText).toContain(':rational? true');
  expect(ednText).toContain(':bounded-ratio 3/2');
  expect(ednText).toContain(':erv/exact-bounded-ratio "3/2"');
  expect(ednText).toContain(':erv/exact-ratio "3/2"');
  await expect(explorer.getByTestId('scale-explorer-export-status'))
    .toHaveText('Exported 2 scales as EDN.');

  const [jsonDownload] = await Promise.all([
    page.waitForEvent('download'),
    explorer.getByRole('button', {
      name: 'Export collection as JSON',
      exact: true,
    }).click(),
  ]);
  expect(jsonDownload.suggestedFilename()).toBe('erv-scale-collection.json');
  const jsonText = await fs.promises.readFile(
    await jsonDownload.path(),
    'utf8',
  );
  const collectionJson = JSON.parse(jsonText);
  expect(collectionJson.format).toBe('erv-web/scale-collection');
  expect(collectionJson.version).toBe(1);
  expect(collectionJson.scales.map((scale) => scale.name))
    .toEqual(['EDO Collection', 'JI Collection']);
  expect(collectionJson.scales.map((scale) => scale['rational?']))
    .toEqual([false, true]);
  const exactNote = collectionJson.scales[1].scale.find(
    (note) => note['erv/exact-bounded-ratio'] === '3/2',
  );
  expect(exactNote['bounded-ratio']).toBe(1.5);
  expect(exactNote['bounding-period']).toBe(2);
  expect(exactNote['erv/exact-bounding-period']).toBe('2');
  expect(collectionJson.scales[0]['scale-data']).toBeUndefined();
  expect(jsonText).toContain('"erv/exact-ratio": "3/2"');
  await expect(explorer.getByTestId('scale-explorer-export-status'))
    .toHaveText('Exported 2 scales as JSON.');

  const [zipDownload] = await Promise.all([
    page.waitForEvent('download'),
    explorer.getByRole('button', {
      name: 'Download collection as .scl + .kbm zip',
      exact: true,
    }).click(),
  ]);
  expect(zipDownload.suggestedFilename())
    .toBe('erv-scale-collection-scl-kbm.zip');
  const zipBytes = new Uint8Array(
    await fs.promises.readFile(await zipDownload.path()),
  );
  const zipped = unzipSync(zipBytes);
  expect(Object.keys(zipped).sort()).toEqual([
    'EDO Collection.kbm',
    'EDO Collection.scl',
    'JI Collection.kbm',
    'JI Collection.scl',
  ]);
  expect(strFromU8(zipped['EDO Collection.scl']))
    .toContain('! EDO Collection.scl');
  expect(strFromU8(zipped['JI Collection.kbm']))
    .toContain('! JI Collection.kbm');
  await expect(explorer.getByTestId('scale-explorer-export-status'))
    .toHaveText('Exported 2 scales as .scl + .kbm.');
});
