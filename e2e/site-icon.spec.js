const { test, expect } = require('./fixtures');

const iconPalettes = ['spectrum', 'nocturne', 'terrain', 'piano'];

const routes = [
  '/',
  '/editor',
  '/moments-of-symmetry',
  '/moments-of-symmetry-v2',
  '/marwa-permutations',
  '/cps',
  '/cps-colors',
  '/constant-structure-analyzer',
  '/lattice-maker',
  '/harmonic-experience',
  '/voice-leading',
  '/beating-analyzer',
  '/meru-catalog',
  '/midi-test',
  '/design-system-tailwind',
  '/design-system-tailwind-spectrum',
  '/design-system-tailwind-nocturne',
  '/design-system-tailwind-terrain',
  '/design-system-palettes',
];

test('home button and favicon use the same random icon palette', async ({ page }) => {
  await page.goto('/');
  const home = page.getByTestId('site-home-link');
  await expect(home).toBeVisible();
  await expect(home).toHaveAttribute('href', '/');
  await expect(home).toHaveAttribute('aria-label', 'Back to main menu');

  const palette = await home.getAttribute('data-icon-palette');
  expect(iconPalettes).toContain(palette);
  await expect(home.locator('img')).toHaveAttribute(
    'src',
    `/site-icons/home/home-w-${palette}.svg`,
  );
  await expect(page.locator('[data-site-icon]'))
    .toHaveAttribute('data-site-icon', palette);

  const faviconLinks = [
    ['site-favicon-ico', 'favicon.ico'],
    ['site-favicon-svg', 'favicon.svg'],
    ['site-favicon-16', 'favicon-16x16.png'],
    ['site-favicon-32', 'favicon-32x32.png'],
    ['site-favicon-48', 'favicon-48x48.png'],
    ['site-favicon-apple', 'apple-touch-icon.png'],
  ];
  for (const [id, filename] of faviconLinks) {
    await expect(page.locator(`#${id}`)).toHaveAttribute(
      'href',
      `/site-icons/favicons/${palette}/${filename}`,
    );
  }

  for (const [id, filename] of faviconLinks) {
    const href = `/site-icons/favicons/${palette}/${filename}`;
    const response = await page.request.get(new URL(href, page.url()).toString());
    expect(response.ok(), `${id} should exist at ${href}`).toBe(true);
  }
});

test('home button appears left of every page heading', async ({ page }) => {
  test.setTimeout(180_000);
  for (const route of routes) {
    await page.goto(route);
    const home = page.getByTestId('site-home-link');
    await expect(home).toBeVisible();
    await expect(home).toHaveAttribute('href', '/');
    await expect(home).toHaveCount(1);

    if (route === '/editor') {
      await expect(page.getByTestId('editor-session-header')
        .getByTestId('site-home-link')).toBeVisible();
    } else {
      const heading = page.getByTestId('site-page-heading');
      await expect(heading).toHaveCount(1);
      await expect(page.locator(
        '[data-testid="site-page-heading"] > [data-testid="site-home-link"] + h1',
      )).toHaveCount(1);
    }
  }
});
