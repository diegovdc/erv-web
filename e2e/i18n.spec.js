const { test, expect } = require('./fixtures');

test('Spanish override applies, persists, and is removed from the query string', async ({ page }) => {
  await page.goto('/?lang=es-MX&keep=yes#section');

  await expect(page).toHaveTitle('Explorador de afinaciones de Erv Wilson');
  await expect(page.locator('html')).toHaveAttribute('lang', 'es');

  const url = new URL(page.url());
  expect(url.searchParams.has('lang')).toBe(false);
  expect(url.searchParams.get('keep')).toBe('yes');
  expect(url.hash).toBe('#section');
  expect(await page.evaluate(
    () => localStorage.getItem('erv-web/i18n/locale'),
  )).toBe('es');

  await page.reload();
  await expect(page).toHaveTitle('Explorador de afinaciones de Erv Wilson');
  await expect(page.locator('html')).toHaveAttribute('lang', 'es');

  await page.getByRole('button', { name: 'Ajustes MIDI', exact: true }).click();
  const modal = page.locator('[data-wilson-modal]');
  await expect(modal.getByRole('heading', {
    name: 'Configuración MIDI',
    exact: true,
  })).toBeVisible();
  await expect(modal.getByRole('button', {
    name: 'Activar MIDI',
    exact: true,
  })).toBeVisible();
  await expect(modal.getByRole('heading', {
    name: 'Filtro',
    exact: true,
  })).toBeVisible();
  await modal.locator('[data-testid="midi-presets-section"] summary').click();
  await expect(modal.getByRole('button', {
    name: 'Guardar preajuste',
    exact: true,
  })).toBeVisible();
  await modal.getByRole('button', {
    name: 'Cerrar diálogo',
    exact: true,
  }).click();

  await page.goto('/editor');
  await expect(page.getByRole('button', {
    name: 'Biblioteca de escalas',
    exact: true,
  })).toBeVisible();
  await page.getByRole('button', {
    name: 'Biblioteca de escalas',
    exact: true,
  }).click();
  await expect(page.getByRole('heading', {
    name: 'Explorador de escalas',
    exact: true,
  })).toBeVisible();
});

test.describe('Spanish browser locale', () => {
  test.use({ locale: 'es-MX' });

  test('is detected without being persisted', async ({ page }) => {
    await page.goto('/');
    await expect(page).toHaveTitle('Explorador de afinaciones de Erv Wilson');
    await expect(page.locator('html')).toHaveAttribute('lang', 'es');
    expect(new URL(page.url()).searchParams.has('lang')).toBe(false);
    expect(await page.evaluate(
      () => localStorage.getItem('erv-web/i18n/locale'),
    )).toBeNull();
  });
});

test.describe('unsupported browser locale', () => {
  test.use({ locale: 'fr-FR' });

  test('falls back to English without persisting', async ({ page }) => {
    await page.goto('/');
    await expect(page).toHaveTitle("Erv Wilson's Tunings Explorer");
    await expect(page.locator('html')).toHaveAttribute('lang', 'en');
    expect(await page.evaluate(
      () => localStorage.getItem('erv-web/i18n/locale'),
    )).toBeNull();
  });
});

test('Meru share links omit the language query parameter', async ({ page }) => {
  const formula = 'Hn = Hn-2 + Hn-1';
  await page.goto(`/meru-catalog?formula=${encodeURIComponent(formula)}`);
  const shareButton = page.getByRole('button', {
    name: 'Share this formula',
    exact: true,
  });
  await expect(shareButton).toBeVisible();

  await page.evaluate(() => {
    const url = new URL(window.location.href);
    url.searchParams.set('lang', 'es');
    window.history.replaceState(window.history.state, '', url);
    window.__copiedShareUrl = null;
    Object.defineProperty(window.navigator, 'clipboard', {
      configurable: true,
      value: {
        writeText: async (text) => {
          window.__copiedShareUrl = text;
        },
      },
    });
  });

  await shareButton.click();
  await expect(page.getByRole('heading', {
    name: 'Share formula',
    exact: true,
  })).toBeVisible();
  await page.getByRole('button', { name: 'Copy link', exact: true }).click();
  await page.waitForFunction(() => window.__copiedShareUrl !== null);

  const copied = await page.evaluate(() => window.__copiedShareUrl);
  const shareUrl = new URL(copied);
  expect(shareUrl.searchParams.has('lang')).toBe(false);
  expect(shareUrl.searchParams.get('formula')).toBe(formula);
});

test('Spanish home and tool-page headings render without a language query parameter', async ({ page }) => {
  await page.goto('/?lang=es');
  await expect(page.getByRole('heading', {
    name: 'Herramientas para explorar el diseño de escalas a partir de las ideas de Erv Wilson',
    exact: true,
  })).toBeVisible();
  await expect(page.getByRole('link', {
    name: 'Editor de escalas',
    exact: true,
  })).toBeVisible();
  await expect(page.getByRole('link', {
    name: 'Experiencia armónica',
    exact: true,
  })).toBeVisible();

  const pages = [
    ['/moments-of-symmetry', 'Calculadora de momentos de simetría'],
    ['/moments-of-symmetry-v2', 'Calculadora de momentos de simetría (V2)'],
    ['/marwa-permutations', 'Permutaciones de Marwa'],
    ['/cps', 'Creador de conjuntos de productos combinados'],
    ['/cps-colors', 'Creador de colores CPS'],
    ['/constant-structure-analyzer', 'Analizador de estructura constante'],
    ['/lattice-maker', 'Creador de retículas'],
    ['/beating-analyzer', 'Analizador de batidos'],
    ['/meru-catalog', 'Catálogo Mount Meru'],
    ['/midi-test', 'Prueba MIDI'],
    ['/harmonic-experience', 'Experiencia armónica'],
    ['/voice-leading', 'Herramienta de conducción de voces'],
  ];

  for (const [path, heading] of pages) {
    await page.goto(path);
    await expect(page.getByRole('heading', {
      name: heading,
      exact: true,
    })).toBeVisible();
  }
});

test('Spanish Harmonic Experience controls are translated', async ({ page }) => {
  await page.goto('/harmonic-experience?lang=es');

  await expect(page.getByRole('heading', {
    name: 'Experiencia armónica',
    exact: true,
  })).toBeVisible();
  await expect(page.getByRole('button', {
    name: 'Iniciar drone',
    exact: true,
  })).toBeVisible();
  await expect(page.getByRole('button', {
    name: 'Iniciar entrenador',
    exact: true,
  })).toBeVisible();
  await expect(page.getByRole('button', {
    name: 'Pantalla completa',
    exact: true,
  })).toBeVisible();
  await expect(page.getByRole('button', {
    name: 'Subir esta altura un periodo',
    exact: true,
  })).toBeVisible();
  await expect(page.getByRole('button', {
    name: 'Subir todas las notas del entrenador un periodo',
    exact: true,
  })).toBeVisible();
  await expect(page.getByTestId('harmonic-reference-keyboard')).toBeVisible();
});
