const { expect } = require('@playwright/test');

async function openEditor(page) {
  await page.goto('/editor');
  await expect(page.locator('#editor-generator-type')).toBeVisible();
}

async function chooseGenerator(page, type) {
  await page.locator('#editor-generator-type').selectOption(type);
  await page.getByRole('button', { name: 'Choose a tuning' }).click();
}

async function openGenerator(page, type, openLabel) {
  await page.locator('#editor-generator-type').selectOption(type);
  const chooseButton = page.getByRole('button', { name: 'Choose a tuning' });
  if ((await chooseButton.count()) > 0) {
    await chooseButton.click();
  } else {
    await page.getByRole('button', { name: openLabel, exact: true }).click();
  }
}

async function fillEdo(page, { divisions = 31, period = 700 } = {}) {
  const modal = page.locator('[data-wilson-modal]');
  await modal.getByLabel('Divisions').fill(String(divisions));
  await modal.getByLabel('Period (cents)').fill(String(period));
  await modal.getByRole('button', { name: 'Generate EDO' }).click();
  await expect(modal.getByRole('heading', {
    name: `${divisions}-EDO · ${period}c preview`,
    exact: true,
  })).toBeVisible();
  return modal;
}

async function generateEdo(page, options = {}) {
  await chooseGenerator(page, 'edo');
  return fillEdo(page, options);
}

async function useEdo(page, options = {}) {
  const { divisions = 12, period = 1200 } = options;
  await openGenerator(page, 'edo', 'Open EDO generator');
  const modal = await fillEdo(page, options);
  await modal.getByRole('button', { name: 'Use this scale' }).click();
  await expect(page.locator('[data-wilson-modal]')).toHaveCount(0);
  await expect(page.getByText(
    `EDO ${divisions} · period ${period}c · ${divisions} notes`,
    { exact: true },
  )).toBeVisible();
}

async function addStep(page, typeLabel) {
  await page.getByRole('button', { name: '+ Add new step' }).click();
  await page.getByRole('button', { name: typeLabel, exact: true }).click();
}

async function useCustomRatios(page, { ratios = '1, 3, 5/4', period = '2' } = {}) {
  await openGenerator(page, 'custom-ratios',
    'Open Custom (ratios->scale) generator');
  const modal = page.locator('[data-wilson-modal]');
  await modal.getByLabel('Ratios', { exact: true }).fill(ratios);
  await modal.getByLabel('Period', { exact: true }).fill(period);
  await modal.getByRole('button', { name: 'Generate Custom' }).click();
  await modal.getByRole('button', { name: 'Use this scale' }).click();
  await expect(page.locator('[data-wilson-modal]')).toHaveCount(0);
}

async function prepareTransformer(page) {
  await useEdo(page, { divisions: 12, period: 1200 });
  await addStep(page, 'MOS transformation');
  await page.locator('.wt__mos-form')
    .getByLabel('Generator', { exact: true })
    .fill('5');
  await expect(page.getByRole('combobox', {
    name: 'MOS pattern',
    exact: true,
  })).toBeEnabled();
}

module.exports = {
  openEditor,
  chooseGenerator,
  openGenerator,
  generateEdo,
  useEdo,
  useCustomRatios,
  addStep,
  prepareTransformer,
};
