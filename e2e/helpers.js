const { expect } = require('@playwright/test');

async function openEditor(page) {
  await page.goto('/editor');
  await expect(page.locator('#editor-generator-type')).toBeVisible();
}

async function chooseGenerator(page, type) {
  await page.locator('#editor-generator-type').selectOption(type);
  await page.getByRole('button', { name: 'Choose a tuning' }).click();
}

async function generateEdo(page, { divisions = 31, period = 700 } = {}) {
  await chooseGenerator(page, 'edo');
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

async function useEdo(page, options = {}) {
  const { divisions = 12, period = 1200 } = options;
  const modal = await generateEdo(page, options);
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
  generateEdo,
  useEdo,
  addStep,
  prepareTransformer,
};
