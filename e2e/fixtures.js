const base = require('@playwright/test');

const test = base.test.extend({
  page: async ({ page }, use) => {
    const errors = [];
    page.on('pageerror', (error) => errors.push(error.stack || error.message));
    await use(page);
    base.expect(errors, 'uncaught browser errors').toEqual([]);
  },
});

module.exports = {
  test,
  expect: base.expect,
};
