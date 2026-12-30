import assert from 'node:assert/strict';
import { expectedScale } from './check-icons.mjs';

export async function checkMachineFields(browser, base) {
  for (const touch of [true, false]) await checkFields(browser, base, touch);
}

async function checkFields(browser, base, touch) {
  const page = await browser.newPage({ reducedMotion: 'reduce', isMobile: touch, hasTouch: touch });
  try {
    await page.goto(base + 'tests/pages/index.html?page=Settings&state=navigation&theme=tokyonight-day');
    await page.waitForSelector('body[data-page-ready=navigation]');
    await page.getByRole('button', { name: 'Add machine', exact: true }).click();
    const fields = page.locator('.settings-content [data-slot=input]');
    await page.getByLabel('Bearer token', { exact: true }).waitFor();
    for (const width of [1280, 640, 639, 390, 360, 359, 320, 1280]) {
      await page.setViewportSize({ width, height: 800 });
      const { compact } = expectedScale(width, !touch && width >= 640, touch);
      const heights = await fields.evaluateAll((inputs) => inputs.map((el) => el.offsetHeight));
      assert.deepEqual(heights, [compact, compact], 'Machine fields at ' + width);
      if (touch) {
        const reachable = await fields.evaluateAll((inputs) => inputs.map((el) => {
          const rect = el.getBoundingClientRect();
          const x = rect.left + rect.width / 2;
          const top = rect.top + rect.height / 2 - 22;
          return [1, 43].every((y) => el.parentElement.contains(document.elementFromPoint(x, top + y)));
        }));
        assert.deepEqual(reachable, [true, true], 'Machine touch targets at ' + width);
      }
      if (width >= 640) assert.equal(await page.locator('.settings-view nav .search-band').evaluate((el) => el.offsetHeight), compact);
    }
    if (touch) return;
    for (const theme of ['tokyonight-day', 'tokyonight-moon', 'paper', 'high-contrast-light',
      'high-contrast-dark', 'solarized-light', 'solarized-dark', 'modern-light', 'modern-dark', 'blockether-light', 'blockether-dark']) {
      const colors = await fields.evaluateAll((inputs, theme) => {
        document.documentElement.dataset.theme = theme;
        const ctx = document.createElement('canvas').getContext('2d');
        const rgb = (node) => {
          ctx.clearRect(0, 0, 1, 1);
          ctx.fillStyle = getComputedStyle(node).backgroundColor;
          ctx.fillRect(0, 0, 1, 1);
          return [...ctx.getImageData(0, 0, 1, 1).data];
        };
        let panel = inputs[0].parentElement;
        while (panel && !rgb(panel)[3]) panel = panel.parentElement;
        return { fields: inputs.map(rgb), panel: rgb(panel), edges: inputs.map((el) => getComputedStyle(el).borderTopWidth) };
      }, theme);
      assert.equal(colors.fields.length, 2);
      assert.deepEqual(colors.edges, ['1px', '1px'], theme);
      assert.deepEqual(colors.fields[0], colors.fields[1], theme);
      assert.equal(colors.fields[0][3], 255, theme);
      assert.notDeepEqual(colors.fields[0], colors.panel, theme + ' machine fields blend into the panel');
    }
  } finally {
    await page.close();
  }
}
