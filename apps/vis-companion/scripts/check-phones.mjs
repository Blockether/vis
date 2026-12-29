import assert from 'node:assert/strict';
import { expectedScale } from './check-icons.mjs';

// Probe the target itself, including its invisible extension. Adjacent controls
// must not intercept taps at either edge.
async function hitArea(control) {
  const hits = await control.evaluate((node) => {
    const rect = node.getBoundingClientRect();
    const x = rect.left + rect.width / 2;
    const y = rect.top + rect.height / 2;
    return [-21, 0, 21].map((dy) => node.contains(document.elementFromPoint(x, y + dy)));
  });
  assert.deepEqual(hits, [true, true, true], String(control));
}

export async function checkPhones(browser, base) {
  const page = await browser.newPage({ viewport: { width: 320, height: 640 }, isMobile: true, hasTouch: true, reducedMotion: 'reduce' });
  try {
    await page.addInitScript(() => localStorage.setItem('CapacitorStorage.vis.themePref', 'modern-light'));
    await page.goto(base + 'look.html?scene=Settings&state=navigation&theme=modern-light');
    await page.waitForSelector('body[data-look-ready=navigation]');
    const search = page.getByRole('searchbox', { name: 'Search settings' });
    await hitArea(search);
    await search.fill('Theme');
    await hitArea(page.getByRole('button', { name: 'Clear settings search' }));
    await page.getByRole('button', { name: 'Clear settings search' }).click();
    await page.getByRole('button', { name: 'Application', exact: true }).click();
    const theme = page.getByRole('combobox', { name: 'Theme' });
    await theme.waitFor();
    await page.evaluate(() => document.fonts.ready);
    for (const width of [320, 359, 360, 390, 430, 639, 640, 320]) {
      await page.setViewportSize({ width, height: 640 });
      const { action, row, header, compact } = expectedScale(width, false);
      if (width === 640) {
        assert.equal(await theme.evaluate((node) => node.offsetHeight), compact);
        continue;
      }
      const result = await page.evaluate(() => {
        const rect = (selector) => document.querySelector(selector).getBoundingClientRect();
        const trigger = rect('[aria-label=Theme]');
        const mode = rect('[data-slot=toggle-group]');
        const content = document.querySelector('.settings-content');
        return {
          sizes: [rect('[data-slot=dialog-header]').height, rect('[aria-label="All settings"] svg').height,
            trigger.height, rect('[aria-label=Theme] svg').height, mode.height, rect('th[scope=row]').height],
          aligned: trigger.left === mode.left && trigger.right === mode.right,
          overflow: content.scrollWidth - content.clientWidth,
        };
      });
      assert.deepEqual(result, { sizes: [header, action, compact, row, compact, compact], aligned: true, overflow: 0 }, 'Settings at ' + width);
      for (const selector of ['[aria-label="All settings"]', '[data-slot="close-button"]']) {
        assert.ok(await page.locator(selector).first().evaluate((node) => {
          const box = node.getBoundingClientRect();
          return [1, 43].every((y) => node.contains(document.elementFromPoint(box.x + box.width / 2, y)));
        }), selector + ' lost part of its touch target at ' + width);
      }
      await hitArea(theme);
      const buttons = await page.getByRole('radio').all();
      assert.equal(buttons.length, 3);
      for (const button of buttons) await hitArea(button);
    }
    await theme.click();
    const menu = page.getByRole('listbox');
    await menu.waitFor();
    assert.ok(await menu.evaluate((node) => {
      const box = node.getBoundingClientRect();
      return box.left >= 0 && box.right <= innerWidth && box.bottom <= innerHeight;
    }));
    await page.getByRole('option', { name: 'Tokyo', exact: true }).click();
    await page.getByRole('radio', { name: 'Dark', exact: true }).click();
    await page.locator('html[data-theme=tokyonight-moon]').waitFor({ state: 'attached' });
    assert.equal(await page.getByRole('radiogroup', { name: 'Dark variant' }).count(), 0);
    const mode = page.getByRole('radiogroup', { name: 'Mode' });
    assert.ok(await mode.evaluate((node) => node.scrollWidth <= node.clientWidth));
    for (const button of await mode.getByRole('radio').all()) await hitArea(button);
    await page.getByRole('button', { name: 'All settings' }).click();
    await search.waitFor();
  } finally {
    await page.close();
  }
}
