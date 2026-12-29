import assert from 'node:assert/strict';
import { expectedScale } from './check-icons.mjs';

async function checkApplicationRows(page, height, diagnostics = height) {
  const gap = await page.locator('[data-transcript-preview]').evaluate((preview) => {
    const request = preview.querySelector('[data-search-side="request"]');
    return request.getBoundingClientRect().top - preview.getBoundingClientRect().top - preview.clientTop;
  });
  assert.equal(gap, 0, 'The first message starts at the top inside the preview border');
  const { frames, rows, type } = await page.evaluate(() => {
    const table = document.querySelector('[aria-label="Application diagnostics"]');
    const frames = ['Theme', 'Mode'].map((name) => {
      const el = document.querySelector('[aria-label="' + name + '"]');
      return [el.offsetHeight, el.clientHeight, getComputedStyle(el).borderTopWidth];
    });
    const rows = Array.from(table.rows, (row) => row.getBoundingClientRect().height);
    const text = [...document.querySelectorAll('.appearance-choices .type-picker-value'),
      ...Array.from(table.querySelectorAll('th, td'), (cell) => cell.firstElementChild ?? cell)];
    const type = Array.from(new Set(text.map((node) => {
      const css = getComputedStyle(node);
      return css.fontSize + '/' + css.lineHeight;
    })));
    return { frames, rows, type };
  });
  const frame = [height, height - 2, '1px'];
  assert.deepEqual(frames, [frame, frame], 'Theme and Mode share a frame');
  assert.deepEqual(rows, Array(6).fill(diagnostics), 'All diagnostic rows follow the same height');
  assert.deepEqual(type, ['12px/18px'], 'Picker values and both diagnostic columns share a line height');
}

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
    for (const [width, height] of [[320, 640], [359, 640], [360, 640], [390, 844], [430, 932],
      [568, 320], [639, 640], [640, 640], [740, 716], [844, 390], [768, 1024], [320, 640]]) {
      await page.setViewportSize({ width, height });
      await checkApplicationRows(page, 28);
      await hitArea(theme);
      const buttons = await page.getByRole('radio').all();
      assert.equal(buttons.length, 3);
      for (const button of buttons) await hitArea(button);
      if (width >= 640) continue;
      const { action, row, header } = expectedScale(width, false);
      const result = await page.evaluate(() => {
        const rect = (selector) => document.querySelector(selector).getBoundingClientRect();
        const trigger = rect('[aria-label=Theme]');
        const mode = rect('[data-slot=toggle-group]');
        const content = document.querySelector('.settings-content');
        return {
          sizes: [rect('[data-slot=dialog-header]').height, rect('[aria-label="All settings"] svg').height,
            rect('[aria-label=Theme] svg').height],
          aligned: trigger.left === mode.left && trigger.right === mode.right,
          overflow: content.scrollWidth - content.clientWidth,
        };
      });
      assert.deepEqual(result, { sizes: [header, action, row], aligned: true, overflow: 0 }, 'Settings at ' + width);
      for (const selector of ['[aria-label="All settings"]', '[data-slot="close-button"]']) {
        assert.ok(await page.locator(selector).first().evaluate((node) => {
          const box = node.getBoundingClientRect();
          return [1, 43].every((y) => node.contains(document.elementFromPoint(box.x + box.width / 2, y)));
        }), selector + ' lost part of its touch target at ' + width);
      }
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
    // At the two-column breakpoint the commit suffix must fit in the value cell.
    await page.setViewportSize({ width: 640, height: 480 });
    await page.evaluate(() => document.fonts.ready);
    await checkApplicationRows(page, 28);
    await page.setViewportSize({ width: 320, height: 640 });
    assert.equal(await page.getByRole('radiogroup', { name: 'Dark variant' }).count(), 0);
    const mode = page.getByRole('radiogroup', { name: 'Mode' });
    assert.ok(await mode.evaluate((node) => node.scrollWidth <= node.clientWidth));
    for (const button of await mode.getByRole('radio').all()) await hitArea(button);
    await page.getByRole('button', { name: 'All settings' }).click();
    await search.waitFor();
  } finally {
    await page.close();
  }

  const desktop = await browser.newPage({ viewport: { width: 1280, height: 900 }, reducedMotion: 'reduce' });
  try {
    await desktop.goto(base + 'look.html?scene=Settings&state=navigation&theme=blockether-light');
    await desktop.getByRole('button', { name: 'Application', exact: true }).click();
    await desktop.locator('th[scope=row]').first().waitFor();
    await desktop.evaluate(() => document.fonts.ready);
    await checkApplicationRows(desktop, 28);
    const override = await desktop.addStyleTag({ content: ':root { --vis-picker-height: 38px; }' });
    await checkApplicationRows(desktop, 38);
    const table = await desktop.addStyleTag({ content: ':root { --vis-diagnostics-row-height: 28px; }' });
    await checkApplicationRows(desktop, 38, 28);
    await table.evaluate((el) => el.remove());
    await override.evaluate((el) => el.remove());
    for (const [width, height] of [[740, 716], [740, 360], [639, 360], [390, 844], [320, 800], [1280, 900]]) {
      await desktop.setViewportSize({ width, height });
      await checkApplicationRows(desktop, 28);
    }
    const shared = await desktop.addStyleTag({ content: ':root { --vis-application-row-height: 34px; }' });
    await checkApplicationRows(desktop, 34);
    await shared.evaluate((el) => el.remove());
    await checkApplicationRows(desktop, 28);
  } finally {
    await desktop.close();
  }
}
