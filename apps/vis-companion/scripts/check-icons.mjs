import assert from 'node:assert/strict';

// Check the actual glyph. A button can set a different role than the SVG class.
async function sizes(page, selectors) {
  return page.evaluate((targets) => targets.map((selector) => {
    const node = document.querySelector(selector);
    if (!node) throw new Error('Missing ' + selector);
    const { width, height } = getComputedStyle(node);
    if (width !== height) throw new Error(selector + ' is not square');
    return parseFloat(width);
  }), selectors);
}

async function check(page, selectors, initial, changes) {
  assert.deepEqual(await sizes(page, selectors), initial);
  for (const [css, expected] of changes) {
    const style = await page.addStyleTag({ content: css });
    try {
      assert.deepEqual(await sizes(page, selectors), expected, css);
    } finally {
      await style.evaluate((node) => node.remove());
    }
    assert.deepEqual(await sizes(page, selectors), initial);
  }
}

// Expected CSS pixels. Keep these independent of the stylesheet under test.
export function expectedScale(width, mouse, touch = !mouse) {
  const size = touch ? { compact: 32, header: 32 } : { compact: 28, header: 28 };
  if (mouse || width < 360) return { action: 16, row: 14, mark: 12, ...size };
  if (width < 640) return { action: 18, row: 15, mark: 13, ...size };
  return { action: 20, row: 16, mark: 14, ...size };
}

export async function checkControlIcons(page, width, mouse) {
  const { row, mark } = expectedScale(width, mouse);
  await check(page, [
    '.settings-view .lucide-search',
    'button.search-band .lucide-search',
    '.search-band .lucide-eraser',
    '[aria-label=Theme] svg',
    '.transcript-column .lucide-search',
    '.transcript-column .lucide-eraser',
    '[aria-label=Column] svg',
    '.transcript-column .lucide-copy',
  ], [row, row, mark, row, row, mark, row, mark], [
    // Every control inherits the shared roles. A rule on a component stays inside it.
    [':root { --icon-row: 19px; --icon-mark: 15px; }', [19, 19, 15, 19, 19, 15, 19, 15]],
    ['.transcript-column { --icon-row: 17px; --icon-mark: 11px; }', [row, row, mark, row, 17, 11, 17, 11]],
    ['.search-band { --icon-row: 21px; --icon-mark: 11px; }', [21, 21, 11, row, 21, 11, row, mark]],
    ['.search-band { --icon-row: 17px; } .settings-view .search-band:not([data-transcript-preview] *) { --icon-row: 20px; }',
      [20, 17, mark, row, 17, mark, row, mark]],
    ['[data-slot="copy-button"] { --icon-mark: 15px; }', [row, row, mark, row, row, mark, row, 15]],
    ['[data-slot="select-trigger"] { --icon-row: 22px; }', [row, row, mark, 22, row, mark, 22, mark]],
    // The nearest rule wins over the shared value.
    [':root { --icon-row: 19px; } .search-band { --icon-row: 21px; }', [21, 21, mark, 19, 21, mark, 19, mark]],
  ]);
}

export async function checkSessionIcons(page, width, touch) {
  const mouse = width >= 640 && !touch;
  const { action, row } = expectedScale(width, mouse);
  const header = '[data-session-header] .lucide-panel-right';
  const send = '[data-composer-card] .lucide-arrow-up';
  await check(page, [
    header, '[data-session-header] .lucide-chevron-down', send, '[data-composer-card] .lucide-square',
    '[data-live-phase] .lucide-clock', '[data-live-phase] .lucide-list-plus',
  ], [action, row, action, action, row, row], [
    [':root { --icon-action: 22px; --icon-row: 19px; }', [22, 19, 22, 22, 19, 19]],
    ['[data-session-header] { --icon-action: 22px; --icon-row: 18px; }', [22, 18, action, action, row, row]],
    ['[data-composer-card] { --icon-action: 24px; }', [action, row, 24, 24, row, row]],
    ['[data-live-phase] { --icon-row: 18px; }', [action, row, action, action, 18, 18]],
    // The live status stands outside the transcript.
    ['.transcript-column { --icon-row: 18px; }', [action, row, action, action, row, row]],
  ]);
  for (const size of [12, 28]) {
    const style = await page.addStyleTag({ content: ':root { --icon-action: ' + size + 'px; }' });
    try {
      assert.deepEqual(await sizes(page, [header, send]), [size, size]);
      for (const selector of [header, send]) {
        assert.equal(await page.locator(selector).evaluate((icon) => {
          const { left, top, width, height } = icon.getBoundingClientRect();
          return document.elementFromPoint(left + width / 2, top + height / 2)?.closest('button') === icon.closest('button');
        }), true, selector);
      }
    } finally {
      await style.evaluate((node) => node.remove());
    }
  }
}

export async function checkModelIcons(page, width, mouse) {
  const { action, row } = expectedScale(width, mouse);
  await check(page, ['.search-band .lucide-search', '.search-band .lucide-x', '.picker-add svg', '.picker-model svg'],
    [row, action, row, row], [
      [':root { --icon-action: 17px; --icon-row: 19px; }', [19, 17, 19, 19]],
      ['.search-band { --icon-action: 17px; --icon-row: 18px; }', [18, 17, row, row]],
      ['.picker-body { --icon-row: 19px; }', [row, action, 19, 19]],
    ]);
}
