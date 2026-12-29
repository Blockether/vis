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
  for (const [declarations, expected] of changes) {
    const style = await page.addStyleTag({ content: ':root {' + declarations + '}' });
    try {
      assert.deepEqual(await sizes(page, selectors), expected, declarations);
    } finally {
      await style.evaluate((node) => node.remove());
    }
    assert.deepEqual(await sizes(page, selectors), initial);
  }
}

// Expected CSS pixels. Keep these independent of the stylesheet under test.
export function expectedScale(width, mouse) {
  if (mouse) return { action: 16, row: 14, mark: 12, compact: 28, header: 40 };
  if (width < 360) return { action: 16, row: 14, mark: 12, compact: 32, header: 36 };
  if (width < 640) return { action: 18, row: 15, mark: 13, compact: 36, header: 40 };
  return { action: 20, row: 16, mark: 14, compact: 44, header: 44 };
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
    ['--vis-icon-row: 19px; --vis-icon-mark: 15px;', [19, 19, 15, 19, 19, 15, 19, 15]],
    ['--vis-transcript-icon-row: 17px; --vis-transcript-icon-mark: 13px;', [row, row, mark, row, 17, 13, 17, 13]],
    ['--vis-search-icon-row: 21px; --vis-search-icon-mark: 11px;', [21, 21, 11, row, 21, 11, row, mark]],
    ['--vis-settings-search-icon-row: 20px; --vis-search-icon-row: 17px;', [20, 17, mark, row, 17, mark, row, mark]],
    ['--vis-copy-button-icon-mark: 15px;', [row, row, mark, row, row, mark, row, 15]],
    ['--vis-picker-icon-row: 15px;', [row, row, mark, 15, row, mark, 15, mark]],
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
    ['--vis-header-icon-action: 22px; --vis-header-icon-row: 18px;', [22, 18, action, action, row, row]],
    ['--vis-composer-icon-action: 24px;', [action, row, 24, 24, row, row]],
    ['--vis-transcript-icon-row: 18px;', [action, row, action, action, 18, 18]],
    ['--vis-transcript-icon-row: 18px; --vis-status-icon-row: 15px;', [action, row, action, action, 15, 15]],
  ]);
  for (const size of [12, 28]) {
    const style = await page.addStyleTag({ content: ':root { --vis-icon-action: ' + size + 'px; }' });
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
      ['--vis-search-icon-action: 17px; --vis-search-icon-row: 18px;', [18, 17, row, row]],
      ['--vis-model-picker-icon-row: 19px;', [row, action, 19, 19]],
    ]);
}
