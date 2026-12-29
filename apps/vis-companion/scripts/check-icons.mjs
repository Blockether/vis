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

export async function checkControlIcons(page, width, mouse) {
  const row = mouse ? 14 : 16;
  const mark = mouse ? 12 : 14;
  const small = width < 640;
  const localRow = small ? 14 : row;
  const localMark = small ? 12 : mark;
  await check(page, [
    '.settings-view .lucide-search',
    'button.search-band .lucide-search',
    '.search-band .lucide-eraser',
    '[aria-label=Theme] svg',
    '.transcript-column .lucide-search',
    '.transcript-column .lucide-eraser',
    '[aria-label=Column] svg',
    '.transcript-column .lucide-copy',
  ], [row, row, mark, row, localRow, localMark, localRow, localMark], [
    ['--vis-icon-row: 19px; --vis-icon-mark: 15px;', [19, 19, 15, 19, small ? 17 : 19, small ? 13 : 15, small ? 17 : 19, small ? 13 : 15]],
    ['--vis-transcript-icon-row: 17px; --vis-transcript-icon-mark: 13px;', [row, row, mark, row, 17, 13, 17, 13]],
    ['--vis-search-icon-row: 21px; --vis-search-icon-mark: 11px;', [21, 21, 11, row, 21, 11, localRow, localMark]],
    ['--vis-settings-search-icon-row: 20px; --vis-search-icon-row: 17px;', [20, 17, mark, row, 17, localMark, localRow, localMark]],
    ['--vis-copy-button-icon-mark: 15px;', [row, row, mark, row, localRow, localMark, localRow, 15]],
    ['--vis-picker-icon-row: 15px;', [row, row, mark, 15, localRow, localMark, 15, localMark]],
  ]);
}

export async function checkSessionIcons(page, width, touch) {
  const mouse = width >= 640 && !touch;
  const action = mouse ? 16 : 20;
  const row = mouse ? 14 : 16;
  const phase = width < 640 ? 14 : row;
  const header = '[data-session-header] .lucide-panel-right';
  const send = '[data-composer-card] .lucide-arrow-up';
  await check(page, [
    header, '[data-session-header] .lucide-chevron-down', send, '[data-composer-card] .lucide-square',
    '[data-live-phase] .lucide-clock', '[data-live-phase] .lucide-list-plus',
  ], [action, row, action, action, phase, phase], [
    ['--vis-header-icon-action: 22px; --vis-header-icon-row: 18px;', [22, 18, action, action, phase, phase]],
    ['--vis-composer-icon-action: 24px;', [action, row, 24, 24, phase, phase]],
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

export async function checkModelIcons(page, mouse) {
  const action = mouse ? 16 : 20;
  const row = mouse ? 14 : 16;
  await check(page, ['.search-band .lucide-search', '.search-band .lucide-x', '.picker-add svg', '.picker-model svg'],
    [row, action, row, row], [
      ['--vis-search-icon-action: 17px; --vis-search-icon-row: 18px;', [18, 17, row, row]],
      ['--vis-model-picker-icon-row: 19px;', [row, action, 19, 19]],
    ]);
}
