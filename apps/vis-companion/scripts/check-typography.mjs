// Exercise the compiled cascade, including the menu mounted outside Settings.
import assert from 'node:assert/strict';
import { resolve } from 'node:path';
import { chromium, webkit } from 'playwright';
import { createServer } from 'vite';

const root = resolve(import.meta.dirname, '..');
const server = await createServer({ root, logLevel: 'error', server: { host: '127.0.0.1', port: 0, hmr: false } });
await server.listen();

async function check(page, width, modern) {
  const theme = modern ? 'modern-dark' : 'blockether-light';
  await page.goto(server.resolvedUrls.local[0] + 'tests/pages/index.html?page=Typography&state=embedded&theme=' + theme);
  await page.waitForSelector('body[data-page-ready=embedded]');
  await page.evaluate(() => document.fonts.ready);
  assert.equal(await page.evaluate(() => matchMedia('(pointer: coarse)').matches), width < 1280);
  const read = () => page.evaluate(() => {
    const type = (selector) => {
      const node = document.querySelector(selector);
      if (!node) throw new Error('Missing ' + selector);
      const style = getComputedStyle(node);
      return [style.fontSize, style.lineHeight, style.fontWeight, style.fontFamily.split(',')[0].replaceAll(/["']/g, '')];
    };
    const steps = ['text-chip', 'small-label-text', 'text-meta', 'text-ui'].map((name) => getComputedStyle(document.documentElement).getPropertyValue('--' + name).trim());
    return {
      steps,
      body: type('body'),
      answer: type('.transcript-column .type-answer'),
      meta: type('.transcript-column .type-turn-meta'),
      draft: type('.type-composer'),
      address: type('[aria-label="Address"]'),
      settings: type('[aria-label="Search settings"]'),
      search: type('[aria-label="Sessions"]'),
      trigger: type('button.search-band'),
      theme: type('[role=combobox] .type-picker-value'),
      mode: type('button.type-picker-value[aria-checked=false]'),
      active: type('button.type-picker-value[aria-checked=true]'),
    };
  });
  const initial = await read();
  // Equal font sizes still left the system face smaller than JetBrains Mono.
  const xHeight = await page.locator('.transcript-column .type-answer').first().evaluate((node) => {
    const probe = document.createElement('span');
    probe.style.cssText = 'position: absolute; height: 1ex;';
    node.append(probe);
    const height = probe.getBoundingClientRect().height;
    probe.remove();
    return height;
  });
  assert.ok(Math.abs(xHeight - 6.6) < 0.1, 'Transcript x-height ' + xHeight);
  const family = modern ? '-apple-system' : 'JetBrains Mono Variable';
  const base = ['12px', '18px'];
  const small = ['11px', '16px'];
  const title = ['13px', '20px'];
  const regular = [...base, '400', family];
  const strong = [...base, '700', family];
  assert.deepEqual(initial, {
    // User report: labels of 8 to 10 pixels were hard to read on a phone.
    steps: width < 640 ? ['10px', '10px', '11px', '11px'] : ['8px', '9px', '10px', '11px'],
    body: regular, answer: regular, draft: regular,
    address: [...(width < 1280 ? ['16px', '24px'] : small), '400', family],
    meta: [...(width < 640 ? small : base), '700', family],
    settings: [...title, '400', family],
    search: [...title, '400', family], trigger: [...title, '400', family],
    theme: strong, mode: regular, active: strong,
  });

  // Exercise intrinsic sizing independently of the Settings column width.
  const intrinsic = await page.addStyleTag({ content: '[data-slot="toggle-group"] { width: max-content !important; }' });
  const modes = page.getByRole('radiogroup', { name: 'Mode' }).getByRole('radio');
  const bounds = () => modes.evaluateAll((buttons) => buttons.map((button) => {
    const { x, width } = button.getBoundingClientRect();
    return [x, width];
  }));
  const original = await bounds();
  for (const name of modern ? ['Auto', 'Light', 'Dark'] : ['Auto', 'Dark', 'Light']) {
    await page.getByRole('radio', { name, exact: true }).click();
    assert.deepEqual(await bounds(), original, name + ' moved the mode buttons');
  }

  await intrinsic.evaluate((node) => node.remove());

  const embedded = () => page.evaluate(() => ['Table', 'Column'].map((name) => {
    const style = getComputedStyle(document.querySelector(`[aria-label="${name}"]`));
    return [style.fontSize, style.lineHeight];
  }));
  const detail = width < 640 ? small : base;
  assert.deepEqual(await embedded(), [title, detail]);

  const baseEdit = await page.addStyleTag({ content: `
    :root { --text-body: 15px; --leading-body: 23px; --font-app: serif;
            --weight-regular: 450; --weight-strong: 750; --font-code: monospace; }
  ` });
  const edited = await read();
  assert.deepEqual(edited.body, ['15px', '23px', '450', 'serif']);
  assert.deepEqual(edited.answer, edited.body);
  assert.deepEqual(edited.draft, edited.body);
  assert.deepEqual(edited.active, ['15px', '23px', '750', 'serif']);
  assert.equal(await page.locator('pre').first().evaluate((node) => getComputedStyle(node).fontFamily), 'monospace');

  // Change each surface in isolation, then remove the override.
  for (const [component, targets] of Object.entries({
    composer: ['draft'], transcript: ['answer', 'meta'], search: ['settings', 'search', 'trigger'],
    picker: ['theme', 'mode', 'active'],
  })) {
    const selectors = {
      composer: '.type-composer',
      transcript: '.transcript-column .type-answer, .transcript-column .type-turn-meta',
      search: '.search-band, .search-band input, [aria-label="Table"]',
      picker: '[role=combobox] .type-picker-value, button.type-picker-value, [aria-label="Column"], [role=option] .type-appearance',
    };
    const css = await page.addStyleTag({ content: `
      :root :is(${selectors[component]}) { font: 500 14px/19px sans-serif; }
      :root :is(${selectors[component]}):is(.type-turn-meta, [aria-checked=true], [role=combobox] *) { font-weight: var(--weight-strong); }
    ` });
    const result = await read();
    for (const [key, before] of Object.entries(edited)) {
      if (!targets.includes(key)) assert.deepEqual(result[key], before, component + ' changed ' + key);
      else {
        const pair = ['14px', '19px'];
        const weight = before[2] === '750' ? '750' : '500';
        assert.deepEqual(result[key], [...pair, weight, 'sans-serif'], component + ' missed ' + key);
      }
    }
    if (component === 'search') assert.deepEqual((await embedded())[0], ['14px', '19px']);
    if (component === 'picker') {
      assert.deepEqual((await embedded())[1], ['14px', '19px']);
      const selected = await page.addStyleTag({ content: ':root :is([role=combobox] .type-picker-value, button.type-picker-value[aria-checked=true]) { font-weight: 850 !important; }' });
      const heavier = await read();
      assert.equal(heavier.theme[2], '850');
      assert.equal(heavier.active[2], '850');
      assert.equal(heavier.mode[2], '500');
      await selected.evaluate((node) => node.remove());
      await page.getByRole('combobox', { name: 'Theme' }).click();
      const item = page.locator('[role=option] .type-appearance').first();
      assert.deepEqual(await item.evaluate((node) => {
        const style = getComputedStyle(node);
        return [style.fontFamily, style.fontSize, style.lineHeight, style.fontWeight];
      }), ['sans-serif', '14px', '19px', '500']);
      await page.keyboard.press('Escape');
    }
    await css.evaluate((node) => node.remove());
    assert.deepEqual(await read(), edited);
  }
  await baseEdit.evaluate((node) => node.remove());
  assert.deepEqual(await read(), initial);

  const renderer = await page.addStyleTag({ content: `
    :root { --text-message: 20px; --weight-heading: 550; --font-mono: serif; }
  ` });
  assert.deepEqual(await page.evaluate(() => {
    const css = getComputedStyle(document.documentElement);
    return ['--diagram-size', '--diagram-face', '--weight-heading', '--visualization-frame-font']
      .map((name) => css.getPropertyValue(name).trim());
  }), ['20px', 'serif', '550', '20px/1.5 ui-monospace, monospace']);
  await renderer.evaluate((node) => node.remove());
}

async function checkModels(page) {
  await page.goto(server.resolvedUrls.local[0] + 'tests/pages/index.html?page=ModelPicker&state=balanced');
  const model = page.locator('.picker-model').first();
  const search = page.getByRole('searchbox');
  await page.locator('.level-slider').first().waitFor();
  // Reported: the words in the foot had three sizes and weights.
  const foot = await page.locator('.picker-add > span, .level-slider-word, .level-slider-hint').evaluateAll((nodes) => nodes.map((node) => {
    const style = getComputedStyle(node);
    return [style.fontSize, style.lineHeight, style.fontWeight].join(' ');
  }));
  assert.ok(foot.length >= 5, 'The foot shows the action, the level and its hint');
  assert.deepEqual([...new Set(foot)], ['12px 18px 700']);
  // User request: the model names are bold at every width.
  assert.equal(await model.locator('.picker-name > span').first().evaluate((node) => getComputedStyle(node).fontWeight), '700');
  // Reported: focus drew a thick second border inside the search, outside Modern only.
  for (const theme of ['blockether-light', 'modern-dark']) {
    await page.goto(server.resolvedUrls.local[0] + 'tests/pages/index.html?page=ModelPicker&state=balanced&theme=' + theme);
    const line = () => page.locator('[data-slot="search-input"]').evaluate((node) => {
      const style = getComputedStyle(node);
      const ring = (style.boxShadow.match(/(?:-?[\d.]+px ){3}[1-9][\d.]*px/g) ?? []).length;
      return { width: style.borderBottomWidth, ring, color: style.borderBottomColor };
    });
    await search.focus();
    const focused = await line();
    await search.blur();
    const rest = await line();
    assert.deepEqual([focused.width, focused.ring, rest.width, rest.ring], ['1px', 0, '1px', 0]);
    assert.notEqual(focused.color, rest.color, 'Focus stays visible in ' + theme);
  }
  await page.goto(server.resolvedUrls.local[0] + 'tests/pages/index.html?page=ModelPicker&state=balanced');
  const before = await search.evaluate((node) => getComputedStyle(node).font);
  await page.addStyleTag({ content: `
    .picker-model { font: 500 15px/21px serif; }
  ` });
  assert.deepEqual(await model.evaluate((node) => {
    const style = getComputedStyle(node);
    return [style.fontFamily, style.fontSize, style.lineHeight, style.fontWeight];
  }), ['serif', '15px', '21px', '500']);
  assert.equal(await search.evaluate((node) => getComputedStyle(node).font), before);
}

// User report: on a phone the queue cut a chip in half before Steer.
async function checkQueue(page) {
  for (const width of [320, 360, 390, 430]) {
    await page.setViewportSize({ width, height: 780 });
    await page.goto(server.resolvedUrls.local[0] + 'tests/pages/index.html?page=QueueEdit&state=message');
    await page.waitForSelector('body[data-page-ready=message]');
    await page.evaluate(() => document.fonts.ready);
    const chips = await page.locator('[data-chip-frame] li label').first().evaluate((label) => {
      const line = label.getBoundingClientRect();
      const row = label.closest('li').getBoundingClientRect();
      return Array.from(label.querySelectorAll('[class*=type-inline-chip]'), (chip) => {
        const box = chip.getBoundingClientRect();
        const middle = Math.abs((box.top + box.bottom - row.top - row.bottom) / 2);
        return box.right <= line.right + 1 && middle < 3 ? 'whole' : box.top >= label.firstElementChild.getBoundingClientRect().bottom - 1 ? 'hidden' : 'cut';
      });
    });
    // User report: Steer was much taller than its word and the chips beside it.
    const steer = await page.locator('[data-chip-frame] li [aria-pressed]').first().evaluate((node) => {
      const chip = node.closest('li').querySelector('[class*=type-inline-chip]');
      const reach = parseFloat(getComputedStyle(node, '::after').height);
      return { height: node.offsetHeight, chip: chip.offsetHeight, reach };
    });
    assert.equal(steer.height, steer.chip, 'Steer is as tall as a chip');
    assert.ok(steer.reach >= 42, `Steer keeps its touch reach: ${steer.reach}`);
    assert.ok(chips.length > 1 && chips[0] === 'whole' && !chips.includes('cut'), `Queue chips at ${width}: ${chips}`);
  }
}

try {
  for (const engine of [chromium, webkit]) {
    const browser = await engine.launch();
    try {
      for (const width of [390, 768, 1280]) {
        const touch = width < 1280;
        const page = await browser.newPage({ viewport: { width, height: 1000 }, hasTouch: touch, isMobile: touch, reducedMotion: 'reduce' });
        for (const modern of [false, true]) await check(page, width, modern);
        await checkModels(page);
        if (width < 640) await checkQueue(page);
        await page.close();
        console.log(engine.name(), width, 'classic and Modern passed');
      }
    } finally {
      await browser.close();
    }
  }
} finally {
  await server.close();
}
