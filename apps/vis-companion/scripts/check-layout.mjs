// Check real controls, including portalled menus, at both density breakpoints.
import assert from 'node:assert/strict';
import { resolve } from 'node:path';
import { chromium, webkit } from 'playwright';
import { createServer } from 'vite';

const root = resolve(import.meta.dirname, '..');
const server = await createServer({ root, logLevel: 'error', server: { host: '127.0.0.1', port: 0, hmr: false } });
await server.listen();

async function override(page, declarations, check) {
  const style = await page.addStyleTag({ content: ':root {' + declarations + '}' });
  try {
    await check();
  } finally {
    await style.evaluate((node) => node.remove());
  }
}

async function checkControls(page, width, touch, modern) {
  const mouse = width >= 640 && !touch;
  const theme = modern ? 'modern-dark' : 'blockether-light';
  await page.goto(server.resolvedUrls.local[0] + 'look.html?scene=Typography&state=embedded&theme=' + theme);
  await page.waitForSelector('body[data-look-ready=embedded]');
  await page.evaluate(() => document.fonts.ready);
  const read = () => page.evaluate(() => {
    const box = (selector) => {
      const node = document.querySelector(selector);
      if (!node) throw new Error('Missing ' + selector);
      const style = getComputedStyle(node);
      return [node.offsetHeight, parseFloat(style.paddingLeft), parseFloat(style.borderTopLeftRadius)];
    };
    return {
      search: box('[data-slot=search-input]'),
      trigger: box('button.search-band'),
      theme: box('[aria-label=Theme][role=combobox]'),
      mode: box('[data-slot=toggle-group]'),
      select: box('[aria-label=Column]'),
      field: box('[aria-label=Address]'),
      button: box('button[data-shaped]'),
      track: box('[data-slot=switch]'),
      thumb: box('[data-slot=switch-thumb]'),
      icon: box('[data-slot=search-input] button'),
    };
  });
  const control = mouse ? 28 : 32;
  const compact = mouse ? 24 : 44;
  const radius = modern ? 8 : 0;
  const initial = await read();
  const inset = width < 640 ? 10 : 12;
  assert.deepEqual(initial, {
    search: [compact, 12, radius], trigger: [compact, 12, radius],
    theme: [compact, 8, radius], mode: [compact, 0, radius],
    select: [control, 8, radius], field: [32, 12, radius], button: [control, inset, radius],
    track: [20, 2, radius], thumb: [16, 0, radius], icon: [mouse ? 12 : 14, 0, 0],
  });
  const inline = page.getByRole('button', { name: 'Edit', exact: true });
  assert.equal(await inline.evaluate((el) => el.offsetHeight), mouse ? 20 : 24);
  await override(page, '--vis-space-sm: 10px; --vis-control-height: 38px; --vis-inline-button-height: 30px;', async () => {
    const shared = await read();
    assert.deepEqual(shared.theme, [compact, 10, radius]);
    assert.deepEqual(shared.select, [38, 10, radius]);
    assert.deepEqual(shared.button, [38, inset, radius]);
    assert.deepEqual(shared.field, initial.field);
    assert.equal(await inline.evaluate((el) => el.offsetHeight), 30);
    assert.equal(await page.locator('button.search-band').evaluate((el) => el.parentElement.clientWidth - el.offsetWidth), 20);
  });
  await override(page, '--vis-window-radius: 9px;', async () => {
    assert.deepEqual(await page.evaluate(() => {
      const frame = document.createElement('div');
      frame.dataset.slot = 'floating-window';
      frame.dataset.mode = 'float';
      document.body.append(frame);
      const css = getComputedStyle(frame);
      const box = [css.borderRadius, css.overflow];
      frame.remove();
      return box;
    }), ['9px', 'clip']);
  });
  if (!mouse) {
    await override(page, '--vis-control-height: 18px; --vis-field-height: 16px; --vis-compact-height: 20px;', async () => {
      assert.deepEqual(await read(), initial);
    });
  }
  const preview = page.locator('[data-transcript-preview]');
  const corner = (node) => node.evaluate((el) => getComputedStyle(el).borderTopLeftRadius);
  assert.equal(await corner(preview), modern ? '12px' : '0px');
  await override(page, '--vis-control-radius: 6px; --vis-surface-radius: 15px; --vis-compact-height: 48px; --vis-edge: 16px;', async () => {
    const edited = await read();
    assert.deepEqual(edited.search, [48, 16, 6]);
    assert.deepEqual(edited.mode, [48, 0, 6]);
    assert.deepEqual(edited.field, [32, 16, 6]);
    assert.deepEqual(edited.icon, initial.icon);
    assert.equal(await corner(preview), '15px');
    await override(page, '--vis-search-margin: 11px; --vis-search-height: 50px; --vis-search-inset: 17px; --vis-search-radius: 3px;', async () => {
      const search = [50, 17, 3];
      assert.deepEqual(await read(), { ...edited, search, trigger: search });
      const trigger = page.locator('button.search-band');
      assert.equal(await trigger.evaluate((el) => el.parentElement.clientWidth - el.offsetWidth), 22);
      assert.equal(await trigger.evaluate((el) => getComputedStyle(el).margin), '11px');
    });
    assert.deepEqual(await read(), edited);
  });
  await override(page, `
    --vis-picker-height: 46px; --vis-picker-inset: 13px; --vis-picker-radius: 5px;
    --vis-menu-row-height: 38px; --vis-menu-inset: 17px; --vis-menu-radius: 7px;
  `, async () => {
    assert.deepEqual(await read(), { ...initial, theme: [46, 13, 5], mode: [46, 0, 5], select: [46, 13, 5] });
    const options = page.locator('button.type-picker-value');
    assert.deepEqual(await options.evaluateAll((items) => items.map((item) => {
      const style = getComputedStyle(item);
      return [style.borderTopLeftRadius, style.borderTopRightRadius];
    })), [['5px', '0px'], ['0px', '0px'], ['0px', '5px']]);
    await page.getByRole('combobox', { name: 'Theme' }).click();
    assert.equal(await corner(page.getByRole('listbox')), '7px');
    assert.deepEqual(await page.getByRole('option').first().evaluate((el) =>
      [el.offsetHeight, getComputedStyle(el).paddingLeft]), [38, '17px']);
    await page.keyboard.press('Escape');
  });
  await override(page, `
    --vis-field-height: 40px; --vis-field-inset: 19px; --vis-field-radius: 4px;
    --vis-button-height: 36px; --vis-button-inset: 14px; --vis-button-radius: 2px;
    --vis-switch-height: 24px; --vis-switch-radius: 9px;
  `, async () => {
    assert.deepEqual(await read(), { ...initial, field: [40, 19, 4], button: [36, 14, 2],
      track: [24, 2, 9], thumb: [20, 0, 9] });
  });
  assert.deepEqual(await read(), initial);
}

async function checkSession(page, width, touch) {
  await page.goto(server.resolvedUrls.local[0] + 'look.html?scene=SessionFooter&state=queued&theme=blockether-dark');
  await page.waitForSelector('body[data-look-ready=queued]');
  const session = () => page.evaluate(() => {
    const css = (selector) => getComputedStyle(document.querySelector(selector));
    const draft = css('[data-composer-card] .type-composer');
    const card = css('[data-composer-card] .edge-inner');
    if (card.paddingLeft !== css('[data-live-phase]').paddingLeft) throw new Error('Footer insets differ');
    return [css('.transcript-column').paddingLeft, card.paddingLeft, card.paddingTop, card.gap,
      css('[data-composer-card]').borderTopLeftRadius, draft.minHeight, draft.maxHeight];
  });
  const initial = await session();
  const border = width < 640 ? 0 : 1;
  assert.deepEqual(initial, ['12px', border ? '11px' : '12px', '8px', border ? '8px' : '6px', '0px', '28px', '84px']);
  await override(page, `
    --vis-transcript-inset: 17px; --vis-composer-gap: 11px; --vis-composer-padding: 7px;
    --vis-composer-inset: 20px; --vis-composer-radius: 6px;
    --vis-composer-min-height: 34px; --vis-composer-line-padding: 9px;
  `, async () => {
    assert.deepEqual(await session(), ['17px', (20 - border) + 'px', '7px', '11px', '6px', '34px', '90px']);
  });
  assert.deepEqual(await session(), initial);

  // Row heights follow the pointer alone. The narrow desktop case must stay compact.
  const rows = () => page.evaluate(() => {
    const stack = document.createElement('div');
    stack.style.rowGap = 'var(--layout-section)';
    document.body.append(stack);
    const measure = (classes, parent = stack, slot) => {
      const row = document.createElement('div');
      row.className = classes;
      if (slot) row.dataset.slot = slot;
      parent.append(row);
      return row.offsetHeight;
    };
    const settings = document.createElement('div');
    settings.className = 'settings-view';
    stack.append(settings);
    const heights = {
      session: measure('session-row-height'),
      project: measure('project-row-height'),
      settings: measure('project-row-height', settings),
      header: measure('pane-header-height', settings, 'dialog-header') + 1,
      section: parseFloat(getComputedStyle(stack).rowGap),
      choice: measure('min-h-(--layout-choice-height)'),
    };
    stack.remove();
    return heights;
  });
  const mouse = width >= 640 && !touch;
  const defaults = {
    session: touch ? 44 : 26, project: touch ? 44 : 28, settings: touch ? 44 : 32,
    header: mouse ? 40 : 44, section: width < 640 ? 12 : 16, choice: mouse ? 28 : 44,
  };
  assert.deepEqual(await rows(), defaults);
  await override(page, `
    --vis-session-row-height: 50px; --vis-project-row-height: 48px; --vis-section-gap: 14px;
    --vis-settings-row-height: 46px; --vis-settings-header-height: 56px; --vis-choice-height: 52px;
  `, async () => {
    assert.deepEqual(await rows(), { session: 50, project: 48, settings: 46, header: 56, section: 14, choice: 52 });
  });
  assert.deepEqual(await rows(), defaults);
}

async function checkModels(page, mouse) {
  await page.goto(server.resolvedUrls.local[0] + 'look.html?scene=ModelPicker&state=balanced');
  await page.waitForSelector('body[data-look-ready=balanced]');
  const read = () => page.evaluate(() => {
    const model = getComputedStyle(document.querySelector('.picker-model'));
    return [model.minHeight, model.gap, model.paddingLeft,
      ...['.picker-provider', '.picker-add', '.level-slider'].map((selector) => document.querySelector(selector).offsetHeight)];
  });
  const initial = await read();
  assert.deepEqual(initial, [mouse ? '36px' : '40px', '12px', '12px', 48, mouse ? 33 : 37, mouse ? 32 : 36]);
  await override(page, `
    --vis-model-picker-row-height: 45px; --vis-model-picker-inset: 8px; --vis-model-picker-gap: 9px;
    --vis-provider-row-height: 51px; --vis-slider-height: 40px;
  `, async () => {
    assert.deepEqual(await read(), ['45px', '9px', '8px', 51, 41, 40]);
  });
  assert.deepEqual(await read(), initial);
}

try {
  for (const engine of [chromium, webkit]) {
    const browser = await engine.launch();
    try {
      for (const [width, touch] of [[390, true], [768, true], [520, false], [1280, false]]) {
        const page = await browser.newPage({ viewport: { width, height: 1250 }, hasTouch: touch, isMobile: touch, reducedMotion: 'reduce' });
        const errors = [];
        page.on('pageerror', (error) => errors.push(error.message));
        for (const modern of [false, true]) await checkControls(page, width, touch, modern);
        await checkSession(page, width, touch);
        await checkModels(page, width >= 640 && !touch);
        assert.deepEqual(errors, []);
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
