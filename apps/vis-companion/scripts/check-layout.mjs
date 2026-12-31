// Check real controls, including portalled menus, at both density breakpoints.
import { checkSessionSizes } from './check-session-sizes.mjs';
import { checkMachineFields } from './check-machine-fields.mjs';
import { checkSidebars } from './check-sidebars.mjs';
import assert from 'node:assert/strict';
import { checkPhones } from './check-phones.mjs';
import { checkOverlays } from './check-overlays.mjs';
import { resolve } from 'node:path';
import { chromium, webkit } from 'playwright';
import { createServer } from 'vite';
import { checkControlIcons, checkModelIcons, checkSessionIcons, expectedScale } from './check-icons.mjs';

const root = resolve(import.meta.dirname, '..');
const server = await createServer({ root, logLevel: 'error', server: { host: '127.0.0.1', port: 0, hmr: false } });
await server.listen();

async function override(page, declarations, check) {
  return scoped(page, ':root {' + declarations + '}', check);
}

async function scoped(page, content, check) {
  const style = await page.addStyleTag({ content });
  try {
    await check();
  } finally {
    await style.evaluate((node) => node.remove());
  }
}

async function checkColors(page) {
  const read = () => page.evaluate(() => {
    const paint = (selector) => {
      const css = getComputedStyle(document.querySelector(selector));
      return [css.color, css.backgroundColor, parseFloat(css.borderTopWidth) ? css.borderTopColor : null];
    };
    return {
      search: paint('[data-slot=search-input]'),
      trigger: paint('button.search-band'),
      field: paint('[aria-label=Address]'),
      button: paint('button[data-shaped]'),
      active: paint('[aria-checked=true].type-picker-value'),
      inactive: paint('[aria-checked=false].type-picker-value'),
      thumb: paint('[data-slot=switch-thumb]'),
    };
  });
  const initial = await read();
  await scoped(page, `
    .search-band { background-color: rgb(8 15 38); }
    :root [data-slot=input] { color: rgb(188 230 245); }
    :root button[data-shaped] { border-color: rgb(60 127 200); }
    .type-picker-value[aria-checked=true] { background-color: rgb(18 38 66); }
    :root [data-slot=switch-thumb] { background-color: rgb(229 239 200); }
  `, async () => {
    const expected = structuredClone(initial);
    expected.search[1] = 'rgb(8, 15, 38)';
    expected.trigger[1] = expected.search[1];
    expected.field[0] = 'rgb(188, 230, 245)';
    expected.button[2] = 'rgb(60, 127, 200)';
    expected.active[1] = 'rgb(18, 38, 66)';
    expected.thumb[1] = 'rgb(229, 239, 200)';
    assert.deepEqual(await read(), expected);
  });
  assert.deepEqual(await read(), initial);
}

// Measure the glyph and shortcut themselves. Equal container padding can hide an extra icon inset.
async function checkSearchInsets(page, mouse) {
  const edges = () => page.locator('.search-band').evaluateAll((bars) => bars.map((bar) => {
    const rect = bar.getBoundingClientRect();
    const glass = bar.querySelector('.lucide-search').getBoundingClientRect();
    const last = bar.querySelector('kbd') ?? [...bar.querySelectorAll('.search-actions svg')].at(-1);
    const right = last?.getBoundingClientRect();
    const css = getComputedStyle(bar);
    const inset = parseFloat(css.paddingLeft) + parseFloat(css.borderLeftWidth);
    return [glass.left - rect.left - inset, right?.width ? rect.right - right.right - inset : 0];
  }));
  const aligned = async () => {
    for (const [left, right] of await edges()) {
      assert.ok(Math.abs(left) < 0.1 && Math.abs(right) < 0.1, 'Search inset error in px ' + JSON.stringify({ left, right }));
    }
  };
  await aligned();
  await page.getByRole('button', { name: 'Clear settings search' }).click();
  assert.equal(await page.locator('.settings-view kbd').isVisible(), mouse);
  await aligned();
  await scoped(page, '.search-band { padding-inline: 9px; --icon-row: 13px; }', aligned);
}

async function checkEffects(page) {
  const control = page.locator('[data-slot=switch]').first();
  const read = () => control.evaluate((node) => {
    const css = getComputedStyle(node);
    return [css.outlineWidth, css.outlineOffset, css.transitionDuration];
  });
  await page.keyboard.press('Tab');
  const button = page.locator('button[data-shaped]').first();
  await button.focus();
  const ring = () => button.evaluate((node) => getComputedStyle(node).boxShadow);
  assert.match(await ring(), /0px 0px 0px 2px/);
  await override(page, '--focus-width: 5px;', async () => assert.match(await ring(), /0px 0px 0px 5px/));
  assert.match(await ring(), /0px 0px 0px 2px/);
  await page.emulateMedia({ reducedMotion: 'no-preference' });
  try {
    await control.focus();
    const initial = await read();
    assert.deepEqual(initial, ['2px', '2px', '0.15s']);
    await override(page, '--focus-width: 3px; --control-duration: 0ms;', async () => {
      assert.deepEqual(await read(), ['3px', '3px', '0s']);
    });
    assert.deepEqual(await read(), initial);
  } finally {
    await page.emulateMedia({ reducedMotion: 'reduce' });
  }
  assert.equal(await control.evaluate((node) => getComputedStyle(node).transitionProperty), 'none');
  const opacity = () => control.evaluate((node) => getComputedStyle(node).opacity);
  await control.evaluate((node) => { node.disabled = true; });
  try {
    assert.equal(await opacity(), '0.45');
    await override(page, '--disabled-opacity: 0.7;', async () => {
      assert.equal(await opacity(), '0.7');
      await override(page, '--disabled-choice-opacity: 0.8;', async () => {
        assert.equal(await opacity(), '0.8');
      });
    });
    assert.equal(await opacity(), '0.45');
  } finally {
    await control.evaluate((node) => { node.disabled = false; });
  }
}

async function checkControls(page, width, touch, modern) {
  const mouse = width >= 640 && !touch;
  const theme = modern ? 'modern-dark' : 'blockether-light';
  await page.goto(server.resolvedUrls.local[0] + 'tests/pages/index.html?page=Typography&state=embedded&theme=' + theme);
  await page.waitForSelector('body[data-page-ready=embedded]');
  await page.evaluate(() => document.fonts.ready);
  await checkControlIcons(page, width, mouse);
  await checkColors(page);
  await checkEffects(page);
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
  const control = touch ? 32 : 28;
  const { compact, mark } = expectedScale(width, mouse, touch);
  const radius = modern ? 8 : 0;
  const initial = await read();
  const inset = width < 640 ? 10 : 12;
  assert.deepEqual(initial, {
    search: [compact, 12, radius], trigger: [compact, 12, radius],
    theme: [compact, 8, radius], mode: [compact, 0, radius],
    select: [compact, 8, radius], field: [compact, 12, radius], button: [control, inset, radius],
    track: [20, 2, radius], thumb: [16, 0, radius], icon: [mark, 0, 0],
  });
  const inline = page.getByRole('button', { name: 'Edit', exact: true });
  assert.equal(await inline.evaluate((el) => el.offsetHeight), touch ? 32 : 24);
  await override(page, '--space-sm: 10px; --height-md: 38px; --height-sm: 30px;', async () => {
    const shared = await read();
    assert.deepEqual(shared.theme, [38, 10, radius]);
    assert.deepEqual(shared.select, [38, 10, radius]);
    // Narrow buttons use the midpoint of SM (10px) and MD (12px).
    assert.deepEqual(shared.button, [38, width < 640 ? 11 : 12, radius]);
    assert.deepEqual(shared.field, [38, 12, radius]);
    assert.equal(await inline.evaluate((el) => el.offsetHeight), 30);
    assert.equal(await page.locator('button.search-band').evaluate((el) => el.parentElement.clientWidth - el.offsetWidth), 20);
  });
  await override(page, '--surface-radius: 9px;', async () => {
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
  if (touch) {
    await override(page, '--height-md: 18px;', async () => {
      const adjusted = await read();
      const floor = 32;
      for (const name of ['search', 'trigger', 'field', 'select']) assert.equal(adjusted[name][0], floor);
      assert.equal(adjusted.theme[0], floor);
      assert.equal(adjusted.mode[0], floor);
      assert.equal(adjusted.button[0], floor);
    });
  }
  const preview = page.locator('[data-transcript-preview]');
  const corner = (node) => node.evaluate((el) => getComputedStyle(el).borderTopLeftRadius);
  assert.equal(await corner(preview), modern ? '12px' : '0px');
  await override(page, '--control-radius: 6px; --surface-radius: 15px; --height-md: 48px; --edge: 16px;', async () => {
    const edited = await read();
    assert.deepEqual(edited.search, [48, 16, 6]);
    assert.deepEqual(edited.mode, [48, 0, 6]);
    assert.deepEqual(edited.field, [48, 16, 6]);
    assert.deepEqual(edited.icon, initial.icon);
    assert.equal(await corner(preview), '15px');
    await scoped(page, ':root .search-band { --layout-search-margin: 11px; padding-inline: 17px; border-radius: 3px; }', async () => {
      const search = [48, 17, 3];
      assert.deepEqual(await read(), { ...edited, search, trigger: search });
      const trigger = page.locator('button.search-band');
      assert.equal(await trigger.evaluate((el) => el.parentElement.clientWidth - el.offsetWidth), 22);
      assert.equal(await trigger.evaluate((el) => getComputedStyle(el).margin), '11px');
    });
    assert.deepEqual(await read(), edited);
  });
  await scoped(page, `
    :root { --height-sm: 38px; }
    :root [data-slot=select-trigger] { padding-inline: 13px; border-radius: 5px; }
    :root [data-slot=toggle-group] { --control-radius: 5px; border-radius: 5px; }
    :root [role=listbox] { border-radius: 7px; }
    :root [role=option] { padding-inline: 17px; }
  `, async () => {
    assert.deepEqual(await read(), { ...initial, theme: [compact, 13, 5], mode: [compact, 0, 5], select: [compact, 13, 5] });
    const options = page.locator('button.type-picker-value');
    assert.deepEqual(await options.evaluateAll((items) => items.map((item) => {
      const style = getComputedStyle(item);
      return [style.borderTopLeftRadius, style.borderTopRightRadius];
    })), [['5px', '0px'], ['0px', '0px'], ['0px', '5px']]);
    await page.getByRole('combobox', { name: 'Theme' }).click();
    const menu = page.getByRole('listbox');
    assert.equal(await corner(menu), '7px');
    const shadow = () => menu.evaluate((el) => getComputedStyle(el).boxShadow);
    assert.equal(await shadow(), 'none');
    await override(page, '--float-shadow: 0 3px 8px currentColor;', async () => {
      assert.match(await shadow(), /3px 8px/);
      await scoped(page, '[role=listbox] { box-shadow: none; }', async () => assert.equal(await shadow(), 'none'));
      assert.match(await shadow(), /3px 8px/);
    });
    assert.equal(await shadow(), 'none');
    assert.deepEqual(await page.getByRole('option').first().evaluate((el) =>
      [el.offsetHeight, getComputedStyle(el).paddingLeft]), [38, '17px']);
    await page.keyboard.press('Escape');
  });
  await scoped(page, `
    :root [data-slot=input] { padding-inline: 19px; border-radius: 4px; }
    :root button[data-shaped] { padding-inline: 14px; border-radius: 2px; }
    :root [data-slot=switch], :root [data-slot=switch-thumb] { border-radius: 9px; }
  `, async () => {
    assert.deepEqual(await read(), { ...initial, field: [compact, 19, 4], button: [compact, 14, 2],
      track: [20, 2, 9], thumb: [16, 0, 9] });
  });
  assert.deepEqual(await read(), initial);
  await checkSearchInsets(page, mouse);
}

async function checkPalettes(page) {
  const picker = page.getByRole('combobox', { name: 'Theme' });
  const mode = (name) => page.getByRole('radio', { name }).click();
  const confirm = async (label, palette) => {
    assert.equal(await picker.textContent(), label);
    assert.equal(await page.locator('html').getAttribute('data-theme'), palette);
    assert.ok(await picker.locator(':scope > span').first().evaluate((el) => el.scrollWidth <= el.clientWidth + 1), label);
  };
  await mode('Dark');
  for (const [label, palette, light] of [
    ['Tokyo', 'tokyonight-moon', 'tokyonight-day'],
    ['Solarized', 'solarized-dark', 'solarized-light'],
    ['High Contrast', 'high-contrast-dark', 'high-contrast-light'],
    ['E-Ink', null, 'paper'],
  ]) {
    await picker.click();
    const option = page.getByRole('option', { name: label, exact: true });
    assert.ok(await option.locator('span').first().evaluate((el) => el.scrollWidth <= el.clientWidth + 1), label);
    await option.click();
    if (palette) {
      await confirm(label, palette);
      await mode('Light');
    } else {
      assert.equal(await page.getByRole('radiogroup', { name: 'Mode' }).count(), 0);
    }
    await confirm(label, light);
    if (label === 'Tokyo') {
      const shades = await page.evaluate(() => {
        const ctx = document.createElement('canvas').getContext('2d');
        return ['[data-transcript-preview]', '[data-search-side=request]', '.search-band'].map((selector) => {
          ctx.fillStyle = getComputedStyle(document.querySelector(selector)).backgroundColor;
          ctx.fillRect(0, 0, 1, 1);
          return Array.from(ctx.getImageData(0, 0, 1, 1).data).slice(0, 3);
        });
      });
      for (const rgb of shades) assert.ok(Math.max(...rgb) - Math.min(...rgb) <= 4 && rgb[0] >= rgb[2], 'Tokyo light ' + rgb);
    }
    if (label === 'E-Ink' || label === 'High Contrast') {
      const shade = await page.locator('[data-transcript-preview] [data-search-side=request]').first().evaluate((el) => {
        const ctx = document.createElement('canvas').getContext('2d');
        ctx.fillStyle = getComputedStyle(el).backgroundColor;
        ctx.fillRect(0, 0, 1, 1);
        return Array.from(ctx.getImageData(0, 0, 1, 1).data);
      });
      const [red, green, blue, alpha] = shade;
      assert.ok(red >= 200 && red <= 235 && red === green && red === blue && alpha === 255, label + ' request ' + shade);
    }
    if (!palette) continue;
    await mode('Dark');
    await confirm(label, palette);
    if (label === 'Tokyo') {
      assert.equal(await page.getByRole('radiogroup', { name: 'Dark variant' }).count(), 0);
    }
  }
}

async function checkStates(page) {
  const background = (selector) => page.locator(selector).first().evaluate((el) => getComputedStyle(el).backgroundColor);
  const open = async (name, state) => {
    await page.goto(server.resolvedUrls.local[0] + 'tests/pages/index.html?page=' + name + '&state=' + state);
    await page.waitForSelector('body[data-page-ready=' + state + ']');
  };
  await open('Sessions', 'list');
  assert.ok(await page.locator('[data-session-row]').count());
  await open('CouncilReply', 'completed');
  assert.ok(await page.locator('[data-council]').count());
  await open('RunCases', 'open');
  const current = '[role=tab][aria-selected=true]';
  const rest = '[role=tab][aria-selected=false]';
  const active = await background(current);
  await scoped(page, rest + ' { background-color: rgb(4 5 6); }', async () => {
    assert.equal(await background(rest), 'rgb(4, 5, 6)');
    assert.equal(await background(current), active);
    await scoped(page, current + ' { background-color: rgb(7 8 9); }', async () => {
      assert.equal(await background(current), 'rgb(7, 8, 9)');
    });
  });
  assert.equal(await background(current), active);
  await open('SessionStatus', 'rows');
  const row = '[data-session-row]';
  const base = await background(row);
  await scoped(page, row + ':not([data-session-state=current], [data-session-state=selected]) { background-color: rgb(11 22 33); }', async () => {
    assert.equal(await background(row), 'rgb(11, 22, 33)');
    for (const state of ['current', 'selected']) {
      await page.locator(row).first().evaluate((el, name) => { el.dataset.sessionState = name; }, state);
      assert.equal(await background(row), base);
      await scoped(page, row + '[data-session-state=' + state + '] { background-color: rgb(33 22 11); }', async () => {
        assert.equal(await background(row), 'rgb(33, 22, 11)');
      });
    }
  });
}

async function checkSession(page, width, touch) {
  await page.goto(server.resolvedUrls.local[0] + 'tests/pages/index.html?page=SessionFooter&state=queued&theme=blockether-dark');
  await page.waitForSelector('body[data-page-ready=queued]');
  await checkSessionIcons(page, width, touch);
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
  assert.deepEqual(initial, ['12px', border ? '11px' : '12px', '8px', border ? '8px' : '6px', '0px', touch ? '32px' : '28px', '84px']);
  await scoped(page, `
    :root { --height-md: 34px; --space-xs: 10px; }
    .transcript-column { --edge: 17px; }
    [data-composer-card] { border-radius: 6px; }
    [data-composer-card] .edge-inner, [data-live-phase] { padding-inline: ${20 - border}px; }
    [data-composer-card] .edge-inner { padding-block: 7px; gap: 11px; }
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
    session: touch ? 32 : 28, project: touch ? 32 : 28, settings: touch ? 32 : 28,
    header: expectedScale(width, mouse, touch).header, section: width < 640 ? 12 : 16, choice: touch ? 32 : 28,
  };
  assert.deepEqual(await rows(), defaults);
  await override(page, `
    --height-lg: 50px; --section-gap: 14px;
    --height-md: 52px;
  `, async () => {
    assert.deepEqual(await rows(), { session: 50, project: 50, settings: 50, header: 50, section: 14, choice: 52 });
  });
  assert.deepEqual(await rows(), defaults);
}

async function checkModels(page, width, touch) {
  const mouse = width >= 640 && !touch;
  await page.goto(server.resolvedUrls.local[0] + 'tests/pages/index.html?page=ModelPicker&state=balanced');
  await page.waitForSelector('body[data-page-ready=balanced]');
  await checkModelIcons(page, width, mouse);
  const read = () => page.evaluate(() => {
    const model = getComputedStyle(document.querySelector('.picker-model'));
    return [model.minHeight, model.gap, model.paddingLeft,
      ...['.picker-provider', '.picker-add', '.level-slider'].map((selector) => document.querySelector(selector).offsetHeight)];
  });
  const initial = await read();
  const row = touch ? 32 : 28;
  const slider = touch ? 32 : 28;
  if (width >= 640) {
    const insets = await page.locator('.picker-provider').evaluateAll(rows => rows.map(button => {
      const row = button.getBoundingClientRect();
      const name = button.querySelector('.emphasis-label').getBoundingClientRect();
      const count = button.querySelector('.type-caption').getBoundingClientRect();
      return [name.top - row.top, row.bottom - count.bottom];
    }));
    assert.ok(insets.length && insets.every(([top, bottom]) => top === 8 && bottom === 8),
      'Each two-line provider needs space above and below its text');
  }
  assert.deepEqual(initial, [row + 'px', '12px', '12px', width >= 640 ? row + 16 : row, slider + 1, slider]);
  await scoped(page, `
    :root { --height-md: 45px; --height-lg: 51px; }
    .picker-model { padding-inline: 8px; gap: 9px; }
  `, async () => {
    assert.deepEqual(await read(), ['51px', '9px', '8px', 51, 46, 45]);
  });
  assert.deepEqual(await read(), initial);
}

try {
  for (const engine of [chromium, webkit]) {
    const browser = await engine.launch();
    try {
      await checkOverlays(browser, server.resolvedUrls.local[0]);
      await checkMachineFields(browser, server.resolvedUrls.local[0]);
      await checkSidebars(browser, server.resolvedUrls.local[0]);
      await checkSessionSizes(browser, server.resolvedUrls.local[0]);
      await checkPhones(browser, server.resolvedUrls.local[0]);
      for (const [width, touch] of [[320, true], [390, true], [768, true], [520, false], [1280, false]]) {
        const page = await browser.newPage({ viewport: { width, height: 1250 }, hasTouch: touch, isMobile: touch, reducedMotion: 'reduce' });
        const errors = [];
        page.on('pageerror', (error) => errors.push(error.message));
        for (const modern of [false, true]) await checkControls(page, width, touch, modern);
        if (width === 320 || width === 390 || width === 1280) await checkPalettes(page);
        await checkSession(page, width, touch);
        await checkModels(page, width, touch);
        if (width === 1280) await checkStates(page);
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
