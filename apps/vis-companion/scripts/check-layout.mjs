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
const server = await createServer({ root, mode: 'layout', logLevel: 'error', server: { host: '127.0.0.1', port: 0, hmr: false } });
await server.listen();

async function override(page, declarations, check) {
  const style = await page.addStyleTag({ content: ':root {' + declarations + '}' });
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
  await override(page, `
    --vis-search-background: rgb(8 15 38);
    --vis-input-foreground: rgb(188 230 245);
    --vis-button-border: rgb(60 127 200);
    --vis-toggle-group-item-selected-background: rgb(18 38 66);
    --vis-switch-thumb-background: rgb(229 239 200);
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
  await override(page, '--vis-search-inset: 9px; --vis-search-icon-row: 13px;', aligned);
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
  await override(page, '--vis-focus-width: 5px;', async () => assert.match(await ring(), /0px 0px 0px 5px/));
  assert.match(await ring(), /0px 0px 0px 2px/);
  await page.emulateMedia({ reducedMotion: 'no-preference' });
  try {
    await control.focus();
    const initial = await read();
    assert.deepEqual(initial, ['2px', '2px', '0.15s']);
    await override(page, '--vis-focus-width: 3px; --vis-control-duration: 0ms;', async () => {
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
    await override(page, '--vis-disabled-opacity: 0.7;', async () => {
      assert.equal(await opacity(), '0.7');
      await override(page, '--vis-disabled-choice-opacity: 0.8;', async () => {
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
  await page.goto(server.resolvedUrls.local[0] + 'design.html?scene=Typography&state=embedded&theme=' + theme);
  await page.waitForSelector('body[data-scene-ready=embedded]');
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
  const control = mouse ? 28 : 32;
  const { compact, mark } = expectedScale(width, mouse);
  const radius = modern ? 8 : 0;
  const initial = await read();
  const inset = width < 640 ? 10 : 12;
  assert.deepEqual(initial, {
    search: [compact, 12, radius], trigger: [compact, 12, radius],
    theme: [28, 8, radius], mode: [28, 0, radius],
    select: [compact, 8, radius], field: [compact, 12, radius], button: [control, inset, radius],
    track: [20, 2, radius], thumb: [16, 0, radius], icon: [mark, 0, 0],
  });
  const inline = page.getByRole('button', { name: 'Edit', exact: true });
  assert.equal(await inline.evaluate((el) => el.offsetHeight), mouse ? 20 : 24);
  await override(page, '--vis-space-sm: 10px; --vis-control-height: 38px; --vis-inline-button-height: 30px;', async () => {
    const shared = await read();
    assert.deepEqual(shared.theme, [28, 10, radius]);
    assert.deepEqual(shared.select, [compact, 10, radius]);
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
      const adjusted = await read();
      const floor = width < 640 ? 32 : 44;
      for (const name of ['search', 'trigger', 'field', 'select']) assert.equal(adjusted[name][0], floor);
      assert.deepEqual(adjusted.theme, initial.theme);
      assert.deepEqual(adjusted.mode, initial.mode);
      assert.deepEqual(adjusted.button, initial.button);
    });
  }
  const preview = page.locator('[data-transcript-preview]');
  const corner = (node) => node.evaluate((el) => getComputedStyle(el).borderTopLeftRadius);
  assert.equal(await corner(preview), modern ? '12px' : '0px');
  await override(page, '--vis-control-radius: 6px; --vis-surface-radius: 15px; --vis-compact-height: 48px; --vis-edge: 16px;', async () => {
    const edited = await read();
    assert.deepEqual(edited.search, [48, 16, 6]);
    assert.deepEqual(edited.mode, [28, 0, 6]);
    assert.deepEqual(edited.field, [48, 16, 6]);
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
    const menu = page.getByRole('listbox');
    assert.equal(await corner(menu), '7px');
    const shadow = () => menu.evaluate((el) => getComputedStyle(el).boxShadow);
    assert.equal(await shadow(), 'none');
    await override(page, '--vis-float-shadow: 0 3px 8px currentColor;', async () => {
      assert.match(await shadow(), /3px 8px/);
      await override(page, '--vis-menu-shadow: none;', async () => assert.equal(await shadow(), 'none'));
      assert.match(await shadow(), /3px 8px/);
    });
    assert.equal(await shadow(), 'none');
    assert.deepEqual(await page.getByRole('option').first().evaluate((el) =>
      [el.offsetHeight, getComputedStyle(el).paddingLeft]), [touch ? 44 : 38, '17px']);
    await page.keyboard.press('Escape');
  });
  await override(page, `
    --vis-field-height: 40px; --vis-field-inset: 19px; --vis-field-radius: 4px;
    --vis-button-height: 36px; --vis-button-inset: 14px; --vis-button-radius: 2px;
    --vis-switch-height: 24px; --vis-switch-radius: 9px;
  `, async () => {
    assert.deepEqual(await read(), { ...initial, field: [!mouse && width >= 640 ? 44 : 40, 19, 4], button: [36, 14, 2],
      track: [24, 2, 9], thumb: [20, 0, 9] });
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
  const scene = async (name, state) => {
    await page.goto(server.resolvedUrls.local[0] + 'design.html?scene=' + name + '&state=' + state);
    await page.waitForSelector('body[data-scene-ready=' + state + ']');
  };
  await scene('Sessions', 'list');
  assert.ok(await page.locator('[data-session-row]').count());
  await scene('CouncilReply', 'completed');
  assert.ok(await page.locator('[data-council]').count());
  await scene('RunCases', 'open');
  const current = '[role=tab][aria-selected=true]';
  const rest = '[role=tab][aria-selected=false]';
  const active = await background(current);
  await override(page, '--vis-tab-background: rgb(4 5 6);', async () => {
    assert.equal(await background(rest), 'rgb(4, 5, 6)');
    assert.equal(await background(current), active);
    await override(page, '--vis-tab-selected-background: rgb(7 8 9);', async () => {
      assert.equal(await background(current), 'rgb(7, 8, 9)');
    });
  });
  assert.equal(await background(current), active);
  await scene('SessionStatus', 'rows');
  const row = '[data-session-row]';
  const base = await background(row);
  await override(page, '--vis-session-background: rgb(11 22 33);', async () => {
    assert.equal(await background(row), 'rgb(11, 22, 33)');
    for (const state of ['current', 'selected']) {
      await page.locator(row).first().evaluate((el, name) => { el.dataset.sessionState = name; }, state);
      assert.equal(await background(row), base);
      await override(page, '--vis-session-' + state + '-background: rgb(33 22 11);', async () => {
        assert.equal(await background(row), 'rgb(33, 22, 11)');
      });
    }
  });
}

async function checkSession(page, width, touch) {
  await page.goto(server.resolvedUrls.local[0] + 'design.html?scene=SessionFooter&state=queued&theme=blockether-dark');
  await page.waitForSelector('body[data-scene-ready=queued]');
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
    session: touch ? 44 : 32, project: touch ? 44 : 32, settings: touch ? 44 : 32,
    header: expectedScale(width, mouse).header, section: width < 640 ? 12 : 16, choice: mouse ? 28 : 44,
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

async function checkModels(page, width, touch) {
  const mouse = width >= 640 && !touch;
  await page.goto(server.resolvedUrls.local[0] + 'design.html?scene=ModelPicker&state=balanced');
  await page.waitForSelector('body[data-scene-ready=balanced]');
  await checkModelIcons(page, width, mouse);
  const read = () => page.evaluate(() => {
    const model = getComputedStyle(document.querySelector('.picker-model'));
    return [model.minHeight, model.gap, model.paddingLeft,
      ...['.picker-provider', '.picker-add', '.level-slider'].map((selector) => document.querySelector(selector).offsetHeight)];
  });
  const initial = await read();
  // Reported: a provider was too tight and a model too loose at one shared height.
  const isTablet = touch && width >= 640;
  const row = isTablet ? 44 : mouse ? 28 : 36;
  const provider = width >= 640 ? 48 : row;
  const slider = isTablet ? 44 : mouse ? 32 : 28;
  assert.deepEqual(initial, [row + 'px', '12px', '12px', provider, slider + 1, slider]);
  await override(page, `
    --vis-model-picker-row-height: 45px; --vis-model-picker-inset: 8px; --vis-model-picker-gap: 9px;
    --vis-provider-row-height: 51px; --vis-slider-height: 40px;
  `, async () => {
    assert.deepEqual(await read(), ['45px', '9px', '8px', 51, isTablet ? 45 : 41, isTablet ? 44 : 40]);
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
