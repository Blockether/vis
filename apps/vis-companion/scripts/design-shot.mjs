// Take reference shots from the running design server. Never start a second Vite.
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { parseArgs } from 'node:util';
import { chromium } from 'playwright';

const { values, positionals } = parseArgs({
  allowPositionals: true,
  options: {
    check: { type: 'boolean' }, device: { type: 'string' }, theme: { type: 'string' },
    scene: { type: 'string' }, state: { type: 'string' }, variables: { type: 'boolean' }, script: { type: 'boolean' },
  },
});
assert(!(values.script && values.variables), 'Choose one detail view');
const detail = values.script ? 'Script' : values.variables ? 'Variables' : undefined;
const devices = {
  desktop: { viewport: { width: 1360, height: 900 } },
  phone: { viewport: { width: 390, height: 844 }, isMobile: true, hasTouch: true },
};
const files = [...new Set(['Foundations', 'Controls', 'Surfaces'].flatMap(part => readFileSync('src/design/' + part + '.tsx', 'utf8')
  .match(/(?<=components\/)(?!Icons)\w+(?=\/)/g)))];
const base = 'http://127.0.0.1:15274/';
for (const term of [...positionals, values.scene, values.state, values.theme]) {
  if (term !== undefined && !/^[\w-]+$/.test(term)) throw Error('Invalid name: ' + term);
}

async function checkCopySize(page) {
  const button = page.locator('#button [data-slot="copy-button"]');
  await button.evaluate(node => node.scrollIntoView({ block: 'center' }));
  const box = () => button.evaluate(node => {
    const { x, y, width, height } = node.getBoundingClientRect();
    return [x, y, width, height];
  });
  const initial = await box();
  await page.evaluate(() => {
    Object.defineProperty(navigator, 'clipboard', { configurable: true, value: {
      writeText: () => new Promise(resolve => window.addEventListener('finish-copy', () => resolve(), { once: true })),
    } });
  });
  try {
    await page.mouse.move(initial[0] + initial[2] / 2, initial[1] + initial[3] / 2);
    await page.mouse.down();
    await button.evaluate(node => Promise.all(node.getAnimations().map(animation => animation.finished)));
    const pressed = await box();
    await page.mouse.up();
    await button.locator('[data-slot="spinner"]').waitFor();
    const pending = await box();
    await page.evaluate(() => window.dispatchEvent(new Event('finish-copy')));
    await button.getByText('Copied', { exact: true }).waitFor();
    const copied = await box();
    await button.locator('.lucide-copy').waitFor();
    assert.deepEqual(await box(), initial);
    assert.deepEqual({ pressed, pending, copied }, { pressed: initial, pending: initial, copied: initial });
  } finally {
    await page.evaluate(() => { delete navigator.clipboard; });
  }
}

async function checkButtonIcons(page) {
  const rows = page.locator('#button [data-button-example]');
  assert.equal(await rows.count(), 6);
  for (const row of await rows.all()) {
    const switches = row.getByRole('checkbox');
    const sample = row.locator('[data-sample]');
    const state = () => switches.evaluateAll(nodes => nodes.map(n => n.getAttribute('aria-checked') === 'true'));
    const expected = await state();
    assert.equal(expected.length, 2);
    const height = await sample.evaluate(node => node.firstElementChild.offsetHeight);
    for (const side of [0, 1, 0, 1]) {
      await switches.nth(side).click();
      expected[side] = !expected[side];
      assert.deepEqual(await state(), expected);
      const { heights, icons, gaps } = await sample.evaluate(node => {
        const box = node.firstElementChild.getBoundingClientRect();
        const glyphs = Array.from(node.querySelectorAll('svg'), svg => svg.getBoundingClientRect());
        const gaps = [];
        if (glyphs.length === 2) {
          const text = document.createTreeWalker(node, NodeFilter.SHOW_TEXT).nextNode();
          const range = document.createRange();
          range.selectNodeContents(text);
          const label = range.getBoundingClientRect();
          gaps.push(label.left - glyphs[0].right, glyphs[1].left - label.right);
        }
        return {
          gaps,
          heights: Array.from(node.querySelectorAll('button'), button => button.offsetHeight),
          icons: glyphs.map(r => {
            return { width: r.width, height: r.height, offset: r.y + r.height / 2 - box.y - box.height / 2,
              left: r.left - box.left, right: box.right - r.right };
          }),
        };
      });
      assert(heights.every(h => h === height), 'The label and action must fill the same height');
      assert.equal(icons.length, expected.filter(Boolean).length);
      for (const icon of icons) {
        assert.equal(icon.width, icon.height);
        assert.equal(icon.height, icons[0].height);
        assert(Math.abs(icon.offset) < 0.1, 'Icon must be vertically centred');
      }
      if (icons.length === 2) {
        assert(Math.abs(icons[0].left - icons[1].right) < 0.1, 'Icon insets must match');
        assert(gaps.every(gap => Math.abs(gap - 4) < 0.1), 'Both icons should be one XS space from the label');
      }
    }
  }
}

async function check(page) {
  const sections = await page.locator('[data-example]').evaluateAll(nodes => nodes.map(node => ({
    id: node.id, files: (node.dataset.files ?? '').split(' '), overflow: node.scrollWidth - node.clientWidth,
  })));
  assert.equal(new Set(sections.map(item => item.id)).size, sections.length);
  assert.deepEqual(files.filter(file => !sections.some(item => item.files.includes(file))), [], 'Missing UI examples');
  assert.deepEqual(sections.filter(item => item.overflow > 1), [], 'Clipped sections');
  assert.doesNotMatch(await page.locator('main').innerText(), /\b(?:kanban|boards?)\b/i);
  assert.deepEqual(await page.locator('[data-group="Foundations"] [data-example]').evaluateAll(nodes =>
    nodes.map(node => node.id)), ['palette', 'typography', 'spacing', 'layout', 'icons']);
  assert.equal(await page.locator('nav a[href="#layout"]').count(), 1);
  const icons = page.locator('#icons');
  const iconRoles = ['--icon-action', '--icon-row', '--icon-mark'];
  assert.equal(await icons.getAttribute('data-roles'), iconRoles.join(' '));
  assert.deepEqual(await icons.locator('dt').allTextContents(), ['LG', 'MD', 'SM']);
  const glyphs = await icons.locator('dd svg').evaluateAll(nodes => nodes.map(n => n.getBoundingClientRect().width));
  assert.equal(glyphs.length, 3);
  assert(glyphs[0] > glyphs[1] && glyphs[1] > glyphs[2]);
  const iconVariables = icons.getByRole('button', { name: 'Variables' });
  await iconVariables.click();
  assert.deepEqual(await icons.locator('[data-variable]').evaluateAll(nodes => nodes.map(n => n.dataset.variable)), iconRoles);
  await iconVariables.click();
  const heights = ['--height-lg', '--height-md', '--height-sm'];
  assert.deepEqual((await page.locator('#layout').getAttribute('data-roles')).split(' '), heights);
  assert.deepEqual(await page.locator('#layout tbody tr td:last-child code').allTextContents(), heights);
  assert.equal(await page.locator('#copy-button, nav a[href="#copy-button"]').count(), 0);
  await checkCopySize(page);
  await checkButtonIcons(page);
  const actions = page.locator('#button [data-sample] button');
  assert.equal(await actions.locator('button').count(), 0);
  assert.equal(await actions.locator('.lucide-copy').count(), 1);
  assert.equal(await actions.locator('.lucide-x').count(), 2);
  if (await page.evaluate(() => matchMedia('(pointer: coarse)').matches)) {
    assert(await actions.evaluateAll(buttons => buttons.every(button => {
      const r = button.getBoundingClientRect();
      button.scrollIntoView({ block: 'center' });
      const { x, y } = button.getBoundingClientRect();
      return [-21, 21].every(dy => button.contains(document.elementFromPoint(x + r.width / 2, y + r.height / 2 + dy)));
    })), 'The whole 44px touch target activates its own button');
  }
  assert.deepEqual(await page.locator('#layout [data-size]').evaluateAll(nodes => nodes.map(n => n.offsetHeight)),
    [28, 32, 28, 32, 24, 32]);
  const fine = await page.evaluate(() => matchMedia('(pointer: fine)').matches);
  assert.deepEqual(await page.locator('#tabs [role="tab"]').evaluateAll(nodes => [...new Set(nodes.map(n => n.offsetHeight))]),
    [fine ? 28 : 32]);
  assert.deepEqual(await page.locator('#button [data-sample] > *').evaluateAll(nodes => nodes.map(n => n.offsetHeight)),
    Array(6).fill(fine ? 28 : 32));
  await page.locator('#button').getByRole('button', { name: 'Image #1' }).click();
  await page.locator('#button').getByRole('button', { name: 'Remove image' }).click();
  await page.locator('#button').getByRole('button', { name: 'Restore' }).click();
  for (const id of ['button', 'input', 'search-input', 'select']) {
    assert((await page.locator('#' + id).getAttribute('data-roles')).split(' ').includes('--height-md'));
  }
  for (const id of ['item','dialog','tabs']) {
    assert((await page.locator('#' + id).getAttribute('data-roles')).split(' ').includes('--height-lg'));
  }
  assert.equal(await page.locator('#variables [data-variable$="-height"], #variables [data-variable="--touch-target"]').count(), 0);
  const typography = page.locator('#typography');
  const steps = ['display', 'head', 'subhead', 'message', 'title', 'body', 'ui'];
  const samples = typography.locator('[data-preview] dl > div');
  assert.deepEqual(await samples.locator('dt').allTextContents(), steps);
  const classes = steps.map(step => 'type-' + step);
  assert.deepEqual(await samples.locator('code').allTextContents(), classes);
  assert.deepEqual(await samples.evaluateAll(rows => rows.map(row => row.querySelector('dd').className)), classes);
  assert(await samples.evaluateAll((rows, names) => rows.every((row, i) => {
    const sample = row.querySelector('dd');
    const css = getComputedStyle(sample);
    const root = getComputedStyle(document.documentElement);
    return css.fontSize === root.getPropertyValue('--text-' + names[i]).trim()
      && css.lineHeight === root.getPropertyValue('--leading-' + names[i]).trim()
      && sample.offsetHeight === parseFloat(css.lineHeight) && row.scrollWidth <= row.clientWidth;
  }), steps), 'Each sample must fit one line and use its own scale step');
  const typeVariables = typography.getByRole('button', { name: 'Variables' });
  await typeVariables.click();
  assert.deepEqual(await typography.locator('[data-variable]').evaluateAll(nodes => nodes.map(n => n.dataset.variable)),
    steps.flatMap(name => ['--text-' + name, '--leading-' + name]));
  await typeVariables.click();
  const spacing = page.locator('#spacing');
  const sizes = ['XXL', 'XL', 'LG', 'MD', 'SM', 'XS'];
  assert.deepEqual(await spacing.locator('[data-preview] dt').allTextContents(), sizes);
  const bars = spacing.locator('[data-preview] [aria-hidden=true]');
  assert.deepEqual(await bars.evaluateAll(nodes => nodes.map(n => n.getBoundingClientRect().width)), [24, 20, 16, 12, 8, 4]);
  const spacingVariables = spacing.getByRole('button', { name: 'Variables' });
  await spacingVariables.click();
  assert.deepEqual(await spacing.locator('[data-variable]').evaluateAll(nodes => nodes.map(n => n.dataset.variable)),
    sizes.map(size => '--space-' + size.toLowerCase()));
  await spacingVariables.click();
  assert.equal(await page.locator('#variables [data-variable^="--vis-"]').count(), 0);
  assert.deepEqual(await spacing.locator('[data-preview] code').allTextContents(),
    sizes.map(size => '--space-' + size.toLowerCase()));
  const screens = sections.filter(item => item.id.startsWith('screen-')).map(item => item.id.slice(7));
  assert.deepEqual(screens.sort(), ['ImageViewer', 'ModelPicker', 'SessionArchived', 'SessionFooter', 'Sessions', 'Settings', 'Tasks'],
    'Only current Companion screens and dialogs belong in the catalogue');
  assert.equal(await page.locator('#label').count(), 0);
  assert.equal(await page.locator('#screen-Sessions').getAttribute('data-states'), 'list menu select actions');
  assert(await page.locator('nav h2').evaluateAll(nodes =>
    nodes.length > 0 && nodes.every(node => {
      const css = getComputedStyle(node);
      return css.backgroundColor !== getComputedStyle(node.closest('aside')).backgroundColor
        && css.color !== getComputedStyle(node.closest('nav')).color && Number(css.fontWeight) >= 600 && parseFloat(css.borderBottomWidth) > 0
        && parseFloat(css.borderTopWidth) > 0 && css.borderTopColor !== css.borderBottomColor
        && node.style.borderTopColor === 'var(--color-edge-strong)';
    })));
  const header = page.locator('header').first();
  const mode = header.getByRole('button', { name: /^Mode: / });
  const initialMode = await mode.getAttribute('aria-label');
  const modeIcons = new Set();
  for (let i = 0; i < 3; i++) {
    modeIcons.add(await mode.locator('svg').innerHTML());
    await mode.click();
  }
  assert.equal(modeIcons.size, 3);
  assert.equal(await mode.getAttribute('aria-label'), initialMode);
  const cycleTo = async label => {
    for (let i = 0; i < 3 && await mode.getAttribute('aria-label') !== label; i++) await mode.click();
    assert.equal(await mode.getAttribute('aria-label'), label);
  };
  const themePicker = header.getByRole('combobox', { name: 'Theme' });
  await themePicker.click();
  const menu = page.getByRole('listbox', { name: 'Theme' });
  await menu.waitFor();
  assert.deepEqual(await menu.getByRole('option').allTextContents(),
    ['Modern', 'Blockether', 'Tokyo', 'Solarized', 'E-Ink', 'High Contrast']);
  await menu.getByRole('option', { name: 'Tokyo', exact: true }).click();
  assert(await themePicker.evaluate(node => {
    const header = node.closest('header');
    return header.querySelector('button[aria-label^="Mode: "]').getBoundingClientRect().right < node.getBoundingClientRect().left
      && node.getBoundingClientRect().right >= header.getBoundingClientRect().right - 32
      && header.scrollWidth === header.clientWidth;
  }));
  const pickerRight = () => themePicker.evaluate(node => node.getBoundingClientRect().right);
  const right = await pickerRight();
  await cycleTo('Mode: Auto');
  await page.emulateMedia({ colorScheme: 'dark' });
  await page.locator('html[data-theme="tokyonight-moon"]').waitFor({ state: 'attached' });
  await page.emulateMedia({ colorScheme: 'light' });
  await page.locator('html[data-theme="tokyonight-day"]').waitFor({ state: 'attached' });
  await themePicker.click();
  await menu.getByRole('option', { name: 'E-Ink', exact: true }).click();
  assert.equal(await mode.count(), 0);
  assert.equal(await pickerRight(), right);
  await themePicker.click();
  await menu.getByRole('option', { name: 'Blockether', exact: true }).click();
  await cycleTo(initialMode);
  const checkbox = page.locator('#checkbox');
  assert.deepEqual(await checkbox.getByRole('tab').allTextContents(), ['row', 'bare', 'icon']);
  await checkbox.getByRole('tab', { name: 'bare' }).click();
  await checkbox.getByRole('checkbox', { name: 'Notifications' }).click();
  await checkbox.getByRole('tab', { name: 'icon' }).click();
  assert.equal(await checkbox.getByRole('checkbox', { name: 'Notifications' }).isChecked(), false);
  const toolbar = checkbox.locator('header');
  const aligned = await toolbar.evaluate(node => {
    const rects = [...node.querySelectorAll('button')].map(button => button.getBoundingClientRect());
    return rects.every(rect => rect.top === rects[0].top && rect.bottom === rects[0].bottom)
      && rects[2].right <= rects[3].left && rects[4].right === node.getBoundingClientRect().right;
  });
  assert(aligned, 'Variants and inspectors must share one toolbar');
  const vars = checkbox.getByRole('button', { name: 'Variables' });
  const code = checkbox.getByRole('button', { name: 'Script', exact: true });
  assert.equal(await vars.innerText(), 'Variables');
  assert.equal(await code.innerText(), 'Script');
  assert.equal(await vars.locator('svg').count(), 1);
  assert.equal(await code.locator('svg').count(), 1);
  assert.equal(await toolbar.getByRole('separator').count(), 1);
  await vars.click();
  await checkbox.locator('[data-variable]').first().waitFor();
  await code.click();
  assert.equal(await checkbox.locator('[data-variable]').count(), 0);
  assert.match(await checkbox.locator('pre').innerText(), /Checkbox/);
  assert(await checkbox.locator('pre .text-code-syntax-keyword').count() > 0);
  assert(await checkbox.locator('pre [data-code-number]').count() > 1);
  const copy = checkbox.getByRole('button', { name: 'Copy checkbox script' });
  assert(await copy.evaluate(button => button.offsetHeight <= 14 && button.offsetWidth <= 14));
  await code.click();
  assert.equal(await checkbox.locator('pre').count(), 0);
  assert.equal(await checkbox.getByRole('tab', { selected: true }).innerText(), 'icon');
  const group = page.locator('#toggle-group');
  assert.equal(await group.getByRole('radiogroup').count(), 1);
  const picker = group.getByRole('radiogroup', { name: 'Location' });
  assert.equal(await picker.getByRole('radio').count(), 3);
  assert(await picker.getByRole('radio', { name: 'Remote' }).isDisabled());
  await picker.getByRole('radio', { name: 'Local' }).press('ArrowRight');
  const shared = picker.getByRole('radio', { name: 'Shared' });
  assert(await shared.evaluate(node => node === document.activeElement));
  await shared.press('Space');
  assert.equal(await shared.getAttribute('aria-checked'), 'true');
  const labels = await page.locator('#button [data-variant-label]').evaluateAll(nodes =>
    nodes.map(node => ({ text: node.textContent, x: node.getBoundingClientRect().left, weight: Number(getComputedStyle(node).fontWeight) })));
  assert.deepEqual(labels.map(label => label.text), ['default', 'outline', 'cancel', 'ghost', 'danger', 'info']);
  assert.equal(await actions.count(), labels.length + 1);
  assert.equal(await page.locator('#textarea [data-preview] textarea').count(), 1);
  const input = page.locator('#input [data-preview]');
  const field = input.getByRole('textbox', { name: 'Project name' });
  const clear = input.getByRole('button', { name: 'Clear' });
  await field.fill('Demo');
  const box = await field.boundingBox();
  const action = await clear.boundingBox();
  assert(box.x + box.width < action.x && box.y === action.y && box.height === action.height);
  await clear.click();
  assert.equal(await field.inputValue(), '');
  assert(await clear.isDisabled());
  assert(labels.every(label => label.x === labels[0].x && label.weight >= 600));
  const tabs = page.locator('#tabs [role="tablist"]');
  await tabs.nth(1).getByRole('tab', { name: 'Review' }).click();
  assert.deepEqual(await tabs.locator('[aria-selected=true]').allTextContents(), ['Files', 'Review', 'Files']);
  const widths = page.locator('#button [data-button-example]:first-child [data-sample] button, #toggle [data-preview] button');
  const measure = () => widths.evaluateAll(nodes => nodes.map(node => node.offsetWidth));
  assert((await measure()).every(width => width >= 64), 'Short labels need a minimum width');
  await page.locator('main').evaluate(node => node.style.setProperty('--control-min-width', '86px'));
  assert((await measure()).every(width => width >= 86));
  await page.locator('main').evaluate(node => node.style.removeProperty('--control-min-width'));
  assert.equal(await page.locator('#settings-search').count(), 0);
  const settings = page.locator('#search-input').getByRole('searchbox', { name: 'Search settings' });
  await settings.fill('Test');
  await settings.press('Escape');
  assert.equal(await settings.inputValue(), '');
  const range = page.locator('#range-slider');
  const slider = range.getByRole('slider');
  await slider.press('ArrowRight');
  const value = await slider.inputValue();
  await range.getByRole('tab', { name: 'Vertical' }).click();
  assert.equal(await slider.getAttribute('aria-orientation'), 'vertical');
  assert.equal(await slider.inputValue(), value);
  await range.getByRole('tab', { name: 'Disabled' }).click();
  assert(await slider.isDisabled());
  const levels = page.locator('#level-slider');
  await levels.getByRole('tab', { name: 'Plain' }).click();
  assert.equal(await levels.getByRole('slider').getAttribute('aria-label'), 'Effort');
  const palette = await page.locator('#color-picker').getAttribute('data-roles');
  assert(palette.includes('--swatch-picker-foreground') && palette.includes('--swatch-editor-background'));
  const navigation = page.getByRole('button', { name: 'Design navigation' });
  if (await navigation.isVisible()) await navigation.click();
  await page.locator('nav a[href="#button"]').click();
  await page.waitForURL('**#button');
  assert.equal(await page.locator('header').first().evaluate(header => header.getBoundingClientRect().top), 0,
    'Section links must keep the navigation and theme picker in view');
  const button = page.locator('#button');
  const save = button.getByRole('button', { name: 'Save', exact: true });
  await save.focus();
  assert(await save.evaluate(node => node === document.activeElement));
  await button.getByRole('button', { name: 'Variables' }).click();
  await button.locator('[data-variable="--height-md"]').waitFor();
  await page.locator('#dialog [data-preview] button').first().click();
  await page.getByRole('dialog').first().waitFor();
  await page.keyboard.press('Escape');
  await page.getByRole('dialog').first().waitFor({ state: 'hidden' });
  if (await navigation.isVisible()) await navigation.click();
  await page.getByRole('searchbox', { name: 'Find a component' }).fill('Settings');
  await page.getByRole('link', { name: 'Settings', exact: true }).click();
  const screen = page.frameLocator('#screen-Settings iframe');
  await screen.locator('body[data-scene-ready=navigation]').waitFor();
  await page.locator('#screen-Settings summary').click();
}

if (values.check) {
  // A gallery example must not be the only consumer of a shared control.
  const { build } = await import('vite');
  const bundle = await build({ logLevel: 'error', build: { write: false } });
  const modules = new Set(bundle.output.flatMap(chunk => Object.keys(chunk.modules ?? {}))
    .map(file => file.replaceAll('\\', '/').match(/\/components\/(\w+)\/\1\.tsx$/)?.[1]).filter(Boolean));
  assert.deepEqual(files.filter(file => !modules.has(file)), [], 'UI files absent from the Companion build');
}
const browser = await chromium.launch();
try {
  for (const device of values.device ? [values.device] : Object.keys(devices)) {
    assert(Object.hasOwn(devices, device), 'Unknown device');
    for (const theme of values.theme ? [values.theme] : ['blockether-light', 'blockether-dark']) {
      const page = await browser.newPage({ ...devices[device], reducedMotion: 'reduce' });
      const errors = [];
      page.on('pageerror', error => { console.error(error.message); errors.push(error.message); });
      const query = new URLSearchParams({ theme });
      if (values.scene) query.set('scene', values.scene);
      if (values.state) query.set('state', values.state);
      const response = await page.goto(base + '?' + query);
      assert(response?.ok(), 'Open the dev server first');
      assert(!(await response.text()).includes('CapacitorStorage.'), 'The catalogue must not seed gateway storage');
      await page.waitForSelector(values.scene ? 'body[data-scene-ready]' : 'body[data-design-ready]');
      await page.evaluate(() => document.fonts.ready);
      assert.equal(await page.locator('vite-error-overlay').count(), 0, 'Vite reported a build error');
      if (!values.scene) {
        assert.equal(new URL(page.url()).searchParams.get('theme'), theme, 'Choose a Settings theme preference');
        if (!(await page.locator('header').first().getByRole('button', { name: 'Mode: Auto' }).count())) {
          assert.equal(await page.locator('html').getAttribute('data-theme'), theme);
        }
      }
      if (values.check) {
        await check(page);
        console.log('Checked', device, theme);
      } else {
        for (const id of positionals.length ? positionals : ['']) {
          const target = id && page.locator('article#' + id);
          const viewport = page.viewportSize();
          if (target) {
            assert.equal(await target.count(), 1, 'Unknown section: ' + id);
            if (detail) await target.getByRole('button', { name: detail, exact: true }).click();
            // Locator screenshots clip at the scroll pane. Keep the requested width and
            // pointer but give a tall specimen enough space for every row.
            const extra = await target.evaluate(node => node.offsetHeight - node.closest('main').clientHeight);
            if (extra > 0) await page.setViewportSize({ ...viewport, height: viewport.height + extra + 1 });
            await target.evaluate(node => node.scrollIntoView());
          }
          const name = values.scene ? [values.scene, values.state].filter(Boolean).join('.') : [id || 'overview', detail?.toLowerCase()].filter(Boolean).join('.');
          const path = 'design-shots/' + [name, device, theme, 'png'].join('.');
          await (target || page).screenshot({ path, animations: 'disabled' });
          if (target) await page.setViewportSize(viewport);
          console.log(path);
        }
      }
      assert.deepEqual(errors, []);
      await page.close();
    }
  }
} finally {
  await browser.close();
}
