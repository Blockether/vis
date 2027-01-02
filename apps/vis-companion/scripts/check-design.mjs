import { loadDesign } from './load-design.mjs';
import { checkReferenceSearch } from './check-reference-search.mjs';
// Check the design system in the running dev server. Never start a second Vite.
// `node scripts/check-design.mjs Button SessionRow` checks only these sections.
import assert from 'node:assert/strict';
import { readdirSync } from 'node:fs';
import { parseArgs } from 'node:util';
import { chromium } from 'playwright';
import { checkManual } from './check-manual.mjs';
import { buttonLabels, checkIconPickers } from './check-button-icons.mjs';
import { checkContrast } from './check-contrast.mjs';
import { checkTouchAreas } from './check-touch.mjs';

const { positionals: only } = parseArgs({ allowPositionals: true });
const devices = {
  desktop: { viewport: { width: 1360, height: 900 } },
  phone: { viewport: { width: 390, height: 844 }, isMobile: true, hasTouch: true },
};
const components = readdirSync('src/components', { withFileTypes: true }).filter(entry => entry.isDirectory()).map(entry => entry.name);
const base = 'http://127.0.0.1:15274/';

/** Each component has one section. It draws something and fits the page. */
async function checkSections(page, names) {
  const sections = await page.locator('[data-component]').evaluateAll(nodes => nodes.map(node => {
    const preview = node.querySelector('[data-preview]');
    return {
      name: node.dataset.component, overflow: node.scrollWidth - node.clientWidth,
      draws: [...preview.querySelectorAll('*')].some(item => !item.closest('[data-variant-label]') && item.getClientRects().length > 0),
    };
  }));
  assert.deepEqual(names.filter(name => sections.filter(item => item.name === name).length !== 1), [], 'Each component needs one section');
  const chosen = sections.filter(item => names.includes(item.name));
  assert.deepEqual(chosen.filter(item => !item.draws).map(item => item.name), [], 'Empty sections');
  assert.deepEqual(chosen.filter(item => item.overflow > 1), [], 'Clipped sections');
}

async function checkControlHeights(page) {
  const toolbars = page.locator('.diff-toolbar-controls, [aria-label="Visualization controls"] > :first-child');
  const note = page.locator('#input textarea[aria-label="Note"]');
  const draft = page.locator('#draft-editor .draft-row').first();
  const checkHeight = async height => {
    assert.deepEqual(await toolbars.evaluateAll(nodes => [...new Set(nodes.map(n => n.offsetHeight))]), [height]);
    for (const field of [note, draft]) assert.equal(await field.evaluate(node => node.offsetHeight), height);
  };
  await checkHeight(28);
  const heightOverride = await page.addStyleTag({ content: ':root { --height-md: 40px; }' });
  try {
    await checkHeight(40);
  } finally {
    await heightOverride.evaluate(style => style.remove());
  }
  await checkHeight(28);
}

async function checkLevelSlider(page) {
  const section = page.locator('#level-slider');
  const slider = section.getByRole('slider', { name: 'Thinking' });
  const hints = () => slider.locator('.level-slider-hint').evaluateAll(nodes => nodes.map(node => {
    if (!node.getClientRects().length) return null;
    const row = node.parentElement;
    return Math.round(row.getBoundingClientRect().right - node.getBoundingClientRect().right
      - parseFloat(getComputedStyle(row).paddingRight));
  }));
  assert.equal(await slider.getAttribute('aria-valuetext'), 'medium');
  const medium = await hints();
  await slider.press('ArrowRight');
  assert.equal(await slider.getAttribute('aria-valuetext'), 'high');
  assert.deepEqual(await hints(), medium, 'Keep the right edge of both hint layers fixed between Medium and High');
  if (page.viewportSize().width >= 1024) assert.deepEqual(medium, [0, 0]);
  assert.equal(await section.getByRole('tab').count(), 0);
  assert(await slider.locator('svg').first().isVisible());
  await slider.press('ArrowLeft');
}

async function checkCopySize(page) {
  const button = page.locator('#button [data-action="copy"]');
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

async function checkItems(page) {
  const single = page.locator('#item');
  const group = page.locator('#item-group');
  const variant = (example, name) => example.getByRole('tab', { name, exact: true }).click();
  const markWidth = row => row.locator('[aria-hidden="true"]').first().evaluate(mark => mark.offsetWidth);
  const checkWidth = await markWidth(group.getByRole('checkbox', { name: 'Companion', exact: true }));
  assert.equal(await page.locator('#radio, #radio-group').count(), 0);
  for (const example of [single, group]) {
    const box = example.getByRole('checkbox', { name: 'Companion', exact: true });
    const side = example.getByRole('checkbox', { name: 'Right side' });
    const disabled = example.getByRole('checkbox', { name: 'Disabled' });
    const markIsFirst = () => box.evaluate(row => row.querySelector('[aria-hidden="true"]').matches(':first-child'));
    assert(await box.isChecked());
    assert(await markIsFirst());
    await side.click();
    assert(!(await markIsFirst()));
    await disabled.click();
    assert(await box.isDisabled());
    await disabled.click();
    await side.click();
    await box.click();
    assert(!(await box.isChecked()));
    await variant(example, 'Switch');
    const toggle = example.getByRole('switch', { name: /Companion/ });
    assert(!(await toggle.isChecked()));
    assert.equal(await toggle.evaluate(node => node.parentElement.offsetHeight), 28, 'Keep the row height when switching controls');
    await example.getByText('Companion', { exact: true }).click();
    assert(await toggle.isChecked());
    await variant(example, 'Checkbox');
    assert(await box.isChecked());
  }
  await variant(single, 'Action');
  const action = single.locator('[data-preview] [data-slot="item"]');
  await action.click();
  assert.equal(await action.getAttribute('aria-pressed'), 'true');
  await variant(single, 'Checkbox');
  await group.getByRole('checkbox', { name: 'Gateway', exact: true }).click();
  assert.equal(await group.getByRole('group', { name: 'Project', exact: true }).getByRole('checkbox', { checked: true }).count(), 2);
  await variant(group, 'Radio');
  const item = group.locator('[data-slot="item"][aria-expanded]');
  const projects = group.getByRole('radiogroup', { name: 'Project' });
  assert.equal(await item.count(), 1, 'Show Project inside the ItemGroup example');
  const frames = await group.locator('[data-preview] [data-slot="item"]').evaluateAll(rows => rows.map(row => {
    const rect = row.getBoundingClientRect();
    const style = getComputedStyle(row);
    return [rect.left, rect.right, rect.height, style.borderLeftWidth, style.paddingLeft];
  }));
  assert.equal(frames.length, 4);
  for (const frame of frames) assert.deepEqual(frame, [frames[0][0], frames[0][1], 28, '1px', frames[0][4]]);
  const gateway = projects.getByRole('radio', { name: 'Gateway' });
  const contract = projects.getByRole('radio', { name: 'Contract' });
  assert.equal(await markWidth(gateway), checkWidth, 'Keep labels aligned between checkbox and radio rows');
  await gateway.click();
  assert(await gateway.isChecked());
  await gateway.press('ArrowDown');
  assert(await contract.isChecked());
  assert.match(await item.innerText(), /Contract/);
  await item.click();
  await projects.waitFor({ state: 'hidden' });
  await item.press('Enter');
  assert(await contract.isChecked());
  await variant(group, 'Checkbox');
  assert(await group.getByRole('checkbox', { name: 'Gateway', exact: true }).isChecked());
}

async function checkChip(page) {
  const example = page.locator('#chip [data-preview]');
  const open = example.getByRole('button', { name: 'Image', exact: true });
  const remove = example.getByRole('button', { name: 'Remove image' });
  const chips = page.locator('#chip [data-slot="chip"], #mark-chip [data-slot="chip"]');
  const sizes = await chips.evaluateAll(nodes => nodes.map(chip => {
    const end = chip.querySelector('[data-slot="chip-remove"]');
    const face = getComputedStyle(chip).backgroundColor;
    const accent = getComputedStyle(end).backgroundColor;
    return [chip.offsetHeight, end.offsetHeight, accent !== face && accent !== 'rgba(0, 0, 0, 0)'];
  }));
  assert.deepEqual(sizes, [28, 16, 28, 28, 16, 16, 16].map(height => [height, height, true]));
  const file = example.getByText('brief.pdf', { exact: true });
  await file.click();
  const cross = example.getByRole('button', { name: 'Remove brief.pdf' });
  assert(await cross.isVisible());
  await cross.press('Space');
  assert.equal(await file.count(), 0);
  await example.getByRole('button', { name: 'Restore file' }).click();
  const disabled = example.getByRole('button', { name: 'Remove notes.txt' });
  assert(await disabled.isDisabled());
  assert(await disabled.evaluate(button => Number(getComputedStyle(button.closest('[data-slot="chip"]')).opacity) < 1),
    'A disabled chip has a visible disabled state');
  await open.click();
  assert(await example.getByText('Image opened').isVisible());
  await remove.press('Enter');
  assert.equal(await open.count(), 0);
  await example.getByRole('button', { name: 'Restore image' }).click();
  assert(await open.isVisible());
}

async function checkButtonIcons(page) {
  const rows = page.locator('#button [data-button-example]');
  assert.equal(await rows.count(), buttonLabels.length);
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

async function checkColourFields(page) {
  const picker = page.locator('#color-picker');
  const selector = picker.getByRole('combobox', { name: 'Colour format' });
  const geometry = () => selector.evaluate(trigger => {
    const panel = trigger.closest('[data-slot="color-picker"]').getBoundingClientRect();
    const button = trigger.getBoundingClientRect();
    return [panel.height, button.top - panel.top, button.left - panel.left, button.width];
  });
  const initial = await geometry();
  for (const format of ['HEX', 'RGB', 'HSL', 'HEX']) {
    if (await selector.innerText() !== format) {
      await selector.click();
      await page.getByRole('option', { name: format, exact: true }).click();
    }
    await page.mouse.move(0, 0);
    await selector.blur();
    assert.deepEqual(await geometry(), initial, format + ' must keep the picker and selector in place');
    const fields = picker.locator('input:not([type=range]), [role=combobox]');
    assert.equal(await fields.count(), format === 'HEX' ? 2 : 4);
    for (const field of await fields.all()) {
      assert(await field.evaluate(node => {
        const style = getComputedStyle(node);
        return style.borderWidth === '1px' && style.borderStyle === 'solid'
          && style.borderColor !== 'rgba(0, 0, 0, 0)' && style.borderColor !== style.backgroundColor;
      }), format + ' fields and format selector need visible edges before focus');
    }
  }
}

async function check(page) {
  await checkSections(page, components);
  const ids = await page.locator('[data-example]').evaluateAll(nodes => nodes.map(node => node.id));
  assert.equal(new Set(ids).size, ids.length);
  assert.doesNotMatch(await page.locator('main').innerText(), /\b(?:kanban|boards?)\b/i);
  assert.deepEqual(await page.locator('[data-group="Foundations"] [data-example]').evaluateAll(nodes =>
    nodes.map(node => node.id)), ['palette', 'typography', 'spacing', 'layout', 'icon-sizes', 'variables']);
  assert.equal(await page.locator('nav a[href="#layout"]').count(), 1);
  const directory = page.locator('#variables');
  const toggleDirectory = directory.getByRole('button', { name: 'All variables' });
  assert.equal(await toggleDirectory.getAttribute('aria-expanded'), 'false');
  await toggleDirectory.click();
  assert.ok(await directory.getByLabel('Filter variables').isVisible());
  const sharedRows = directory.locator('[data-variable]');
  assert.equal(await sharedRows.count(), 0);
  for (const layer of ['Global', 'Semantic']) {
    await directory.getByRole('button', { name: new RegExp('^' + layer) }).click();
  }
  const sharedCount = await sharedRows.count();
  assert.ok(sharedCount >= 150 && sharedCount <= 200);
  assert.equal(await directory.locator('[data-variable="--layout-button-inset"]').count(), 0);
  const filter = directory.getByLabel('Filter variables');
  await filter.fill('--palette-dialog-border');
  assert.equal(await directory.locator('[data-variable]').count(), 1);
  assert.ok(await directory.getByText('1 result', { exact: true }).isVisible());
  await filter.fill('');
  assert.equal(await directory.locator('[data-variable]').count(), sharedCount);
  assert.equal(await directory.locator('[data-variable^="--vis-"]').count(), 0);
  await toggleDirectory.click();
  await filter.waitFor({ state: 'hidden' });
  assert.equal(await toggleDirectory.getAttribute('aria-expanded'), 'false');
  const icons = page.locator('#icon-sizes');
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
  await checkCopySize(page);
  await checkButtonIcons(page);
  const actions = page.locator('#button [data-sample] button');
  assert.equal(await actions.locator('button').count(), 0);
  assert.equal(await actions.locator('.lucide-copy').count(), 1);
  assert.equal(await actions.locator('.lucide-x').count(), 1);
  if (await page.evaluate(() => matchMedia('(pointer: coarse)').matches)) {
    const targets = actions.or(page.locator('#chip [data-slot="chip"]').first().getByRole('button'));
    assert(await targets.evaluateAll(buttons => buttons.every(button => {
      const r = button.getBoundingClientRect();
      button.scrollIntoView({ block: 'center' });
      const { x, y } = button.getBoundingClientRect();
      return [-21, 21].every(dy => button.contains(document.elementFromPoint(x + r.width / 2, y + r.height / 2 + dy)));
    })), 'The whole 44px touch target activates its own button');
  }
  assert.deepEqual(await page.locator('#layout [data-size]').evaluateAll(nodes => nodes.map(n => n.offsetHeight)),
    [28, 28, 28, 28, 24, 28]);
  assert.deepEqual(await page.locator('#tabs [role="tab"]').evaluateAll(nodes => [...new Set(nodes.map(n => n.offsetHeight))]),
    [28]);
  assert.deepEqual(await page.locator('#button [data-sample] > *').evaluateAll(nodes => nodes.map(n => n.offsetHeight)),
    buttonLabels.map(() => 28));
  await checkChip(page);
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
  assert.deepEqual(await spacing.locator('[data-preview] code').allTextContents(),
    sizes.map(size => '--space-' + size.toLowerCase()));
  assert(await page.locator('nav h2').evaluateAll(nodes => {
    const probe = document.createElement('span');
    probe.style.borderTopColor = 'var(--color-edge-strong)';
    nodes[0]?.append(probe);
    const edge = getComputedStyle(probe).borderTopColor;
    probe.remove();
    return nodes.length > 0 && nodes.every(node => {
      const css = getComputedStyle(node);
      return css.backgroundColor !== getComputedStyle(node.closest('aside')).backgroundColor
        && css.color !== getComputedStyle(node.closest('nav')).color && Number(css.fontWeight) >= 600 && parseFloat(css.borderBottomWidth) > 0
        && parseFloat(css.borderTopWidth) > 0 && css.borderTopColor !== css.borderBottomColor
        && css.borderTopColor === edge;
    });
  }));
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
  assert.equal(await checkbox.getByRole('tab').count(), 0);
  const notifications = checkbox.getByRole('checkbox', { name: 'Notifications', exact: true });
  await notifications.click();
  assert.equal(await notifications.isChecked(), false);
  assert.equal(await checkbox.getByRole('checkbox', { name: 'All channels' }).getAttribute('aria-checked'), 'mixed');
  assert(await checkbox.getByRole('checkbox', { name: 'Disabled' }).isDisabled());
  await checkItems(page);
  const toggle = page.locator('#switch').getByRole('switch');
  await page.locator('#switch [data-preview]').getByText('Notifications', { exact: true }).click();
  assert.equal(await toggle.isChecked(), false);
  const toolbar = page.locator('#range-slider header');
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
  const copy = checkbox.getByRole('button', { name: 'Copy Checkbox script' });
  assert(await copy.evaluate(button => button.offsetHeight <= 14 && button.offsetWidth <= 14));
  await code.click();
  assert.equal(await checkbox.locator('pre').count(), 0);
  assert.equal(await notifications.isChecked(), false);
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
  assert.deepEqual(labels.map(label => label.text), buttonLabels);
  assert.equal(await actions.count(), labels.length);
  await checkIconPickers(page);
  const input = page.locator('#input [data-preview]');
  const note = input.locator('textarea');
  assert.equal(await note.count(), 1);
  await note.fill('First line\nSecond line');
  assert.equal(await note.inputValue(), 'First line\nSecond line');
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
  const path = page.locator('#search-input').getByText('src /', { exact: true });
  const query = page.locator('#search-input').getByRole('searchbox', { name: 'Search files' });
  const metrics = locator => locator.evaluate(node => {
    const style = getComputedStyle(node);
    return [style.fontFamily, style.fontSize, style.lineHeight, style.fontWeight];
  });
  assert.deepEqual(await metrics(path), await metrics(query), 'The path and search query share one type style');
  const pathEnd = await path.boundingBox();
  const queryStart = await query.boundingBox();
  assert(queryStart.x - pathEnd.x - pathEnd.width <= 8, 'Keep the query close to the path separator');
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
  const form = page.locator('#form-label');
  const formMetrics = await form.locator('[data-slot="form-label"]').evaluateAll(rows => rows.map(row => {
    const labelNode = row.querySelector('label > [data-slot="text"]');
    const label = getComputedStyle(labelNode);
    const field = getComputedStyle(row.querySelector('input'));
    const mark = row.querySelector('[data-setting-info], [data-save-status]');
    const box = row.querySelector('input').getBoundingClientRect();
    const caption = labelNode.getBoundingClientRect();
    return {
      matches: field.fontSize === label.fontSize && field.lineHeight === label.lineHeight,
      stacked: box.top >= caption.bottom && Math.abs(box.left - caption.left) < 1,
      inset: mark && box.right - mark.getBoundingClientRect().right,
    };
  }));
  assert(formMetrics.length && formMetrics.every(row => row.matches), 'Match field and label typography');
  assert(formMetrics.every(row => row.stacked), 'Place every label above its field');
  const marks = formMetrics.flatMap(row => row.inset === null ? [] : [row.inset]);
  assert(marks.length && marks.every(inset => inset >= 0 && inset <= 10), 'Align form icons above the right edge');
  await checkColourFields(page);
  const palette = await page.locator('#color-picker').getAttribute('data-roles');
  assert(palette.includes('--palette-dialog-hint'));
  const navigation = page.getByRole('button', { name: 'Design navigation' });
  if (await navigation.isVisible()) await navigation.click();
  await page.locator('nav a[href="#button"]').click();
  await page.waitForURL('**#button');
  assert.equal(await page.locator('header').first().evaluate(header => header.getBoundingClientRect().top), 0,
    'Section links must keep the navigation and theme picker in view');
  // A loading row that is taller than a session moves the list when the sessions arrive.
  const rowHeight = (component, selector) => page.locator(`[data-component="${component}"] ${selector}`).first().evaluate(row => row.offsetHeight);
  assert.equal(await rowHeight('NavigatorSkeleton', '[data-skeleton-row]'), await rowHeight('SessionRow', '[data-session-row]'), 'A loading row and a session row have one height');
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
  if (await navigation.isVisible()) await page.locator('header').first().getByRole('button', { name: 'Search', exact: true }).click();
  await page.getByRole('searchbox', { name: 'Search docs, SDK and design' }).fill('Tooltip');
  await page.locator('nav').getByRole('link', { name: 'Tooltip', exact: true }).click();
  await page.waitForURL('**#tooltip');
}

if (!only.length) {
  // Both the app and the standalone transcript export ship components.
  const { build } = await import('vite');
  const bundle = await build({
    logLevel: 'error',
    build: { write: false, rolldownOptions: { input: ['index.html', 'transcript-export.html'] } },
  });
  const modules = new Set(bundle.output.flatMap(chunk => Object.keys(chunk.modules ?? {}))
    .map(file => file.replaceAll('\\', '/').match(/\/components\/(\w+)\/\1\.tsx$/)?.[1]).filter(Boolean));
  assert.deepEqual(components.filter(name => !modules.has(name)), [], 'Components absent from the Companion build');
}
const browser = await chromium.launch();
try {
  if (!only.length) for (const options of Object.values(devices)) await checkManual(browser, base, options);
  if (!only.length) for (const options of Object.values(devices)) await checkReferenceSearch(browser, base, options);
  const map = await browser.newPage();
  const sdk = await map.goto(base + 'sdk/');
  assert(sdk?.ok(), 'Open the SDK map on the design origin');
  assert((await sdk.text()).includes('/@vite/client'), 'The SDK uses the shared Vite watcher');
  assert(!(await sdk.text()).includes('CapacitorStorage.'), 'The SDK map must not seed gateway storage');
  assert.equal(await map.locator('#catalog').count(), 1, 'Expected the SDK catalog');
  await map.getByRole('heading', { name: 'Plugin SDK' }).waitFor();
  await map.getByRole('radio', { name: 'Plugin API', checked: true }).waitFor();
  await map.getByRole('heading', { name: 'notice.set(text)' }).waitFor();
  assert.equal(await map.getByRole('link', { name: 'Installation guide' }).getAttribute('href'), '/docs/plugin-packages.html');
  assert.doesNotMatch(await map.locator('main').innerText(), /kanban|contract draft|session tools|language support|--panel/i);
  await map.getByRole('button', { name: /^Mode:/ }).click();
  await map.getByRole('link', { name: /Review permissions/ }).click();
  await map.waitForURL('**#flows/network');
  await map.getByRole('button', { name: /Match action/ }).waitFor();
  await map.setViewportSize({ width: 390, height: 844 });
  await map.getByRole('button', { name: 'Plugin API navigation' }).click();
  // The sticky mode selector must stay below the mobile search overlay.
  await map.locator('header').first().getByRole('button', { name: 'Search', exact: true }).click();
  await map.getByRole('searchbox', { name: 'Search docs, SDK and design' }).click();
  assert.doesNotMatch(await map.locator('nav').innerText(), /\/v1\/|:view-id|SDK methods|Language support/i);
  await map.getByRole('button', { name: 'Plugin API navigation' }).click();
  await map.getByRole('radio', { name: 'HTTP' }).click();
  await map.waitForURL('**#http/index');
  await map.goBack();
  await map.getByRole('button', { name: /Match action/ }).waitFor();
  await map.goForward();
  await map.getByRole('radio', { name: 'HTTP', checked: true }).waitFor();
  await map.close();
  for (const [device, options] of Object.entries(devices)) {
    for (const theme of ['blockether-light', 'blockether-dark']) {
      const page = await browser.newPage({ ...options, reducedMotion: 'reduce' });
      const errors = [];
      page.on('pageerror', error => { console.error(error.message); errors.push(error.message); });
      const response = await page.goto(base + '?theme=' + theme);
      assert(response?.ok(), 'Open the dev server first');
      assert(!(await response.text()).includes('CapacitorStorage.'), 'The catalogue must not seed gateway storage');
      await page.waitForSelector('body[data-design-ready]');
      await loadDesign(page);
      await page.evaluate(() => document.fonts.ready);
      for (const face of ['Hanken Grotesk', 'JetBrains Mono']) {
        assert(await page.evaluate(async family => (await document.fonts.load('14px "' + family + '"')).length > 0, face), face);
      }
      assert.equal(await page.locator('vite-error-overlay').count(), 0, 'Vite reported a build error');
      assert.equal(new URL(page.url()).searchParams.get('theme'), theme, 'Choose a Settings theme preference');
      if (!(await page.locator('header').first().getByRole('button', { name: 'Mode: Auto' }).count())) {
        assert.equal(await page.locator('html').getAttribute('data-theme'), theme);
      }
      // Clicking outside a draft closes it. Measure the open examples before the first interaction.
      if (!only.length) await checkControlHeights(page);
      if (!only.length || only.includes('LevelSlider')) await checkLevelSlider(page);
      await (only.length ? checkSections(page, only) : check(page));
      await checkContrast(page);
      await page.locator('[data-component="CommandSurface"]').getByRole('button', { name: 'Command palette' }).click();
      await checkContrast(page, 'dialog[open]');
      await page.keyboard.press('Escape');
      if (options.hasTouch && theme === 'blockether-light') {
        // These bars take the focus when they open, so their examples start closed.
        for (const name of ['BrowserFind', 'DiffSearch']) await page.locator(`[data-component="${name}"] [data-preview] button`).first().click();
        await checkTouchAreas(page);
      }
      if (only.includes('Button')) await checkIconPickers(page);
      if (only.includes('Item') || only.includes('ItemGroup')) await checkItems(page);
      if (only.includes('Chip')) await checkChip(page);
      assert.deepEqual(errors, []);
      console.log('Checked', device, theme);
      await page.close();
    }
  }
} finally {
  await browser.close();
}
