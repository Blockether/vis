// Export a specimen from the local design system. No gateway or live session.
import assert from 'node:assert/strict';
import { mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname } from 'node:path';
import { parseArgs } from 'node:util';
import { chromium } from 'playwright';

const origin = 'http://127.0.0.1:15274';

export async function openDesign(page, { scene, fixture, state, theme }) {
  assert(!(scene && fixture), 'Choose one scene or fixture');
  assert(!state || scene || fixture, 'A state needs a scene or fixture');
  const url = new URL(origin);
  if (theme) url.searchParams.set('theme', theme);
  if (scene) url.searchParams.set('scene', scene);
  if (scene && state) url.searchParams.set('state', state);
  await page.goto(url.href);
  if (!scene) await page.waitForSelector('body[data-design-ready]');
  if (fixture) {
    // Keep measurement fixtures out of the catalogue and use its compiled stylesheet.
    await page.evaluate(async ({ fixture, state }) => {
      const { fixtures } = await import('/src/dev/scenes/layout-fixtures.ts');
      const { showScene } = await import('/src/dev/scenes/scene.ts');
      if (!Object.hasOwn(fixtures, fixture)) throw Error('Unknown fixture ' + fixture);
      const view = fixtures[fixture];
      if (state && !view.states.includes(state)) throw Error('Unknown state ' + state);
      const host = document.createElement('div');
      host.id = 'root';
      document.body.replaceChildren(host);
      await showScene(view, host, state);
    }, { fixture, state });
  }
  if (scene || fixture) await page.waitForSelector('body[data-scene-ready]');
  await page.evaluate(() => document.fonts.ready);
}

const readFontFile = file => readFileSync(new URL('../node_modules/@fontsource-variable/' + file, import.meta.url));

/** Ship the actual cascade once, including the responsive rules and local Latin faces. */
export async function designStyles(page) {
  assert.equal(new URL(page.url()).origin, origin);
  const { css, rem, theme, style } = await page.evaluate(() => {
    const root = document.documentElement;
    return {
      css: Array.from(document.styleSheets, sheet => Array.from(sheet.cssRules, r => r.cssText).join('\n')).join('\n'),
      rem: parseFloat(getComputedStyle(root).fontSize),
      theme: root.dataset.theme,
      style: root.dataset.style,
    };
  });
  // Browsers resolve property registrations and font faces at document level.
  const global = [];
  const licenses = new Set();
  const rules = css.replace(/@property [^{]+\{[^}]*\}/g, rule => {
    global.push(rule);
    return '';
  }).replace(/@font-face\s*\{[^}]*\}/g, rule => {
    const file = rule.match(/\/node_modules\/@fontsource-variable\/(([\w-]+)\/files\/[\w-]+-latin(?:-ext)?-wght-\w+\.woff2)/);
    if (file) {
      const [, path, family] = file;
      licenses.add(readFontFile(family + '/LICENSE').toString());
      global.push(rule.replace(file[0], 'data:font/woff2;base64,' + readFontFile(path).toString('base64')));
    }
    return '';
  })
    // A shadow tree has its own cascade but shares the embedding document's rem.
    .replaceAll(':root', '[data-vis-root]')
    .replace(/(\d*\.?\d+)rem\b/g, (_, n) => Number(n) * rem + 'px')
    .replaceAll(String.raw`\"`, String.raw`\22 `);
  assert(licenses.size && !/url\((?!["']?data:)/i.test(rules), 'Unresolved design assets');
  return { rules, global: '/*' + [...licenses].join('\n') + '*/\n' + global.join('\n'), theme, style, rem };
}

/** Keep real DOM, including SVGs and the attributes used by component styles. */
export async function designMarkup(locator) {
  assert.equal(new URL(locator.page().url()).origin, origin);
  return locator.evaluate(view => {
    const copy = view.cloneNode(true);
    for (const node of [copy, ...copy.querySelectorAll('*')]) {
      if (node.matches('script, iframe, object, embed, link, style, base, meta, form, canvas, video, audio'))
        throw Error('Unsupported design element ' + node.localName);
      for (const { name, value } of [...node.attributes]) {
        if (/^on/i.test(name) || /^(href|xlink:href|srcset|formaction|autofocus)$/i.test(name)) node.removeAttribute(name);
        if (name === 'src' && !value.startsWith('data:')) throw Error('External image in specimen');
      }
    }
    return copy.outerHTML;
  });
}

// This function also runs inside the exported fragment.
export function mount(host, template) {
  const shadow = host.attachShadow({ mode: 'open' });
  const root = document.createElement('html');
  root.dataset.visRoot = '';
  root.dataset.theme = template.dataset.theme;
  root.dataset.style = template.dataset.style;
  root.lang = 'en';
  root.style.fontSize = template.dataset.rem + 'px';
  const body = document.createElement('body');
  const content = template.content.cloneNode(true);
  shadow.append(content.querySelector('style'), root);
  root.append(body);
  body.append(content);
  const changes = host.querySelector('template');
  if (changes) shadow.append(changes.content.cloneNode(true));
  return shadow;
}

/** Reuse the same sheet for multiple copies. A plain export is a static reference. */
export function designTemplate({ rules, global, theme, style, rem }, markup) {
  assert(!/<\/style/i.test(rules + global));
  return `<style>${global}</style>
<template data-theme="${theme}" data-style="${style}" data-rem="${rem}">
<style>${rules}
html, body { height: auto; overflow: visible; }
</style>${markup}</template>`;
}

/** Only the comparison rules differ. The first copy always keeps the original styles. */
export function designCopies(variants) {
  const specimen = '<div data-specimen></div>';
  if (!variants.length) return specimen;
  const names = new Set(['Vis']);
  const copies = variants.map(({ name, css }) => {
    assert(name && !names.has(name) && !/[<>"&]/.test(name), 'Choose a unique variant name');
    names.add(name);
    assert(!/<\/style|@import|url\(/i.test(css), 'Use local CSS declarations only');
    return `<section data-variant="${name}" hidden><div data-specimen><template><style>${css}</style></template></div></section>`;
  });
  return `<div class="viz-carousel viz-dotted-background" aria-label="Vis">
<section data-variant="Vis">${specimen}</section>
${copies.join('\n')}
</div>`;
}

export async function designFragment(locator, variants = []) {
  const styles = await designStyles(locator.page());
  const markup = await designMarkup(locator);
  // A transparent specimen shows the surface of its nearest painted ancestor.
  const surface = await locator.evaluate(view => {
    for (let parent = view.parentElement; parent && parent !== document.body; parent = parent.parentElement) {
      const { backgroundColor } = getComputedStyle(parent);
      if (backgroundColor !== 'rgba(0, 0, 0, 0)') return backgroundColor;
    }
  });
  if (surface) styles.rules += `\nbody { background-color: ${surface}; }`;
  const fragment = `<div id="vis-design-fragment">
${designTemplate(styles, markup)}
${designCopies(variants)}
</div>
<script>
(() => {
  const root = document.getElementById('vis-design-fragment');
  const mount = ${mount};
  for (const host of root.querySelectorAll('[data-specimen]')) mount(host, root.querySelector('template'));
})();
</script>`;
  assert(Buffer.byteLength(fragment) < 1_000_000, 'Choose a smaller specimen');
  return fragment;
}

if (import.meta.main) {
  const { values } = parseArgs({ options: {
    scene: { type: 'string' }, fixture: { type: 'string' }, state: { type: 'string' },
    theme: { type: 'string' }, selector: { type: 'string' }, out: { type: 'string' },
    variant: { type: 'string', multiple: true },
  } });
  assert(values.out && values.selector, 'Pass --selector and --out');
  const variants = values.variant?.map(spec => {
    const split = spec.indexOf('=');
    assert(split > 0, 'Use --variant "Label=path.css"');
    return { name: spec.slice(0, split), css: readFileSync(spec.slice(split + 1), 'utf8') };
  });
  const browser = await chromium.launch();
  try {
    const page = await browser.newPage({ reducedMotion: 'reduce' });
    await openDesign(page, values);
    const fragment = await designFragment(page.locator(values.selector), variants);
    mkdirSync(dirname(values.out), { recursive: true });
    writeFileSync(values.out, fragment);
  } finally {
    await browser.close();
  }
}
