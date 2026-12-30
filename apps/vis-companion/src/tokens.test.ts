import { globSync, readFileSync } from 'node:fs';
import path from 'node:path';
import { expect, it } from 'vitest';
import { buttonVariants } from '@/components/Button/button-variants';
import { iconControlClass, iconSize } from '@/lib/ui/classes';
import { declarations, properties, settings } from './design/properties';
import { sharedBindings } from './design/theme-bindings';
import { componentRoles, role } from './design/tokens';
import { THEMES } from './lib/themes.generated';
import { appStyles, isOwnSheet, ownSheets } from './test-styles';

const tokens = readFileSync('src/tokens.css', 'utf8');
const palettes = readFileSync('src/lib/themes.generated.css', 'utf8');
const names = (css: string) => new Set(properties(css));
const own = [...ownSheets.values()];
/** The public defaults of the app: the shared scales and what each component adds. */
const publicDefaults = [tokens, ...own].flatMap(settings).filter(({ rule }) => rule === ':root');
const sources = globSync(['index.html', 'src/**/*.{ts,tsx,css}'], { exclude: ['**/*.test.*', '**/*.example.tsx'] })
  .map((file) => ({ file: file.replaceAll('\\', '/'), source: readFileSync(file, 'utf8') }));
const values = (css: string) =>
  new Map(Array.from(css.matchAll(/(--[\w-]+): --spacing\(([\d.]+)\);/g), ([, name, value]) => [name, Number(value)]));
const [common, modern] = tokens.split(":root[data-style='modern']");
const [touch, , mouse] = common.split(':root {')[1].split(/@variant (?:pointer-fine|mouse) \{/).map(values);

it('sets each public variable in one style sheet and uses each one', () => {
  const homes = [tokens, palettes, ...own].map(names);
  const known = new Set(homes.flatMap((home) => [...home]));
  expect([...known].filter((name) => homes.filter((home) => home.has(name)).length > 1)).toEqual([]);
  const used = new Set<string>();
  const declared = new Set<string>();
  const references = new Map<string, string>();
  const wrong: string[] = [];
  for (const { file, source } of sources) {
    const sheet = file === 'src/tokens.css' || file === 'src/lib/themes.generated.css' || isOwnSheet(file);
    for (const [, declaration, setter] of source.matchAll(/(--[\w-]+)['"]?\s*:|setProperty\(\s*['"](--[\w-]+)/g)) {
      const name = declaration ?? setter;
      declared.add(name);
      if (!sheet && known.has(name)) wrong.push(file + ' sets ' + name);
    }
    for (const [, name] of source.matchAll(/(?:var|[\w]+-)\((--[a-z][\w-]*)\)/g)) references.set(name, file);
    for (const [, name] of source.matchAll(sheet ? /(--[\w-]+)(?![\w-]|\s*:)/g : /(--[\w-]+)/g)) used.add(name);
  }
  for (const [name, file] of references) {
    if (!declared.has(name)) wrong.push(file + ' references an undeclared variable ' + name);
  }
  expect(wrong).toEqual([]);
  expect([...known].filter((name) => !used.has(name))).toEqual([]);
});

// A user writes `:root { --switch-radius: 6px }` in a file of their own. A rule outside each layer wins.
it('keeps each public default in the base layer, so a style sheet of a user wins', () => {
  const known = new Set(publicDefaults.map(({ name }) => name));
  const loose = [tokens, ...own].flatMap(declarations)
    .filter(({ name, rule, within }) => known.has(name) && rule.startsWith(':root') && !within.includes('@layer base'));
  expect(loose).toEqual([]);
});

it('maps every text step to a public size and a line height usable in layout', () => {
  const typography = readFileSync('src/typography.css', 'utf8');
  const scale = typography.split('@theme {')[1].split('}')[0];
  const steps = Array.from(scale.matchAll(/--text-scale-([a-z]+):/g), ([, name]) => name);
  expect(steps).toContain('body');
  for (const step of steps) {
    expect(scale).toContain(`--text-scale-${step}: var(--text-${step});`);
    expect(scale).toContain(`--text-scale-${step}--line-height: var(--leading-${step});`);
    for (const role of ['text', 'leading']) {
      const prefix = `--${role}-${step}: `;
      const sizes = tokens.split(prefix).slice(1).map((part) => part.split(';')[0]);
      expect(sizes.length, prefix).toBeGreaterThan(0);
      for (const size of sizes) expect(size, prefix).toMatch(/^[1-9]\d*(?:\.\d+)?(?:px|rem)$/);
    }
  }
});

it('keeps colours in the themes, and the same names in the gateway', () => {
  const colours = names(palettes);
  expect([...colours].filter((name) => !name.startsWith('--palette-'))).toEqual([]);
  expect([...names(tokens)].filter((name) => name.startsWith('--palette-'))).toEqual([]);
  const gateway = readFileSync('../../crates/gateway/vis-gateway-core/src/routes/web.rs', 'utf8');
  const accepted = /const COLORS: &str = "([^"]*)"/.exec(gateway)![1].split(' ');
  expect(accepted.map((name) => `--palette-${name}`).sort()).toEqual([...colours].sort());
});

// User decision: a user changes a few main colours and the rest follows.
it('derives every colour from the main colours of a theme', () => {
  const main = ['bg', 'surface', 'fg', 'primary', 'primary-fg', 'ok', 'err', 'warning', 'link-fg'];
  const blocks = Array.from(palettes.matchAll(/([^{}]*)\{([^{}]*)\}/g), ([, selector, body]) => ({
    selector,
    colours: Array.from(body.matchAll(/--palette-([\w-]+): ([^;]+);/g), ([, name, value]) => ({ name, value })),
  })).filter(({ colours }) => colours.length);
  const [shared, ...themes] = blocks;
  expect(shared.selector).toMatch(/:root,\s*\[data-theme\]\s*$/);
  expect(shared.colours.map(({ name }) => name).filter((name) => main.includes(name))).toEqual([]);
  expect(themes).toHaveLength(THEMES.length);
  for (const { selector, colours } of themes) {
    // A bare `:root` would leak the exceptions of one theme into all of them.
    expect(selector).not.toMatch(/:root\s*,/);
    expect(colours.filter(({ value }) => /^#[\da-f]{6}$/i.test(value)).map(({ name }) => name), selector).toEqual(main);
  }
  const loose = blocks.flatMap(({ selector, colours }) => colours
    .filter(({ name, value }) => !main.includes(name) && !value.includes('var(--palette-'))
    .map(({ name }) => `${selector.trim()} ${name}`));
  expect(loose).toEqual([]);
});

// A link is body text: 4.5:1 on the page of its theme.
it('gives links a readable colour in every theme', () => {
  const light = (hex: string) => {
    const [r, g, b] = [1, 3, 5].map((at) => parseInt(hex.slice(at, at + 2), 16) / 255)
      .map((c) => (c <= 0.04045 ? c / 12.92 : ((c + 0.055) / 1.055) ** 2.4));
    return 0.2126 * r + 0.7152 * g + 0.0722 * b;
  };
  const themes = Array.from(palettes.matchAll(/--palette-bg: (#\w{6});[\s\S]*?--palette-link-fg: (#\w{6});/g));
  expect(themes).toHaveLength(THEMES.length);
  for (const [, page, link] of themes) {
    const [low, high] = [light(page), light(link)].sort((a, b) => a - b);
    expect((high + 0.05) / (low + 0.05), `${link} on ${page}`).toBeGreaterThanOrEqual(4.5);
  }
});

it('uses square defaults and keeps the Modern radii independent of spacing', () => {
  const radii = publicDefaults.filter(({ name }) => name.endsWith('-radius'));
  expect(radii.length).toBeGreaterThan(10);
  for (const { name, value } of radii) {
    expect(value, name).toBe(['--control-radius', '--surface-radius', '--composer-radius'].includes(name)
      ? '0px' : 'initial');
  }
  expect(modern).toContain('--control-radius: 0.5rem;');
  expect(modern).toContain('--surface-radius: 0.75rem;');
});

it('keeps the larger touch defaults and uses pointer-only sizing for list rows', () => {
  // User report: menu rows grew in a narrow window with a mouse. Their size follows the pointer only.
  const pointerOnly = publicDefaults.filter(({ within }) => within.includes('@variant pointer-fine'));
  expect(pointerOnly.map(({ name }) => name)).toEqual(['--height-sm', '--height-md', '--height-lg', '--menu-padding']);
  expect([...mouse.keys()].sort()).toEqual(['--icon-action', '--icon-chip', '--icon-mark', '--icon-row']);
  expect([...names(tokens)].filter(name => name.includes('height') || name === '--touch-target'))
    .toEqual(['--height-sm', '--height-md', '--height-lg']);
  expect(['sm', 'md'].map(size => touch.get('--_desktop-' + size))).toEqual([6, 7]);
  expect(touch.get('--_mobile')).toBe(8);
  for (const [name, value] of mouse) expect(touch.get(name), name).toBeGreaterThanOrEqual(value);
  // User report: the smaller gap of the desktop put the header arrows too close together.
  expect(touch.get('--action-gap')).toBe(3);
  expect(mouse.has('--action-gap')).toBe(false);
});

// An icon names its role. The density of the device sets its size.
const roles = new Set<string>(Object.values(iconSize));
function handSizes(source: string) {
  const lucide = Array.from(source.matchAll(/import \{([^}]*)\} from 'lucide-react'/g), ([, names]) =>
    names.split(',').map((name) => name.trim().split(' as ').at(-1)!).filter((name) => /^[A-Z]\w*$/.test(name))).flat();
  const icon = new RegExp(String.raw`<(?:\w*Icon|ProviderMark|GitHubMark${lucide.map((name) => `|${name}`).join('')})\b[^<>]*>|\[&[>_](?:svg|\.fork-mark)\]:size-[\w.()[\]-]+`, 'g');
  return Array.from(source.matchAll(icon), ([part]) => part.match(/\bsize-(?:\[[^\]]+\]|\([^)]+\)|[\w.]+)/g) ?? [])
    .flat().filter((size) => !roles.has(size));
}

it('catches a hand-written icon size', () => {
  expect(handSizes('<PlusIcon className="size-4" />')).toEqual(['size-4']);
  expect(handSizes("import { Eye } from 'lucide-react'; <Eye className=\"mouse:size-3\" />")).toEqual(['size-3']);
  expect(handSizes('[&_svg]:size-3.5')).toEqual(['size-3.5']);
  expect(handSizes('<PlusIcon className="size-(--icon-row)" />')).toEqual([]);
});

it('sizes each icon of Companion by role', () => {
  expect(sources.filter(({ file }) => !file.startsWith('src/test-data/'))
    .flatMap(({ file, source }) => handSizes(source).map((size) => `${file} ${size}`))).toEqual([]);
});

// User report: the search, header and composer icons had different sizes and gaps.
it('gives the icon controls of every bar one size and one gap', () => {
  expect(iconControlClass).toContain('[&_svg]:size-(--icon-action)');
  for (const variant of ['close', 'composer', 'composer-send', 'sidebar', 'external-link'] as const) {
    expect(buttonVariants({ variant }), variant).toContain('size-(--icon-action)');
  }
  expect(buttonVariants({ variant: 'ghost', size: 'icon' })).toContain('[&_svg]:size-(--icon-action)');
  const css = appStyles;
  expect(css).toContain('--layout-icon-gap: var(--action-gap);');
  // User report: the left icons of the preview bar stood further apart than the right ones.
  const ownGap = css.split('@utility ').slice(1).filter((rule) => rule.includes('--layout-icon-gap:')).map((rule) => rule.split(' ')[0]);
  expect(ownGap).toEqual(['crop-tools']);
});

const slotRoles = new Map([
  ['search-input', 'search'], ['color-picker', 'swatch-picker'],
  ['color-editor', 'swatch-editor'], ['dictate-button', 'dictate'], ['save-indicator', 'save-status'],
]);

// Wrappers keep the slot of the control they render. Check the marker used by their own rule.
const wrapperMarkers = new Map([
  ['level-slider', 'level-slider'], ['dictate-button', 'data-dictate'], ['save-indicator', 'data-save-status'],
  ['setting-info', 'data-setting-info'], ['sheet', 'data-side'],
]);

function checkComponent(name: string, source: string, css = '') {
  const role = slotRoles.get(name) ?? name;
  const marker = wrapperMarkers.get(name);
  if (marker ? !source.includes(marker) : !/(?:data-slot=|['"]data-slot['"]:\s*)['"][\w-]+['"]/.test(source)) {
    return 'missing component marker';
  }
  if (!css.includes('var(--' + role + '-')) return 'missing component variable';
}

// The group of the example says what is a control. Icons only draw.
const controls = new Set(globSync('src/components/*/*.example.tsx')
  .filter((file) => /^export const group = '(?:Controls|Overlays|Feedback|Text)';$/m.test(readFileSync(file, 'utf8')))
  .map((file) => path.basename(file, '.example.tsx')).filter((name) => name !== 'Icons'));
/** The name of a shared control, from the path of its component. */
function control(file: string) {
  const name = file.match(/^src\/components\/(\w+)\/\1\.tsx$/)?.[1];
  return name && controls.has(name) ? name : undefined;
}

it('checks shared bindings and requires a marker and local variables for other controls', () => {
  expect(checkComponent('sample', '<div />')).toBe('missing component marker');
  expect(checkComponent('sample', '<div data-slot="sample" />')).toBe('missing component variable');
  expect(controls.size).toBeGreaterThan(20);
  const wrong = sources.flatMap(({ file, source }) => {
    const name = control(file);
    if (!name) return [];
    if (!componentRoles(name).length) return [file + ' has no public variables'];
    if (sharedBindings.has(name)) return [];
    const fault = checkComponent(role(name), source, ownSheets.get(file.replace(/tsx$/, 'css')));
    return fault ? [file + ' ' + fault] : [];
  });
  expect(wrong).toEqual([]);
});

// Every new dimension either inherits a role, responds to width or has an explicit
// reason to stay fixed. A phone still needs the full touch target of a tablet.
it('accounts for every component size at both phone widths', () => {
  const sizes = (within: string | undefined) => new Map(publicDefaults
    .filter((item) => item.within.find((rule) => rule !== '@layer base') === within).map(({ name, value }) => [name.slice(2), value]));
  const defaults = sizes(undefined);
  const regular = sizes('@media (width < 40rem)');
  const small = sizes('@media (width < 22.5rem)');
  const fixed = new Set([
    'small-action-size',
    'choice-mark-size', 'range-thumb-size', 'range-track-size',
    'avatar-small-size', 'avatar-size', 'avatar-large-size', 'toast-meter-size', 'status-mark-size',
    'focus-width', 'focus-thin-width', 'diff-add-rail-width',
    'selection-edge-width', 'file-bar-edge-width',
  ]);
  const dimensions = [...defaults].filter(([key, value]) => value !== 'initial' &&
    /(?:-(?:height|size|width)$|^icon-(?:action|row|mark|chip)$|^settings-close-icon$|^touch-target$)/.test(key));
  const shared = dimensions.map(([name]) => name).filter((name) => !regular.has(name));
  expect(shared.sort()).toEqual([...fixed].sort());
  for (const name of small.keys()) expect(regular.has(name), name).toBe(true);
  for (const name of ['icon-action', 'icon-row', 'icon-mark', 'icon-chip']) {
    expect(regular.has(name), name).toBe(true);
    expect(small.has(name), name).toBe(true);
  }
  for (const block of [regular, small]) expect(block.has('touch-target')).toBe(false);
});

it('gives every named component a public theme control', () => {
  const slots = new Set(sources.filter(({ file }) => file.endsWith('.tsx'))
    .flatMap(({ source }) => Array.from(source.matchAll(/(?:data-slot=|['"]data-slot['"]:\s*)['"]([a-z-]+)['"]/g), ([, slot]) => slot)));
  // The colours of every slot stand in the layer that a theme can revert.
  const components = own.flatMap((css) => css.split('\n@layer component-colors {').slice(1).map((part) => part.slice(0, part.indexOf('\n}')))).join('\n');
  const styled = new Set(Array.from(components.matchAll(/data-slot="([a-z-]+)"/g), ([, slot]) => slot));
  expect([...slots].filter((slot) => !styled.has(slot))).toEqual([]);
  expect([...styled].filter((slot) => !slots.has(slot))).toEqual([]);
  const bindings = [...components.matchAll(/([^{}]+)\{([^{}]+)\}/g)];
  for (const slot of slots) {
    const role = slotRoles.get(slot) ?? slot;
    expect(bindings.some(([, selector, body]) =>
      selector.includes('data-slot="' + slot + '"') && body.includes('var(--' + role + '-')), slot).toBe(true);
  }
  for (const [, selector, body] of bindings) {
    if (!selector.includes('data-slot=')) continue;
    expect(body, selector).toMatch(/var\(--[\w-]+, (?:var\(--[\w-]+, )?revert-layer\)/);
  }
});

it('gives shared controls, navigation, composer and activity rows a minimum height by role', () => {
  const local = /\bmin-h-(?:[1-9]\d*(?:\.\d+)?|\[\d+(?:px|rem)\])/g;
  const panels = /\/(?:SessionSidebar|MachineSwitcher|NewSessionRow|ProjectsHeader|SectionHeader|SessionRow|SessionSearchDialog|SearchResultRows|SessionsScreen|ProjectBands|SessionProjectGroups|FileFinder|FilePanel|BackgroundTasks|LivePanel)\.tsx$/;
  const conversation = /\/(?:ActivityPanel|DiffBlock|SyntaxCodeBlock|ComposerCard|ComposerResponseControls|DraftEditor|QueuedTurnsTray|SessionFooter)\.tsx$/;
  const ui = sources.filter(({ file }) => control(file) || panels.test(file) || conversation.test(file));
  expect(ui.flatMap(({ file, source }) => [...source.matchAll(local)].map(([value]) => ({ file, value })))).toEqual([]);
});

it('keeps focus, opacity, shadows and transitions on shared roles', () => {
  const local = /(?:focus(?:-visible|-within)?|has-\[:focus-visible\]):(?:ring|outline)-[1-9]\d*\b|\bopacity-(?!100\b)[1-9]\d*\b|\b(?:min-h-13|size-1\.5)\b|(?<![\w-])shadow-\[|\bduration-[1-9]\d*\b/g;
  const violations = [];
  for (const { file, source } of sources) {
    if (!/\.(?:ts|tsx)$/.test(file) || file.startsWith('src/test-data/')) continue;
    for (const [value] of source.matchAll(local)) {
      // Canvas waits for transitionend. A theme can set decorative transitions to zero.
      if (file === 'src/components/LiveCanvas/LiveCanvas.tsx' && value === 'duration-300') continue;
      violations.push({ file, value });
    }
  }
  expect(violations).toEqual([]);
  const css = readFileSync('src/index.css', 'utf8');
  expect(css).not.toMatch(/:disabled\s*\{[^}]*opacity:\s*0?\./);
});

it('keeps the type catalog free of local sizes and tracking', () => {
  const catalog = readFileSync('src/typography.css', 'utf8').split('#vis-boot-recovery')[0];
  expect(catalog.match(/(?:text|leading|tracking)-\[-?[\d.]|(?:font-size|line-height|letter-spacing):\s*\d+px/g)).toBeNull();
});
