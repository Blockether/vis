import { globSync, readFileSync } from 'node:fs';
import type { ESTree } from 'vite';
import { expect, it } from 'vitest';
import { appStyles, isOwnSheet } from './test-styles';
import { parseModule, walk } from '../scripts/syntax.ts';

const sources = globSync(['index.html', 'src/**/*.{ts,tsx,css}'], {
  exclude: ['**/*.test.*'],
}).map((file) => ({ file, source: readFileSync(file, 'utf8') }));

it('defines layout values in layout.css or in the sheet of their component', () => {
  expect(readFileSync('src/index.css', 'utf8')).toContain("@import './layout.css'");
  const defined = new Set(Array.from(appStyles.matchAll(/(--layout-[\w-]+):/g), ([, name]) => name));
  const missing = new Set<string>();
  const overrides: string[] = [];
  for (const { file, source } of sources) {
    if (file !== 'src/layout.css' && !isOwnSheet(file) && /--layout-[\w-]+['"]?\s*:|setProperty\(\s*['"]--layout-/.test(source)) {
      overrides.push(file);
    }
    for (const [name] of source.matchAll(/--layout-[\w-]+/g)) {
      if (!defined.has(name)) missing.add(name);
    }
  }
  expect(overrides).toEqual([]);
  expect([...missing]).toEqual([]);
});

it('uses the layout catalog for spacing across Companion', () => {
  const local: string[] = [];
  const spacing = /(?<![\w-])-?(?:[mp][xyltrbse]?|gap(?:-[xy])?|space-[xy])-(?:[1-9]\d*(?:\.\d+)?|0\.\d+|px|\[[^\]]+\]|\(--(?!layout-|text-)[^)]+\))(?![\w-])/;
  const literal = /(?:^|[;{\s'"])(?:(?:margin|padding)(?:-[a-z-]+|[A-Z]\w*)?|(?:row-|column-)?gap|rowGap|columnGap)['"]?\s*:\s*['"]?(?:0\s+)*-?(?:[1-9]|0?\.\d)/;
  const fixed = /(?:\b(?:[mp][xyltrbse]?|gap(?:-[xy])?|space-[xy])-\(|(?:margin|padding|gap)[\w-]*\s*:[^;{}]*?)--layout-fixed-(?:2|4|6|8|12|16)\b/;
  const length = /\b(?:(?:margin|padding)[\w-]*|(?:row-|column-)?gap|rowGap|columnGap)['"]?\s*[:=][^;{}]*?(?<![\w.-])-?(?:[1-9]\d*(?:\.\d+)?|0?\.\d+)(?:px|rem|em|ch|vw|vh)\b/;
  const localVariable = /\b(?:(?:margin|padding)[\w-]*|(?:row-|column-)?gap|rowGap|columnGap)['"]?\s*[:=]\s*['"]?var\(--(?!layout-|text-)[\w-]+\)/;
  for (const sample of ['hover:px-2', 'gap-y-[6px]', 'sm:-mt-1.5', 'p-(--custom)']) {
    expect(sample).toMatch(spacing);
  }
  expect('"paddingLeft": 7').toMatch(literal);
  expect('gap: var(--custom)').toMatch(localVariable);
  expect('gap: var(--layout-sm)').not.toMatch(localVariable);
  for (const sample of ['style.marginLeft = "7px"', 'padding: var(--layout-sm) 2rem;', 'gap: calc(3px + 1em)']) {
    expect(sample).toMatch(length);
  }
  expect('padding: var(--layout-md) 0px;').not.toMatch(length);
  for (const { file, source } of sources) {
    if (file === 'src/layout.css') continue;
    source.split('\n').forEach((line, index) => {
      if (/^\s*(?:\/\/|\/\*|\*)/.test(line) || isOwnSheet(file) && /^\s*--layout-/.test(line)) return;
      // Boot recovery must still render when the stylesheet fails to load.
      const code = file === 'index.html' ? line.replace(/var\(--layout-[\w-]+, \d+px\)/g, '') : line;
      const match = code.match(spacing) ?? code.match(literal) ?? code.match(fixed) ?? code.match(length) ?? code.match(localVariable);
      if (match) local.push(`${file}:${index + 1} ${match[0]}`);
    });
  }
  expect(local).toEqual([]);
});

// Scan class lists and direct styling, including responsive variants and drag previews.
function cornerStyle(line: string) {
  const utility = /(?:^|[\s'"`:=])!?rounded(?=[-\s'"`!;]|$)(?!-(?:[trblse]{1,2}-)?none\b|\s*=)/;
  const radius = /(?:border[\w-]*radius|--radius-[\w-]+)['"]?\s*[:=,]\s*['"]?([^\s;'",}\])]+)/gi;
  const rect = /\br[xy]\s*=\s*["'{](?!0["'}])/;
  for (const value of line.matchAll(radius)) {
    if (!/^0(?:px)?$/.test(value[1])) return value;
  }
  return line.match(utility) ?? line.match(rect);
}

it('keeps the old 32px control height out of rows, fields and toolbars', () => {
  const utility = /\b(?:h|size)-(?:8(?!\.\d)\b|\[(?:32px|2rem)\])/;
  const length = /\b(?:height|minHeight|block-size|layout-field)\s*:\s*['"]?(?:32(?:px)?\b|2rem\b|--spacing\(8\))/;
  const fixed = (line: string) => utility.test(line) || length.test(line);
  for (const sample of ['min-h-8', 'mouse:size-8', 'h-[2rem]', 'min-height: 32px', "minHeight: '32px'", 'height: 32']) {
    expect(fixed(sample), sample).toBe(true);
  }
  // These dimensions belong to media or the empty space between machines.
  const exceptions = new Map([
    ['src/App.tsx', '<BrandLogo '],
    ['src/components/BrandLogo/BrandLogo.example.tsx', '<BrandLogo '],
    ['src/components/CanvasItem/CanvasItem.tsx', 'isVideo ?'],
    ['src/components/ImageViewer/ImageViewer.example.tsx', '<ExpandableImage '],
    ['src/components/MachineSwitcher/MachineSwitcher.tsx', '<div aria-hidden="true" className="h-8"'],
    ['src/scenes/ComposerPayloadShelf/ComposerPayloadShelf.tsx', 'object-cover'],
  ]);
  const failures: string[] = [];
  for (const { file, source } of sources) {
    const exception = exceptions.get(file);
    source.split('\n').forEach((line, index) => {
      if (!fixed(line) || /^\s*(?:\/\/|\/\*|\*)/.test(line)) return;
      if (exception && line.includes(exception)) return;
      failures.push(`${file}:${index + 1}`);
    });
  }
  expect(failures).toEqual([]);
});

it('reserves the same height before and after a session row enters the viewport', () => {
  const list = readFileSync('src/components/SessionRow/SessionRow.tsx', 'utf8');
  expect(list).toContain('session-row-height');
  expect(list).toContain('[contain-intrinsic-height:auto_var(--layout-session-row)]');
});

it('gives every corner a radius role of its component', () => {
  for (const sample of ['"rounded"', 'sm:hover:rounded-full', 'rounded-t-[8px]', 'rounded-[3px]',
    'border-radius: 50%', 'borderStartEndRadius: 4', "node.style.borderRadius = '6px'", '<rect rx={3} />']) {
    expect(cornerStyle(sample), sample).toBeTruthy();
  }
  for (const sample of ['rounded-none', 'rounded-t-none', 'border-radius: 0px !important;', 'backgrounded']) {
    expect(cornerStyle(sample), sample).toBeNull();
  }
  const local: string[] = [];
  for (const { file, source } of sources) {
    const code = source.replace(/\/\*[\s\S]*?\*\//g, (comment) => comment.replace(/[^\n]/g, ''));
    // Only a style sheet can use a corner role. Never allow a literal radius.
    const classic = isOwnSheet(file)
      ? code.replace(/^ {2}border-radius: var\(--[a-z]+-radius(?:, var\(--(?:control|surface)-radius\))?\);$/gm, '')
        .replace(/^ {2}border-(?:start|end)-(?:start|end)-radius: var\(--control-radius\);$/gm, '')
      : code;
    classic.split('\n').forEach((line, index) => {
      if (line.trimStart().startsWith('//')) return;
      // The canvas wire vocabulary includes a user-authored shape called rounded.
      if (file === 'src/lib/canvas-vocabulary.ts' && line.trim() === "| 'rounded'") return;
      if (file === 'src/lib/wire.generated.ts' && line.includes("| 'rounded'")) return;
      const match = cornerStyle(line);
      if (match) local.push(`${file}:${index + 1} ${match[0]}`);
    });
  }
  expect(local).toEqual([]);
});

it('uses shared spacing inside expanded settings', () => {
  const missing: string[] = [];
  for (const { file, source } of sources) {
    const settings = /^src\/(?:scenes\/Settings|components\/(?:Settings\w+|\w*Provider\w*))\//.test(file);
    if (!settings && file !== 'src/scenes/Machines/Machines.tsx') continue;
    // Engine lists can mount directly without a collapse animation.
    const bodies = /<(?:CollapsibleContent\b|SettingsItemList\s+className=)[^>]*>/g;
    for (const [tag] of source.matchAll(bodies)) {
      if (!tag.includes('settings-expanded') || /\bp[ty]-/.test(tag)) missing.push(`${file}: ${tag}`);
    }
  }
  expect(missing).toEqual([]);
  expect(appStyles).toContain('@utility settings-expanded');
});

const lineOf = (source: string, node: ESTree.Node) => source.slice(0, node.start).split('\n').length;
const tagName = (source: string, { openingElement: { name } }: ESTree.JSXElement) => source.slice(name.start, name.end);
/** The source of an attribute's value, with its quotes or braces. */
function attributeText(source: string, tag: ESTree.JSXOpeningElement, key: string) {
  for (const item of tag.attributes) {
    if (item.type === 'JSXAttribute' && item.name.name === key && item.value) return source.slice(item.value.start, item.value.end);
  }
}

// A row that already owns the gutter must not inherit another inset from its wrapper.
function rowInsets(file: string, source: string) {
  const errors: string[] = [];
  const leading = /\bp[xls]?-\(--layout-|\brail-list-row\b/;
  const trailing = /\bp[re]-\(--layout-/;
  const constants = new Map<string, string>();
  const classes = (tag: ESTree.JSXOpeningElement) => (attributeText(source, tag, 'className') ?? '')
    .replace(/\b[A-Z][A-Z_]+\b/g, (name) => constants.get(name) ?? name);
  walk(parseModule(source, file), (node, parent) => {
    if (node.type === 'VariableDeclarator' && node.id.type === 'Identifier' && node.init?.type === 'Literal'
      && typeof node.init.value === 'string') constants.set(node.id.name, node.init.value);
    if (node.type !== 'JSXElement') return;
    const text = source.slice(node.openingElement.start, node.openingElement.end);
    const tag = tagName(source, node);
    const own = classes(node.openingElement);
    const row = /^(SearchInput|Item|DropdownMenuItem)$/.test(tag) || own.includes('rail-list-row');
    const at = () => `${file}:${lineOf(source, node)}`;
    if (row && parent?.type === 'JSXElement') {
      const wrapper = classes(parent.openingElement);
      // A trailing action can own the right edge beside a flexible row.
      const hasAction = parent.children.some((child) => child.start >= node.end && child.type !== 'JSXText'
        && !(child.type === 'JSXExpressionContainer' && child.expression.type === 'JSXEmptyExpression'));
      if (leading.test(wrapper) || (trailing.test(wrapper) && !hasAction)) {
        errors.push(`${at()} ${tag} already has a gutter. Remove the wrapper inset.`);
      }
    }
    if (row && /\bp[xlrse]?-\(--layout-/.test(own)) {
      errors.push(`${at()} ${tag} overrides the shared gutter.`);
    }
    const list = tag === 'ul' && /\b(?:role|aria-label)=/.test(text);
    const option = /\brole=['"]option['"]/.test(text);
    if ((list || option) && /\bpx-\(--layout-(?!gutter\))/.test(own)) {
      errors.push(`${at()} Use the shared gutter for cards or put the inset on clickable rows.`);
    }
  });
  return errors;
}

it('detects doubled gutters even when both elements use layout tokens', () => {
  expect(rowInsets('a.tsx', '<div className="sm:px-(--layout-sm)"><SearchInput /></div>')).toHaveLength(1);
  expect(rowInsets('a.tsx', '<div className="py-(--layout-sm)"><SearchInput /></div>')).toEqual([]);
  expect(rowInsets('a.tsx', '<div className="rail-list-row px-(--layout-lg)" />')).toHaveLength(1);
  expect(rowInsets('a.tsx', '<div className="pr-(--layout-gutter)"><Item /><Button /></div>')).toEqual([]);
  expect(rowInsets('a.tsx', '<div className="pr-(--layout-gutter)"><Item /></div>')).toHaveLength(1);
  expect(rowInsets('a.tsx', '<li role="option" className="px-(--layout-lg)" />')).toHaveLength(1);
});

it('keeps list and search insets consistent across Companion', () => {
  const errors = sources.flatMap(({ file, source }) =>
    file.endsWith('.tsx') && /SearchInput|<Item\b|DropdownMenuItem|rail-list-row|<ul\b|role=['"]option/.test(source)
      ? rowInsets(file, source) : []);
  expect(errors).toEqual([]);
});

// User report: each bar had its own side padding, so icons never stood on one line.
function barInsets(file: string, source: string) {
  const errors: string[] = [];
  walk(parseModule(source, file), (node) => {
    if (node.type !== 'JSXElement' || node.openingElement.selfClosing) return;
    const tag = tagName(source, node);
    const own = attributeText(source, node.openingElement, 'className') ?? '';
    const ruled = /(?<![\w:-])border-[bt](?![\w-])/.test(own) && /\bitems-(?:center|stretch)\b/.test(own) && /\bmin-h-/.test(own);
    if (tag === 'header' || tag === 'footer' || (tag === 'div' && ruled)) {
      // The macOS window controls need their own room. A bare safe area adds no inset of its own.
      const local = own.match(/(?<![\w-])(?<!window-top:|titlebar:)p[xlrse]-\(--layout-(?!(?:gutter|edge|nested|live-inset|safe-left|safe-right)\))[\w-]+\)/);
      if (local) errors.push(`${file}:${lineOf(source, node)} ${local[0]}. Use edge-start and edge-end, or the gutter.`);
    }
  });
  return errors;
}

it('gives every bar the shared edge', () => {
  expect(barInsets('a.tsx', '<header className="flex px-(--layout-lg)"></header>')).toHaveLength(1);
  expect(barInsets('a.tsx', '<div className="flex min-h-9 items-center border-b pr-(--layout-xs)"></div>')).toHaveLength(1);
  expect(barInsets('a.tsx', '<header className="edge-start edge-end window-top:pl-(--layout-sheet)"></header>')).toEqual([]);
  const files = sources.filter(({ file }) => file.endsWith('.tsx') && !/^src\/(?:dev|prototypes)\//.test(file));
  expect(files.flatMap(({ file, source }) => barInsets(file, source)).join('\n')).toBe('');
  // One value: a list row, a dialog band and a pane header start on the same line.
  expect(readFileSync('src/layout.css', 'utf8')).toContain('--layout-gutter: var(--layout-edge);');
});

// User report: a taller phone header must not make the footer rows taller.
it('keeps the header height apart from the footer rows', () => {
  const css = readFileSync('src/layout.css', 'utf8');
  expect(css).toContain('--layout-header: var(--height-lg);');
  expect(css).toContain('--layout-footer-height: var(--height-md);');
  expect(css).toMatch(/@utility footer-row-height \{[^}]*height: calc\(var\(--layout-footer-height\) - var\(--layout-pixel\)\);/);
});

it('lets the active style control corners inside Settings', () => {
  expect(readFileSync('src/components/ScopedSettingsShell/ScopedSettingsShell.css', 'utf8')).not.toMatch(/border-radius\s*:/);
});
