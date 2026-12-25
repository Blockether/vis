import { globSync, readFileSync } from 'node:fs';
import ts from 'typescript';
import { expect, it } from 'vitest';

const sources = globSync(['index.html', 'src/**/*.{ts,tsx,css}'], {
  exclude: ['**/*.test.*'],
}).map((file) => ({ file, source: readFileSync(file, 'utf8') }));

it('defines shared layout values in layout.css', () => {
  expect(readFileSync('src/index.css', 'utf8')).toContain("@import './layout.css'");
  const css = readFileSync('src/layout.css', 'utf8');
  const defined = new Set(Array.from(css.matchAll(/(--layout-[\w-]+):/g), ([, name]) => name));
  const missing = new Set<string>();
  const overrides: string[] = [];
  for (const { file, source } of sources) {
    if (file !== 'src/layout.css' && /--layout-[\w-]+['"]?\s*:|setProperty\(\s*['"]--layout-/.test(source)) {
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
      if (/^\s*(?:\/\/|\/\*|\*)/.test(line)) return;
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

it('keeps corners square across Companion', () => {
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
    code.split('\n').forEach((line, index) => {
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
    const settings = file.startsWith('src/screens/settings/');
    if (!settings && !['src/components/Machines.tsx', 'src/components/ProviderAuth.tsx'].includes(file)) continue;
    // Engine lists can mount directly without a collapse animation.
    const bodies = /<(?:CollapsibleContent\b|SettingsItemList\s+className=)[^>]*>/g;
    for (const [tag] of source.matchAll(bodies)) {
      if (!tag.includes('settings-expanded') || /\bp[ty]-/.test(tag)) missing.push(`${file}: ${tag}`);
    }
  }
  expect(missing).toEqual([]);
  expect(readFileSync('src/layout.css', 'utf8')).toContain('@utility settings-expanded');
});

// A row that already owns the gutter must not inherit another inset from its wrapper.
function rowInsets(file: string, source: string) {
  const tree = ts.createSourceFile(file, source, ts.ScriptTarget.Latest, true);
  const errors: string[] = [];
  const leading = /\bp[xls]?-\(--layout-|\brail-list-row\b/;
  const trailing = /\bp[re]-\(--layout-/;
  const constants = new Map<string, string>();
  type Tag = ts.JsxOpeningElement | ts.JsxSelfClosingElement;
  function classes(tag: Tag) {
    const attr = tag.attributes.properties.find((a) => ts.isJsxAttribute(a) && a.name.getText() === 'className');
    const text = attr && ts.isJsxAttribute(attr) ? attr.initializer?.getText() ?? '' : '';
    return text.replace(/\b[A-Z][A-Z_]+\b/g, (name) => constants.get(name) ?? name);
  }
  function visit(node: ts.Node) {
    if (ts.isVariableDeclaration(node) && node.initializer && ts.isStringLiteral(node.initializer)) {
      constants.set(node.name.getText(), node.initializer.text);
    }
    if (ts.isJsxSelfClosingElement(node) || ts.isJsxOpeningElement(node)) {
      const tag = node.tagName.getText();
      const parent = ts.isJsxOpeningElement(node) ? node.parent.parent : node.parent;
      const own = classes(node);
      const row = /^(SearchInput|SettingsSearch|Item|DropdownMenuItem)$/.test(tag) || own.includes('rail-list-row');
      const line = tree.getLineAndCharacterOfPosition(node.getStart()).line + 1;
      if (row && ts.isJsxElement(parent)) {
        const wrapper = classes(parent.openingElement);
        // A trailing action can own the right edge beside a flexible row.
        const hasAction = parent.children.some((child) =>
          child.pos >= node.end && !ts.isJsxText(child) && !(ts.isJsxExpression(child) && !child.expression));
        if (leading.test(wrapper) || (trailing.test(wrapper) && !hasAction)) {
          errors.push(`${file}:${line} ${tag} already has a gutter. Remove the wrapper inset.`);
        }
      }
      if (row && /\bp[xlrse]?-\(--layout-/.test(own)) {
        errors.push(`${file}:${line} ${tag} overrides the shared gutter.`);
      }
      const list = tag === 'ul' && /\b(?:role|aria-label)=/.test(node.getText());
      const option = /\brole=['"]option['"]/.test(node.attributes.getText());
      if ((list || option) && /\bpx-\(--layout-(?!gutter\))/.test(own)) {
        errors.push(`${file}:${line} Use the shared gutter for cards or put the inset on clickable rows.`);
      }
    }
    ts.forEachChild(node, visit);
  }
  visit(tree);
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
    file.endsWith('.tsx') && /SearchInput|SettingsSearch|<Item\b|DropdownMenuItem|rail-list-row|<ul\b|role=['"]option/.test(source)
      ? rowInsets(file, source) : []);
  expect(errors).toEqual([]);
});

// User report: each bar had its own side padding, so icons never stood on one line.
function barInsets(file: string, source: string) {
  const tree = ts.createSourceFile(file, source, ts.ScriptTarget.Latest, true);
  const errors: string[] = [];
  function visit(node: ts.Node) {
    if (ts.isJsxOpeningElement(node)) {
      const tag = node.tagName.getText();
      const attr = node.attributes.properties.find((a) => ts.isJsxAttribute(a) && a.name.getText() === 'className');
      const own = attr?.getText() ?? '';
      const ruled = /(?<![\w:-])border-[bt](?![\w-])/.test(own) && /\bitems-(?:center|stretch)\b/.test(own) && /\bmin-h-/.test(own);
      if (tag === 'header' || tag === 'footer' || (tag === 'div' && ruled)) {
        // The macOS window controls need their own room. A bare safe area adds no inset of its own.
        const local = own.match(/(?<![\w-])(?<!window-top:|titlebar:)p[xlrse]-\(--layout-(?!(?:gutter|edge|nested|live-inset|safe-left|safe-right)\))[\w-]+\)/);
        const line = tree.getLineAndCharacterOfPosition(node.getStart()).line + 1;
        if (local) errors.push(`${file}:${line} ${local[0]}. Use edge-start and edge-end, or the gutter.`);
      }
    }
    ts.forEachChild(node, visit);
  }
  visit(tree);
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

// User report: on a phone, the header icons and the title stood in a 32px strip.
it('gives a phone header a touch height and leaves the footer rows compact', () => {
  const css = readFileSync('src/layout.css', 'utf8');
  expect(css).toMatch(/--layout-header: --spacing\(11\);\s+@variant mouse \{\s+--layout-header: var\(--layout-field\);/);
  expect(css).toMatch(/@utility footer-row-height \{[^}]*height: calc\(var\(--layout-field\) - var\(--layout-pixel\)\);/);
});
