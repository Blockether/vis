import { globSync, readFileSync } from 'node:fs';
import ts from 'typescript';
import { expect, it } from 'vitest';
import { buttonVariants } from './components/ui/button-variants';
import { copyEdgeClass } from './components/ui/copy-button-variants';

// Check the actual combinations. Text faces intentionally have different rules.
function boxes(classes: string) {
  return classes.split(/["'`\s]+/).filter((token) => {
    // Strip state prefixes, keeping arbitrary properties such as [padding:4px].
    const utility = token.split(/:(?![^\[]*\])/).at(-1)!.replaceAll('!', '');
    if (/^(bg-transparent|rounded-none|p[xysetrbl]?-0|border-0)$/.test(utility)) return false;
    return /^(bg-|rounded(?:-|$)|p[xysetrbl]?-|border(?:$|-\d)|\[(?:padding|background|border-radius):)/.test(utility)
      || /(?:hover|active):scale-/.test(token);
  });
}

it('keeps icon faces bare in every button state and size', () => {
  const cases: Parameters<typeof buttonVariants>[0][] = [];
  for (const variant of ['default', 'outline', 'ghost', 'remove', 'destructive', 'overlay'] as const) {
    for (const size of ['icon', 'icon-band', 'icon-roomy'] as const) cases.push({ variant, size });
  }
  for (const size of ['icon', 'sm', 'band', 'band-leading'] as const) cases.push({ variant: 'close', size });
  for (const variant of ['sidebar', 'team-timeline', 'external-link', 'calendar-nav', 'pdf-pager', 'diff-action',
    'composer', 'composer-starting', 'composer-recording', 'composer-send', 'composer-stop'] as const) cases.push({ variant });
  cases.push({ variant: 'band', size: 'icon' });
  const errors = cases.flatMap((props) => boxes(buttonVariants(props)).map((bad) => [props, bad]));
  expect([...errors, ...boxes(copyEdgeClass.join(' '))]).toEqual([]);
});

function localBoxes(file: string, source: string) {
  const tree = ts.createSourceFile(file, source, ts.ScriptTarget.Latest, true, ts.ScriptKind.TSX);
  const declarations = new Map<string, ts.Expression>();
  const errors: string[] = [];
  function styles(node: ts.Node, seen = new Set<string>()): string[] {
    if (ts.isStringLiteralLike(node) || ts.isTemplateLiteralToken(node)) return boxes(node.text);
    if (ts.isIdentifier(node) && !seen.has(node.text)) {
      seen.add(node.text);
      const value = declarations.get(node.text);
      if (value) return styles(value, seen);
    }
    return node.getChildren(tree).flatMap((child) => styles(child, seen));
  }
  function visit(node: ts.Node) {
    if (ts.isVariableDeclaration(node) && ts.isIdentifier(node.name) && node.initializer) {
      declarations.set(node.name.text, node.initializer);
    }
    if (ts.isJsxElement(node) || ts.isJsxSelfClosingElement(node)) {
      const tag = ts.isJsxElement(node) ? node.openingElement : node;
      const name = tag.tagName.getText(tree);
      const attr = (key: string) => tag.attributes.properties.find(
        (p): p is ts.JsxAttribute => ts.isJsxAttribute(p) && p.name.getText(tree) === key,
      )?.initializer;
      const content = ts.isJsxElement(node) ? node.children.filter((c) => !ts.isJsxText(c) || c.text.trim()) : [];
      const single = content.length === 1 && /^(?:<(?:\w*Icon|svg)\b|\{(?:\w+\.)?(?:icon|mark)\})/.test(content[0].getText(tree));
      const size = attr('size')?.getText(tree);
      const variant = attr('variant')?.getText(tree);
      const iconSlot = (name === 'CopyButton' && content.length === 0) || (name === 'DropdownMenu' && attr('icon'));
      if (iconSlot || /^(?:CloseButton|SidebarToggle|IconButton)$/.test(name) ||
        (/^(?:Button|ButtonBase|button|a|Toggle)$/.test(name) && (single || /^["']icon/.test(size ?? '')))) {
        const classes = attr('className');
        const style = attr('style')?.getText(tree) ?? '';
        const bad = classes ? styles(classes) : [];
        if (single && ts.isJsxSelfClosingElement(content[0])) {
          const glyph = content[0].attributes.properties.find((p) => ts.isJsxAttribute(p) && p.name.getText(tree) === 'className');
          if (glyph && ts.isJsxAttribute(glyph) && glyph.initializer) bad.push(...styles(glyph.initializer));
        }
        if (single && name === 'Button' && (!variant || /^["'](?:default|outline|ghost|remove|destructive|overlay|link|meta-picker)["']$/.test(variant))
          && !size?.includes('icon')) bad.push('icon uses a text face');
        if (/\b(?:padding\w*|background\w*|borderRadius)\s*:/.test(style)) bad.push(style);
        if (bad.length) errors.push(`${file}:${tree.getLineAndCharacterOfPosition(node.getStart()).line + 1} ${bad.join(' ')}`);
      }
    }
    ts.forEachChild(node, visit);
  }
  visit(tree);
  return errors;
}

it('rejects local icon boxes across Companion, including multiline JSX and named styles', () => {
  expect(localBoxes('example.tsx', `const look = 'hover:bg-hover rounded-md';
    <Button size="icon" className={cn(look, 'sm:px-(--layout-xs)')}>
      <PlusIcon />
    </Button>`)).toEqual(['example.tsx:2 hover:bg-hover rounded-md sm:px-(--layout-xs)']);
  expect(boxes('focus:bg-accent active:rounded-full [padding:4px] p-0 rounded-none bg-transparent')).toEqual([
    'focus:bg-accent', 'active:rounded-full', '[padding:4px]',
  ]);
  const errors = globSync('src/**/*.tsx', { exclude: ['**/*.test.*'] })
    .flatMap((file) => localBoxes(file, readFileSync(file, 'utf8')));
  expect(errors).toEqual([]);
});

it('does not paint icon controls through CSS selectors', () => {
  const errors: string[] = [];
  for (const file of globSync('src/**/*.css')) {
    const css = readFileSync(file, 'utf8').replace(/\/\*[\s\S]*?\*\//g, '');
    for (const [, selector, body] of css.matchAll(/([^{}]+)\{([^{}]*)\}/g)) {
      if (selector.includes(':not(.icon-control)')) continue;
      if (!/\.(?:icon-control|diff-add-comment)\b|\[data-diff-band\].*button\[aria-haspopup|\.(?:pane-header|diff-layout|diff-toolbar) button(?!\.)/.test(selector)) continue;
      if (/(?:background(?:-color)?|border-radius|padding[\w-]*)\s*:\s*(?!\s*(?:transparent|0)\s*;)/.test(body)) errors.push(file + ' ' + selector.trim());
    }
  }
  expect(errors).toEqual([]);
});
