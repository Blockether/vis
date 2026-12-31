import { globSync, readFileSync } from 'node:fs';
import type { ESTree } from 'vite';
import { expect, it } from 'vitest';
import { childNodes, parseModule, walk } from '../scripts/syntax.ts';
import { buttonVariants, edgeIconClass } from '@/components/Button/button-variants';

// Check the actual combinations. Text faces intentionally have different rules.
function boxes(classes: string) {
  return classes.split(/["'`\s]+/).filter((token) => {
    // Strip state prefixes, keeping arbitrary properties such as [padding:4px].
    const utility = token.split(/:(?![^[]*\])/).at(-1)!.replaceAll('!', '');
    if (/^(bg-transparent|rounded-none|p[xysetrbl]?-0|border-0)$/.test(utility)) return false;
    return /^(bg-|rounded(?:-|$)|p[xysetrbl]?-|border(?:$|-\d)|\[(?:padding|background|border-radius):)/.test(utility)
      || /(?:hover|active):scale-/.test(token);
  });
}

it('keeps icon faces bare in every button state and size', () => {
  const cases: Parameters<typeof buttonVariants>[0][] = [];
  for (const variant of ['default', 'outline', 'ghost', 'remove', 'danger', 'overlay'] as const) {
    for (const size of ['icon', 'icon-band', 'icon-roomy'] as const) cases.push({ variant, size });
  }
  for (const size of ['icon', 'sm', 'band', 'band-leading'] as const) cases.push({ variant: 'close', size });
  for (const variant of ['sidebar', 'team-timeline', 'external-link', 'calendar-nav', 'pdf-pager', 'diff-action',
    'composer', 'composer-starting', 'composer-recording', 'composer-send', 'composer-stop'] as const) cases.push({ variant });
  cases.push({ variant: 'band', size: 'icon' });
  const errors = cases.flatMap((props) => boxes(buttonVariants(props)).map((bad) => [props, bad]));
  expect([...errors, ...boxes(edgeIconClass)]).toEqual([]);
});

function localBoxes(file: string, source: string) {
  const declarations = new Map<string, ESTree.Expression>();
  const errors: string[] = [];
  const text = (node?: ESTree.Node | null) => node ? source.slice(node.start, node.end) : undefined;
  function styles(node: ESTree.Node, seen = new Set<string>()): string[] {
    if (node.type === 'Literal') return typeof node.value === 'string' ? boxes(node.value) : [];
    if (node.type === 'TemplateElement') return boxes(node.value.cooked ?? '');
    if (node.type === 'Identifier' && !seen.has(node.name)) {
      seen.add(node.name);
      const value = declarations.get(node.name);
      if (value) return styles(value, seen);
    }
    return childNodes(node).flatMap((child) => styles(child, seen));
  }
  function attribute(element: ESTree.JSXElement, key: string) {
    for (const item of element.openingElement.attributes) {
      if (item.type === 'JSXAttribute' && item.name.name === key) return item.value;
    }
  }
  walk(parseModule(source, file), (node) => {
    if (node.type === 'VariableDeclarator' && node.id.type === 'Identifier' && node.init) {
      declarations.set(node.id.name, node.init);
    }
    if (node.type === 'JSXElement') {
      const name = text(node.openingElement.name)!;
      const content = node.children.filter((child) => child.type !== 'JSXText' || child.raw?.trim());
      const single = content.length === 1 && /^(?:<(?:\w*Icon|svg)\b|\{(?:\w+\.)?(?:icon|mark)\})/.test(text(content[0])!);
      const size = text(attribute(node, 'size'));
      const variant = text(attribute(node, 'variant'));
      const iconSlot = (name === 'Button' && attribute(node, 'copy') && content.length === 0) || (name === 'DropdownMenu' && attribute(node, 'icon'));
      if (iconSlot || (name === 'Button' && /^["'](?:close|sidebar)["']$/.test(variant ?? '')) ||
        (/^(?:Button|ButtonBase|button|a|Toggle)$/.test(name) && (single || /^["']icon/.test(size ?? '')))) {
        const glyph = single && content[0].type === 'JSXElement' && content[0].openingElement.selfClosing ? content[0] : undefined;
        const style = text(attribute(node, 'style')) ?? '';
        const bad = [attribute(node, 'className'), glyph && attribute(glyph, 'className')]
          .flatMap((classes) => classes ? styles(classes) : []);
        if (single && name === 'Button' && (!variant || /^["'](?:default|outline|ghost|remove|danger|overlay|link|meta-picker)["']$/.test(variant))
          && !size?.includes('icon')) bad.push('icon uses a text face');
        if (/\b(?:padding\w*|background\w*|borderRadius)\s*:/.test(style)) bad.push(style);
        if (bad.length) errors.push(`${file}:${source.slice(0, node.start).split('\n').length} ${bad.join(' ')}`);
      }
    }
  });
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

it('spaces a row of icon controls with `icon-row`, so neighbours split the gap', () => {
  const loose = globSync('src/**/*.tsx').filter(file => /(?<![\w-])gap-\(--layout-icon-gap\)/.test(readFileSync(file, 'utf8')));
  expect(loose).toEqual([]);
});

it('uses Button directly for actions that only forward props and render a glyph', () => {
  const wrappers: string[] = [];
  for (const file of globSync('src/**/*.tsx', { exclude: ['**/*.test.*', '**/*.example.*'] })) {
    const source = readFileSync(file, 'utf8');
    if (!source.includes('Button')) continue;
    walk(parseModule(source, file), node => {
      if (node.type !== 'FunctionDeclaration' || !node.body || !node.id?.name.endsWith('Button')) return;
      const body = node.body.body;
      if (body.length !== 1 || body[0].type !== 'ReturnStatement') return;
      const result = body[0].argument;
      const element = result?.type === 'ParenthesizedExpression' ? result.expression : result;
      if (element?.type !== 'JSXElement') return;
      const tag = element.openingElement.name;
      if (tag.type === 'JSXIdentifier' && ['Button', 'LoadMore'].includes(tag.name)) wrappers.push(file + ' ' + node.id.name);
    });
  }
  expect(wrappers).toEqual([]);
});
