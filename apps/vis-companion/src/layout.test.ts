import { globSync, readFileSync } from 'node:fs';
import { expect, it } from 'vitest';

const sources = globSync(['index.html', 'src/**/*.{ts,tsx,css}'], {
  exclude: ['**/*.test.*', 'src/dev/story-data.ts'],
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
  const literal = /(?:^|[;{\s])(?:(?:margin|padding)(?:-[a-z-]+|[A-Z]\w*)?|(?:row-|column-)?gap|rowGap|columnGap)\s*:\s*['"]?(?:0\s+)*-?(?:[1-9]|0?\.\d)/;
  for (const { file, source } of sources) {
    if (file === 'src/layout.css') continue;
    source.split('\n').forEach((line, index) => {
      if (/^\s*(?:\/\/|\/\*|\*)/.test(line)) return;
      const match = line.match(spacing) ?? line.match(literal);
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
