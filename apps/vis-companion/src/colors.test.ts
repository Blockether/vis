import { globSync, readFileSync } from 'node:fs';
import { expect, it } from 'vitest';
import { isOwnSheet } from './test-styles';

const read = (file: string) => readFileSync(file, 'utf8');
const catalog = read('src/colors.css');
const sources = globSync(['src/**/*.{ts,tsx,css}'], {
  exclude: ['**/*.test.*', 'src/colors.css', 'src/lib/themes.generated.css'],
});

// Tailwind shares these prefixes with alignment, border geometry and gradients.
const nonColour = /^(?:transparent|current|inherit|black|none|balance|center|left|right|justify|pretty|wrap|ellipsis|clip-padding|linear-to-[lr]|gradient-to-[lr]|collapse|separate|solid|dashed|dotted|inset|offset(?:-\d*)?|[tblrxy](?:-\d+)?|width|linecap|linejoin|dasharray|dashoffset|spacing-0|color|transform)$/;

it('defines every colour role used by screens and controls', () => {
  const roles = new Set(Array.from((catalog + read('src/lib/themes.generated.css')).matchAll(/--color-([\w-]+):/g), match => match[1]));
  const missing = new Set<string>();
  for (const file of sources) {
    const source = read(file);
    if (/--color-[\w-]+\s*:/.test(source)) missing.add(file + ' overrides colour roles');
    for (const [, role] of source.matchAll(/var\(--color-([\w-]+)/g)) {
      if (!roles.has(role)) missing.add(file + ' ' + role);
    }
    if (!/\.[jt]sx?$/.test(file)) continue;
    const classes = source.replace(/\/\*[\s\S]*?\*\/|^\s*\/\/.*$/gm, '');
    for (const [, role] of classes.matchAll(/(?<![\w/[-])(?:bg|text|border|decoration|ring|outline|fill|stroke|caret|accent|placeholder)-([a-z][\w-]*)(?![\w:-]|=)/g)) {
      if (!roles.has(role) && !nonColour.test(role)) missing.add(role);
    }
  }
  expect([...missing].sort()).toEqual([]);
});

it('keeps literal interface colours out of components and screens', () => {
  const local: string[] = [];
  for (const file of sources) {
    if (!file.endsWith('.css') && !/^src\/(components|scenes)\//.test(file)) continue;
    const source = read(file).replace(/\/\*[\s\S]*?\*\//g, '');
    for (const line of source.split('\n')) {
      // A component can name a fixed colour in a variable of its own sheet. A user can then replace it.
      if (line.trimStart().startsWith('//') || isOwnSheet(file) && /^\s*--[\w-]+:/.test(line)) continue;
      const literal = line.match(/#[\da-f]{3,8}\b|\b(?:rgb|hsl)a?\(\s*\d/i);
      if (literal) local.push(file + ' ' + literal[0]);
    }
  }
  expect(local).toEqual([]);
});
