import { globSync, readFileSync } from 'node:fs';
import { expect, it } from 'vitest';

const sources = globSync(['src/**/*.{ts,tsx,css}'], {
  exclude: ['**/*.test.*', 'src/prototypes/**', 'src/look/**', 'src/dev/story-data.ts'],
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

it('uses shared gutters for responsive edges and settings rows', () => {
  const local: string[] = [];
  for (const { file, source } of sources) {
    const settings = file.startsWith('src/screens/settings/') || file === 'src/screens/SettingsScreen.tsx';
    source.split('\n').forEach((line, index) => {
      if (/^\s*(?:\/\/|\/\*|\*)/.test(line)) return;
      const responsive = /(?<![\w-])([mp][xlr]?)-3\b.*\bsm:\1-4\b/;
      const fixed = /(?<![\w-])[mp][xlr]?-[34]\b/;
      if (responsive.test(line) || (settings && fixed.test(line))) local.push(`${file}:${index + 1}`);
    });
  }
  expect(local).toEqual([]);
});
