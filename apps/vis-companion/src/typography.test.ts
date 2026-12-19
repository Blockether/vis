import { globSync, readFileSync } from 'node:fs';
import { expect, it } from 'vitest';

const catalog = readFileSync('src/typography.css', 'utf8');
const sources = globSync(['index.html', 'src/**/*.{ts,tsx,css}'], {
  // Story data includes sample HTML files shown in the document viewer.
  exclude: ['**/*.test.*', 'src/typography.css', 'src/dev/story-data.ts'],
}).map((file) => ({ file, source: readFileSync(file, 'utf8') }));

it('keeps screen typography in typography.css', () => {
  const local = [
    /(?<![\w-])text-(?:chip|meta|ui|body|title|subhead|head|display|xs|sm|base|lg|\d*xl)(?![\w-])/,
    /(?<![\w-])(?:text-\[\d|font-(?:mono|sans|serif|light|normal|medium|semibold|bold|extrabold|black)\b|leading-[\d\[a-z]|tracking-[\[a-z])/,
    /(?:fontSize|fontWeight|fontFamily|letterSpacing|lineHeight)\s*:\s*['"\d]/,
    /(?:font-(?:size|weight|family)|line-height|letter-spacing)\s*:(?!\s*var\()|\bfont:\s*\d/,
  ];
  const violations: string[] = [];
  for (const { file, source } of sources) {
    source.split('\n').forEach((line, index) => {
      if (/^\s*(?:\/\/|\/\*|\*)/.test(line)) return;
      const match = local.find((rule) => rule.test(line));
      if (match) violations.push(`${file}:${index + 1} ${line.match(match)?.[0]}`);
    });
  }
  expect(violations).toEqual([]);
});

it('defines every typography role used by the app', () => {
  const roles = new Set(Array.from(catalog.matchAll(/(?:@utility |\.)([\w-]+)/g), (match) => match[1]));
  const missing = new Set<string>();
  for (const { source } of sources) {
    for (const [name] of source.matchAll(/(?<![\w-])(?:type|spacing|face|emphasis|slant|rhythm|casing|figures)-[a-z-]+/g)) {
      if (!roles.has(name)) missing.add(name);
    }
  }
  expect([...missing]).toEqual([]);
});

it('keeps inline Markdown code on the surrounding face and scale', () => {
  expect(catalog).toMatch(/code\.bg-result-path:not\(pre code\)\s*\{\s*font: inherit;/);
  expect(catalog).not.toContain('code.bg-result-path { font-size:');
  expect(catalog).toContain('pre, code, kbd, samp, .face-code { font-family: var(--font-mono); }');
});

it('keeps label weight stable when controls change state', () => {
  const violations: string[] = [];
  const variant = /:emphasis-|\[aria-pressed[^\]]*\]\s*\{[^}]*font-weight/;
  const conditional = /\b(?:(?:is)?(?:open|previewed|selected|chosen|on|here|active|pressed|focused|hovered)|current|index === (?:selectedAt|at))\b[^?\n]*\s*(?:\?|&&)\s*['"][^'"\n]*\bemphasis-/i;
  for (const { file, source } of sources) {
    if (variant.test(source) || conditional.test(source)) violations.push(file);
  }
  expect(violations).toEqual([]);
});
