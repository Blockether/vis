import { globSync, readFileSync } from 'node:fs';
import { expect, it } from 'vitest';
import { iconSize } from './components/ui/classes';

const catalog = readFileSync('src/typography.css', 'utf8');
const sources = globSync(['index.html', 'src/**/*.{ts,tsx,css}'], {
  exclude: ['**/*.test.*', 'src/typography.css'],
}).map((file) => ({ file, source: readFileSync(file, 'utf8') }));

const scale = Array.from(catalog.matchAll(/^\s*--text-([a-z0-9-]+):/gm), ([, name]) => name);
const local = [
  /--text-[\w-]+['"]?\s*:|setProperty\(\s*['"]--text-/,
  /\b(?:fontSize|fontWeight|fontFamily|letterSpacing|lineHeight)\s*=\s*\{\s*['"`\d]/,
  new RegExp(String.raw`(?<![\w-])text-(?:${scale.join('|')}|xs|sm|base|lg|\d*xl)(?![\w-])`),
  /(?<![\w-])(?:text-\[(?!color:)|text-\(length:|font-(?:mono|sans|serif|thin|extralight|light|normal|medium|semibold|bold|extrabold|black)\b|font-[[(]|leading-[\d[(a-z]|tracking-[[(a-z])/,
  /(?:fontSize|fontWeight|fontFamily|letterSpacing|lineHeight)['"]?\s*[:=]\s*['"`\d]/,
  /(?:font-(?:size|weight|family)|line-height|letter-spacing)\s*:(?!\s*var\()|\bfont:\s*\d/,
];

function localType(line: string) {
  return local.find((rule) => rule.test(line));
}

it('loads the type catalog and catches direct sizes even behind variants', () => {
  expect(readFileSync('src/index.css', 'utf8')).toContain("@import './typography.css'");
  expect(scale).toContain('message');
  for (const token of ['sm:text-message', 'text-[length:13px]', 'text-[.8rem]', 'hover:font-[650]',
    'fontWeight={600}', '--text-body: 23px', 'font-thin', 'leading-(--other)', 'el.style.fontSize = "15px"', 'fontWeight: 700']) {
    expect(localType(token), token).toBeDefined();
  }
  for (const token of ['type-message', 'text-message-body', 'text-[color:var(--ink)]', 'fontSize: measured']) {
    expect(localType(token), token).toBeUndefined();
  }
});

it('does not apply default font sizes after resetting the Tailwind scale', () => {
  const rules = catalog.match(/@apply\s+[^;]+/g) ?? [];
  expect(rules.join('\n').match(/(?:\s|:)text-(?:xs|sm|base|lg|\d*xl)\b/g)).toBeNull();
});

it('keeps screen typography in typography.css', () => {
  const violations: string[] = [];
  for (const { file, source } of sources) {
    source.split('\n').forEach((line, index) => {
      if (/^\s*(?:\/\/|\/\*|\*)/.test(line)) return;
      const match = localType(line);
      if (match) violations.push(`${file}:${index + 1} ${line.match(match)?.[0]}`);
    });
  }
  expect(violations).toEqual([]);
});

it('defines every typography role used by the app', () => {
  const roles = new Set(Array.from(catalog.matchAll(/(?:@utility |\.)([\w-]+)/g), (match) => match[1]));
  const missing = new Set<string>();
  const tokens = new Set(scale.map((name) => `--text-${name}`));
  for (const { source } of sources) {
    for (const [token] of source.matchAll(/--text-[\w-]+/g)) {
      if (!tokens.has(token)) missing.add(token);
    }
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

it('keeps icon classes and parent overrides on the shared size scale', () => {
  const allowed = new Set<string>([...Object.values(iconSize), 'size-(--layout-icon)']);
  const violations: string[] = [];
  for (const { file, source } of sources) {
    for (const [part] of source.matchAll(/<(?:\w*Icon|ProviderMark|GitHubMark)\b[^<>]*>|\[&[>_](?:svg|\.fork-mark)\]:size-[\w.[\]-]+/g)) {
      for (const [size] of part.matchAll(/\bsize-(?:\[[^\]]+\]|\([^)]+\)|[\w.]+)/g)) {
        if (!allowed.has(size)) violations.push(`${file} ${size}`);
      }
    }
  }
  expect(violations).toEqual([]);
});

it('keeps Council and speaker labels on the session title scale at every width', () => {
  expect(catalog).toMatch(/@utility type-navigation-copy\s*\{\s*@apply text-body;/);
  expect(catalog).not.toContain('.type-turn-meta.emphasis-strong > span:first-child');
});

it('uses one body scale for the draft, transcript and step status at every width', () => {
  expect(catalog).toMatch(/\.type-request, \.type-answer, \.type-progress, \.type-composer, \.type-transcript,\s+\.type-turn-meta \{ @apply text-body; \}/);
  expect(catalog).toContain('[data-digest-row] :is([data-step-digest], [data-count-pair], .type-tally, time) { @apply text-body; line-height: var(--text-body--line-height); }');
});
