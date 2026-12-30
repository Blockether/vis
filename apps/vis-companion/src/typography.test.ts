import { globSync, readFileSync } from 'node:fs';
import { expect, it } from 'vitest';
import { appStyles, isOwnSheet, ownSheets } from './test-styles';

const catalog = readFileSync('src/typography.css', 'utf8');
const sources = globSync(['index.html', 'src/**/*.{ts,tsx,css}'], {
  exclude: ['**/*.test.*', 'src/typography.css'],
}).map((file) => ({ file, source: readFileSync(file, 'utf8') }));

const scale = Array.from(catalog.matchAll(/^\s*--text-scale-([a-z0-9-]+):/gm), ([, name]) => name);
const local = [
  /--text-scale-[\w-]+['"]?\s*:|setProperty\(\s*['"]--text-scale-/,
  /\b(?:fontSize|fontWeight|fontFamily|letterSpacing|lineHeight)\s*=\s*\{\s*['"`\d]/,
  new RegExp(String.raw`(?<![\w-])text-(?:scale-)?(?:${scale.join('|')}|xs|sm|base|lg|\d*xl)(?![\w-])`),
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
  for (const token of ['sm:text-scale-message', 'text-[length:13px]', 'text-[.8rem]', 'hover:font-[650]',
    'fontWeight={600}', '--text-scale-body: 23px', 'font-thin', 'leading-(--other)', 'el.style.fontSize = "15px"', 'fontWeight: 700']) {
    expect(localType(token), token).toBeDefined();
  }
  for (const token of ['type-message', 'text-message-body', 'text-[color:var(--ink)]', 'fontSize: measured']) {
    expect(localType(token), token).toBeUndefined();
  }
});

it('does not apply default font sizes after resetting the Tailwind scale', () => {
  const rules = appStyles.match(/@apply\s+[^;]+/g) ?? [];
  expect(rules.join('\n').match(/(?:\s|:)text-(?:xs|sm|base|lg|\d*xl)\b/g)).toBeNull();
});

// A component binds its own text to the steps of the scale. Only typography.css sets the steps.
it('keeps screen typography in the style sheets', () => {
  const violations: string[] = [];
  for (const { file, source } of sources) {
    if (isOwnSheet(file)) continue;
    source.split('\n').forEach((line, index) => {
      if (/^\s*(?:\/\/|\/\*|\*)/.test(line)) return;
      const match = localType(line);
      if (match) violations.push(`${file}:${index + 1} ${line.match(match)?.[0]}`);
    });
  }
  expect(violations).toEqual([]);
});

it('defines every typography role used by the app', () => {
  const roles = new Set(Array.from(appStyles.matchAll(/(?:@utility |\.)([\w-]+)/g), (match) => match[1]));
  const missing = new Set<string>();
  const tokens = new Set(scale.map((name) => `--text-scale-${name}`));
  for (const { source } of sources) {
    for (const [token] of source.matchAll(/--text-scale-[\w-]+/g)) {
      if (!tokens.has(token)) missing.add(token);
    }
    for (const [name] of source.matchAll(/(?<![\w-])(?:type|spacing|face|emphasis|slant|rhythm|casing|figures)-[a-z-]+/g)) {
      if (!roles.has(name)) missing.add(name);
    }
  }
  expect([...missing]).toEqual([]);
});

// User report: the steps, their tabs and Activity each had another size than the reply.
it('reads the whole transcript at one size', () => {
  const column = /\.transcript-column\s*\{([^}]*\{[^}]*\}[^}]*)\}/.exec(ownSheets.get('src/components/ConversationTranscript/ConversationTranscript.css')!)?.[1] ?? '';
  for (const name of ['chip', 'meta']) {
    expect(column).toContain(`--text-scale-${name}: var(--text-scale-ui);`);
    expect(column).toContain(`--text-scale-${name}--line-height: var(--text-scale-ui--line-height);`);
  }
  // User report: on a phone the steps, times and footers were a little too large.
  expect(column).toMatch(/@variant sm \{\s*--text-scale-ui: var\(--text-scale-body\);/);
  expect(appStyles).toMatch(/\.type-turn-meta\s*\{ @apply text-scale-ui sm:text-scale-body; \}/);
});

it('keeps label weight stable when controls change state', () => {
  const violations: string[] = [];
  const variant = /:emphasis-|\[aria-pressed[^\]]*\]\s*\{[^}]*font-weight/;
  const conditional = /\b(?:(?:is)?(?:open|previewed|selected|chosen|on|here|active|pressed|focused|hovered)|current|index === (?:selectedAt|at))\b[^?\n]*\s*(?:\?|&&)\s*['"][^'"\n]*\bemphasis-/i;
  for (const { file, source } of sources) {
    // Settings navigation marks the current page with weight instead of a fill.
    const controls = file === 'src/scenes/Settings/SettingsScreen.tsx'
      ? source.replace('aria-[current=page]:emphasis-strong', '')
      : source;
    if (variant.test(controls) || conditional.test(controls)) violations.push(file);
  }
  expect(violations).toEqual([]);
});

it('keeps Council and speaker labels on the session title scale at every width', () => {
  expect(appStyles).toMatch(/@utility type-navigation-copy\s*\{\s*@apply text-scale-body;/);
  expect(appStyles).not.toContain('.type-turn-meta.emphasis-strong > span:first-child');
});
