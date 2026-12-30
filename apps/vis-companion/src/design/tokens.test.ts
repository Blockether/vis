import { expect, it } from 'vitest';
import { properties } from './properties';
import { themeProperties } from '../../../../plugins/sdk/theme.generated';
import { readFileSync } from 'node:fs';

it('reads each public property once across themes and ignores references and comments', () => {
  expect(properties('/* --demo: initial; */ :root { --one: var(--unused); }',
    ':root { --one: initial; --two: initial; }')).toEqual(['--one', '--two']);
});

it('exposes every SDK role with a short CSS name', () => {
  const sheets = ['src/tokens.css', 'src/lib/themes.generated.css'].map(path => readFileSync(path, 'utf8'));
  const names = properties(...sheets);
  expect(names.some(name => name.startsWith('--vis-'))).toBe(false);
  expect(names.sort()).toEqual(themeProperties);
});
