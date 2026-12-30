import { expect, it } from 'vitest';
import { properties } from './properties';
import { readFileSync } from 'node:fs';

it('reads each public property once across themes and ignores references and comments', () => {
  expect(properties('/* --vis-demo: initial; */ :root { --vis-one: var(--vis-unused); }',
    ':root { --vis-one: initial; --vis-two: initial; }')).toEqual(['--vis-one', '--vis-two']);
});

it('uses the same names as the plugin SDK', () => {
  const sheets = ['src/tokens.css', 'src/lib/themes.generated.css'].map(path => readFileSync(path, 'utf8'));
  const sdk = readFileSync('../../plugins/sdk/theme.generated.ts', 'utf8');
  expect(properties(...sheets).sort()).toEqual(sdk.match(/--vis-[\w-]+/g));
});
