import { sharedBindings } from './theme-bindings';
import { expect, it } from 'vitest';
import { properties } from './properties';
import { directoryNames } from './tokens';
import { designMetadata } from '../../scripts/design-metadata';
import { globalProperties, semanticProperties, themeProperties } from '../../../../plugins/sdk/theme.generated';
import { readFileSync } from 'node:fs';

const { componentRoles, source } = designMetadata(process.cwd());

it('reads each public property once across themes and ignores references and comments', () => {
  expect(properties('/* --demo: initial; */ @layer base { :root { --one: var(--unused); } }',
    "@layer base { :root[data-style='modern'] { --one: initial; } } [data-theme='paper'] { --two: initial; }")).toEqual(['--one', '--two']);
});

it('keeps the names that a component sets for itself private', () => {
  expect(properties(`@layer base { :root { --layout-one: 1px; --_two: 1px; @variant sm { --open: 1px; } } [data-slot="x"] { --three: 1px; } }
    :root { --four: 1px; } .box { --five: 1px; }`)).toEqual(['--open']);
});

it('exposes every SDK role with a short CSS name', () => {
  const sheets = ['src/tokens.css', 'src/lib/themes.generated.css'].map(path => readFileSync(path, 'utf8'));
  const names = properties(...sheets);
  expect(names.some(name => name.startsWith('--vis-'))).toBe(false);
  expect(names.sort()).toEqual([...themeProperties].sort());
});

it('shows the shared theme roles that paint a transcript and its loading state', () => {
  expect(componentRoles('ShellView')).toEqual(expect.arrayContaining([
    '--palette-code-result', '--palette-code-error', '--palette-code-fg', '--palette-dialog-hint',
  ]));
  expect(componentRoles('PanelLoading')).toContain('--palette-hover');
  expect(componentRoles('TranscriptDetails')).toContain('--palette-footer-muted');
});

it('resolves every shared binding to public variables from the component, child or caller', () => {
  for (const [name, binding] of sharedBindings) {
    expect(source(name), name).toBeTruthy();
    const shown = componentRoles(name);
    expect(shown.length, name).toBeGreaterThan(0);
    if (binding.kind === 'inherited') expect(shown, name).toEqual(expect.arrayContaining([...binding.variables]));
    if (binding.kind === 'child') {
      expect(source(name)).toContain('@/components/' + binding.component + '/');
      expect(shown, name).toEqual(expect.arrayContaining(componentRoles(binding.component)));
    }
  }
});

it('exports only the six shared spacing steps to plugins', () => {
  expect(themeProperties.filter(name => name.startsWith('--space-')).sort()).toEqual(
    ['xs', 'sm', 'md', 'lg', 'xl', 'xxl'].map(size => '--space-' + size).sort(),
  );
});

it('uses the same disjoint global and semantic layers in the SDK and the gallery', () => {
  const { global, semantic } = directoryNames(' ');
  expect(global).toEqual(globalProperties);
  expect(semantic).toEqual(semanticProperties);
  expect(global).toEqual(expect.arrayContaining(['--palette-fg', '--height-sm', '--space-lg']));
  expect(global.filter(name => name.startsWith('--palette-'))).toHaveLength(9);
  expect(semantic).toEqual(expect.arrayContaining(['--control-radius', '--palette-dialog-hint']));
  expect(directoryNames('DIALOG-BORDER')).toEqual({ global: [], semantic: ['--palette-dialog-border'] });
  expect(directoryNames('--sample-private')).toEqual({ global: [], semantic: [] });
  expect(componentRoles('Button')).not.toContain('--layout-button-inset');
});
