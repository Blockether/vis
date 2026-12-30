import type { ThemeProperty } from '../../../../plugins/sdk/theme.generated';
import { properties } from './properties';
import components from '../component-colors.css?raw';
import tokens from '../tokens.css?raw';
import colors from '../lib/themes.generated.css?raw';

const files = import.meta.glob<string>(['../components/ui/*.tsx', '!../components/ui/*.test.tsx'], { eager: true, query: '?raw', import: 'default' });

export const names = properties(tokens, colors);
export const source = (stem: string) => files['../components/ui/' + stem + '.tsx'];

export function roles(...prefixes: string[]) {
  return names.filter(name => prefixes.some(prefix => name.startsWith('--' + prefix + '-')));
}

// Some component families share roles across slots.
const bindings = [...components.matchAll(/([^{}]+)\{([^{}]+)\}/g)];
const shared: { [stem: string]: string[] } = {
  'search-input': ['search', 'settings-search'], 'icon-text': ['inline'], 'dictate-button': ['dictate'],
  'dropdown-menu': ['menu'], 'floating-window': ['window'], 'range-slider': ['range'],
  'level-slider': ['slider'], 'form-label': ['label'], 'radio-group': ['radio'],
  checkbox: ['choice'], button: ['control', 'icon-button'], input: ['field'], textarea: ['field'],
  toggle: ['choice', 'control'], 'toggle-group': ['choice'], switch: ['choice'], select: ['choice'],
};

// Shared heights resolved through layout.css and variant classes outside the example source.
const control = ['--control-height', '--touch-target'] as const;
const compact = ['--compact-height', '--touch-target'] as const;
const choice = [...control, '--choice-height'] as const;
const picker = [...compact, '--picker-height'] as const;
const heights: { [stem: string]: readonly ThemeProperty[] } = {
  button: choice, 'copy-button': control, toggle: control,
  checkbox: choice, collapsible: choice, 'range-slider': choice, item: choice,
  input: compact, 'search-input': compact, select: picker,
  'toggle-group': [...choice, ...picker], 'dropdown-menu': [...choice, ...picker],
  dialog: ['--header-height'], sheet: ['--header-height'],
  'floating-window': ['--row-height'],
};

export function componentRoles(stems: string[]) {
  const sources = stems.map(source).join('\n');
  const slots = [...sources.matchAll(/(?:data-slot=|['"]data-slot['"]:\s*)['"]([\w-]+)['"]/g)].map(match => match[1]);
  const prefixes = [...stems, ...slots, ...stems.flatMap(stem => shared[stem] ?? [])];
  const styles = bindings.filter(([, selector]) => slots.some(slot => selector.includes('data-slot="' + slot + '"')))
    .map(([, , body]) => body).join('\n');
  const direct = (sources + '\n' + styles).match(/--[\w-]+/g) ?? [];
  const dimensions = stems.flatMap(stem => heights[stem] ?? []);
  return [...new Set([...roles(...prefixes), ...dimensions, ...direct.filter(name => names.includes(name))])].sort();
}
