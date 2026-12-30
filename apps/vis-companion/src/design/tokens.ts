import type { ThemeProperty } from '../../../../plugins/sdk/theme.generated';
import { properties } from './properties';
import components from '../component-colors.css?raw';
import tokens from '../tokens.css?raw';
import colors from '../lib/themes.generated.css?raw';

const files = import.meta.glob<string>(['../components/*/*.tsx', '!../components/*/*.{test,example}.tsx'], { eager: true, query: '?raw', import: 'default' });

export const names = properties(tokens, colors);
export const source = (name: string) => files[`../components/${name}/${name}.tsx`];
const role = (name: string) => name.replace(/(?<=[a-z])(?=[A-Z])/g, '-').toLowerCase();

export function roles(...prefixes: string[]) {
  return names.filter(name => prefixes.some(prefix => name.startsWith('--' + prefix + '-')));
}

// Some component families share roles across slots.
const bindings = [...components.matchAll(/([^{}]+)\{([^{}]+)\}/g)];
const shared: { [name: string]: string[] } = {
  SearchInput: ['search', 'settings-search'], IconText: ['inline'], DictateButton: ['dictate'],
  DropdownMenu: ['menu'], FloatingWindow: ['window'], RangeSlider: ['range'],
  LevelSlider: ['slider'], FormLabel: ['label'], RadioGroup: ['radio'],
  Checkbox: ['choice'], Button: ['control', 'icon-button'], Input: ['field'], Textarea: ['field'],
  Toggle: ['choice', 'control'], ToggleGroup: ['choice'], Switch: ['choice'], Select: ['choice'],
};

// Shared heights resolved through layout.css and variant classes outside the example source.
const md = ['--height-md'] as const;
const lg = ['--height-lg'] as const;
const heights: { [name: string]: readonly ThemeProperty[] } = {
  Button: ['--height-sm', '--height-md'], CopyButton: md, Toggle: md,
  Checkbox: md, Collapsible: ['--height-sm', '--height-md'], RangeSlider: md, LevelSlider: md,
  Input: md, SearchInput: md, Select: ['--height-sm', '--height-md'],
  ToggleGroup: md, DropdownMenu: ['--height-sm', '--height-md'],
  Dialog: lg, Sheet: lg, Tabs: lg, Item: ['--height-md', '--height-lg'], FloatingWindow: lg,
  Alert: lg, RadioGroup: lg,
};

export function componentRoles(components: string[]) {
  const sources = components.map(source).join('\n');
  const slots = [...sources.matchAll(/(?:data-slot=|['"]data-slot['"]:\s*)['"]([\w-]+)['"]/g)].map(match => match[1]);
  const prefixes = [...components.map(role), ...slots, ...components.flatMap(name => shared[name] ?? [])];
  const styles = bindings.filter(([, selector]) => slots.some(slot => selector.includes('data-slot="' + slot + '"')))
    .map(([, , body]) => body).join('\n');
  const direct = (sources + '\n' + styles).match(/--[\w-]+/g) ?? [];
  const dimensions = components.flatMap(name => heights[name] ?? []);
  return [...new Set([...roles(...prefixes), ...dimensions, ...direct.filter(name => names.includes(name))])].sort();
}
