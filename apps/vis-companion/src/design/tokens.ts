import { sharedBindings } from './theme-bindings';
import { properties, settings } from './properties';
import palette from '../colors.css?raw';
import layout from '../layout.css?raw';
import tokens from '../tokens.css?raw';
import colors from '../lib/themes.generated.css?raw';

const code = import.meta.glob<string>(['../components/*/*.{ts,tsx}', '!../components/*/*.{test,example}.{ts,tsx}'], { eager: true, query: '?raw', import: 'default' });
const styles = import.meta.glob<string>('../{components,scenes}/*/*.css', { eager: true, query: '?raw', import: 'default' });

export const names = properties(tokens, colors, ...Object.values(styles));
export const source = (name: string) => code[`../components/${name}/${name}.tsx`];
/** `SearchInput` is `search-input` in links. */
export const role = (name: string) => name.replace(/(?<=[a-z])(?=[A-Z])/g, '-').toLowerCase();

export const primary = ['bg', 'surface', 'fg', 'primary', 'primary-fg', 'ok', 'err', 'warning', 'link-fg'];
export const paletteNames = primary.map(role => '--palette-' + role);
const defaults = new Set(settings(tokens).filter(setting => setting.value !== 'initial').map(setting => setting.name));
export const sharedNames = [...defaults, ...paletteNames];

export function directoryNames(query: string) {
  const filter = query.trim().toLowerCase();
  return filter ? names.filter(name => name.includes(filter)) : sharedNames;
}

/** What a private `--layout-*` or `--color-*` name and a shared utility class stand for. */
const meaning = new Map<string, string>();
for (const sheet of [layout, palette, ...Object.values(styles)]) {
  for (const [, name, value] of sheet.matchAll(/(--(?:layout|color)-[\w-]+):\s*([^;]+);/g)) meaning.set(name, (meaning.get(name) ?? '') + value);
  for (const [, name, body] of sheet.matchAll(/@utility ([\w-]+) \{([\s\S]*?)\n\}/g)) meaning.set(name, body);
}
const colour = /^(?:bg|text|border|divide|decoration|ring|outline|fill|stroke|caret|accent|placeholder)-/;
const entries = Object.entries({ ...code, ...styles });
const files = (component: string) => entries
  .filter(([file]) => file.startsWith(`../components/${component}/`)).map(([, text]) => text);

/** The public variables that paint and size a component. Only follow child styles when the view delegates its appearance. */
export function componentRoles(component: string) {
  const open = files(component);
  const binding = sharedBindings.get(component);
  if (binding?.kind === 'inherited') open.push(binding.variables.join(' '));
  if (binding?.kind === 'child' && source(component).includes('@/components/' + binding.component + '/')) {
    open.push(...files(binding.component));
  }
  if (!binding && !styles[`../components/${component}/${component}.css`]) {
    for (const [, child] of source(component).matchAll(/from '@\/components\/(\w+)\//g)) open.push(styles[`../components/${child}/${child}.css`] ?? '');
  }
  const found = new Set<string>();
  for (let text = open.pop(); text !== undefined; text = open.pop()) {
    for (const [word] of text.matchAll(/(?:--)?[a-z][\w-]*/g)) {
      if (found.has(word)) continue;
      found.add(word);
      open.push(meaning.get(word) ?? meaning.get(word.replace(colour, '--color-')) ?? '');
    }
  }
  // Almost everything uses a step of the spacing scale. Foundations shows it once.
  return names.filter(name => found.has(name) && !name.startsWith('--space-')).sort();
}
