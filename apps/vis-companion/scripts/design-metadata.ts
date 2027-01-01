import { readFileSync, readdirSync } from 'node:fs';
import { join } from 'node:path';
import type { Plugin } from 'vite';
import { sharedBindings } from '../src/design/theme-bindings.ts';
import { themeLayers } from '../src/design/properties.ts';

export function designMetadata(root: string, watch?: (file: string) => void) {
  function read(path: string) {
    const file = join(root, 'src', path);
    watch?.(file);
    return readFileSync(file, 'utf8');
  }
  const code: { [path: string]: string } = {};
  const styles: { [path: string]: string } = {};
  const groups = new Map<string, string>();
  for (const owner of ['components', 'scenes']) {
    const dir = join(root, 'src', owner);
    for (const folder of readdirSync(dir, { withFileTypes: true })) {
      if (!folder.isDirectory()) continue;
      const name = folder.name;
      for (const file of readdirSync(join(dir, name))) {
        const path = owner + '/' + name + '/' + file;
        if (file.endsWith('.css')) styles['../' + path] = read(path);
        else if (owner === 'components' && file === name + '.example.tsx') {
          const group = /export const group\s*=\s*['"]([^'"]+)/.exec(read(path))?.[1];
          if (!group) throw Error('Missing component group in ' + path);
          groups.set(name, group);
        } else if (owner === 'components' && /\.tsx?$/.test(file) && !file.includes('.test.')) {
          code['../' + path] = read(path);
        }
      }
    }
  }
  const layers = themeLayers(read('tokens.css'), read('lib/themes.generated.css'));
  const names = [...layers.global, ...layers.semantic];
  const layout = read('layout.css');
  const palette = read('colors.css');
  const source = (name: string) => code[`../components/${name}/${name}.tsx`];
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
  function componentRoles(component: string) {
    const open = files(component);
    const binding = sharedBindings.get(component);
    if (binding?.kind === 'inherited') open.push(binding.variables.join(' '));
    const children = [...source(component).matchAll(/from ['"]@\/components\/(\w+)['"]/g)].map(match => match[1]);
    if (binding?.kind === 'child' && children.includes(binding.component)) {
      open.push(...files(binding.component));
    }
    if (!binding && !styles[`../components/${component}/${component}.css`]) {
      for (const child of children) open.push(styles[`../components/${child}/${child}.css`] ?? '');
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
  return { source, componentRoles, groups };
}

/** Resolve groups and variables without shipping the whole source tree to a browser. */
export function designMetadataPlugin(): Plugin {
  const id = 'virtual:vis-examples';
  let root: string;
  return {
    name: 'vis-example-index',
    configResolved(config) { root = config.root; },
    resolveId(request) { if (request === id) return '\0' + id; },
    load(request) {
      if (request !== '\0' + id) return;
      const { groups, componentRoles } = designMetadata(root, file => this.addWatchFile(file));
      const rows = [...groups].map(([name, group]) => ({ name, group, variables: componentRoles(name) }));
      return 'export default ' + JSON.stringify(rows);
    },
  };
}
