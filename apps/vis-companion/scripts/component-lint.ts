#!/usr/bin/env node
// Component lint: each folder of `src/components/` is one component, and the design system shows it.
// The component may have parts in its file, such as `Tabs` and `TabList`. Another component has its own folder.
// Its style sheet stands beside it, and `src/components.css` names each sheet.
//
// A component takes its data by props, so the page can draw it alone. What talks to a
// gateway, or draws something that does, is a scene. `vite build` runs this check too.
import { existsSync, globSync, readdirSync, readFileSync } from 'node:fs';
import path from 'node:path';
import type { ESTree, Plugin } from 'vite';
import { parseModule, walk } from './syntax.ts';

const TEST = /\.test\.tsx?$|harness\.tsx?$/;
/** React elsewhere: the shell of the app, the two other pages, and what only tests load. */
const SHELL = /^src\/(?:App|main|transcript-export|design\/\w+|app-harness|test-[\w-]+)\.tsx$/;
/** One file of small drawings. A folder for each of them helps nobody. */
const SET = 'Icons';
/** These reach a gateway. A component may use their types. */
const GATEWAY = /^src\/lib\/(?:gateway|subscriptions|clients|identity-(?:chat|client|council|people|transport))\.ts$/;

const app = path.resolve(import.meta.dirname, '..');

/** What stands between the folders of `src/components/` and the page that shows them. */
export function componentFaults(root = app): string[] {
  const read = (file: string) => readFileSync(path.join(root, file), 'utf8');
  const files = (pattern: string) => globSync(pattern, { cwd: root }).map(file => file.replaceAll('\\', '/')).sort();
  const parse = (file: string) => parseModule(read(file), file);
  const groups = [...(/export const groups = \[([^\]]*)\]/.exec(read('src/design/groups.ts'))?.[1] ?? '').matchAll(/'([^']+)'/g)].map(match => match[1]);
  const faults: string[] = [];

  for (const place of ['components', 'scenes']) {
    for (const entry of readdirSync(path.join(root, 'src', place), { withFileTypes: true })) {
      if (!entry.isDirectory() && !entry.name.startsWith('.')) faults.push(`src/${place}/${entry.name}: Put it in the folder of its ${place.slice(0, -1)}.`);
    }
  }
  for (const file of files('src/**/*.tsx')) {
    if (!/^src\/(?:components|scenes)\//.test(file) && !TEST.test(file) && !SHELL.test(file)) {
      faults.push(`${file}: A React component lives in src/components/ or src/scenes/.`);
    }
  }
  for (const file of files('{src,tests}/**/*.{ts,tsx}')) {
    for (const [, name] of read(file).matchAll(/['"]@\/components\/(\w+)\/\1['"]/g)) {
      faults.push(`${file}: Import @/components/${name} from its folder.`);
    }
  }
  faults.push(...sheets());
  for (const entry of readdirSync(path.join(root, 'src/components'), { withFileTypes: true })) {
    if (!entry.isDirectory()) continue;
    const { name } = entry;
    const folder = `src/components/${name}`;
    if (!/^[A-Z][A-Za-z0-9]*$/.test(name)) faults.push(`${folder}: Name the folder like its component.`);
    if (!existsSync(path.join(root, folder, name + '.tsx'))) {
      faults.push(`${folder}: ${name}.tsx is missing.`);
      continue;
    }
    if (!existsSync(path.join(root, folder, 'index.ts'))) faults.push(`${folder}: index.ts is missing.`);
    faults.push(...owner(folder, name), ...example(folder, name));
    for (const file of files(folder + '/**/*.{ts,tsx}')) if (!TEST.test(file)) faults.push(...border(file));
  }
  return faults;

  function sheets(): string[] {
    const found: string[] = [];
    const listed = [...read('src/components.css').matchAll(/^@import '\.\/([^']+)';$/gm)].map(match => 'src/' + match[1]);
    const present = files('src/{components,scenes}/**/*.css');
    for (const file of present) {
      const [, , name, sheet] = file.split('/');
      if (sheet !== name + '.css') found.push(`${file}: A component has one style sheet, ${name}.css.`);
      else if (!listed.includes(file)) found.push(`${file}: Import it in src/components.css.`);
    }
    if (listed.join() !== [...new Set(listed)].sort().join()) found.push('src/components.css: Keep the list sorted, each sheet once.');
    for (const file of listed) if (!present.includes(file)) found.push(`src/components.css: ${file} is missing.`);
    return found;
  }

  /** `Tabs.tsx` exports `Tabs`, or only parts of that name, such as `CollapsibleTrigger`. */
  function owner(folder: string, name: string): string[] {
    const file = `${folder}/${name}.tsx`;
    const own = exportedNames(parse(file)).filter(item => /^[A-Z]\w*[a-z]/.test(item));
    if (name === SET || own.includes(name) || (own.length && own.every(item => item.startsWith(name)))) return [];
    return [`${file}: Export ${name}. A file of other components needs a folder for each of them.`];
  }

  function example(folder: string, name: string): string[] {
    const file = `${folder}/${name}.example.tsx`;
    if (!existsSync(path.join(root, file))) return [`${folder}: ${name}.example.tsx is missing. The design system must show each component.`];
    const own = new Set<string>();
    let draws = false, names = false, shows = false, group = '';
    walk(parse(file), node => {
      if (node.type === 'ImportDeclaration' && node.source.value === './' + name) {
        for (const item of node.specifiers) own.add(item.local.name);
      }
      if (node.type === 'ExportDefaultDeclaration') shows = true;
      if (node.type === 'VariableDeclarator' && node.id.type === 'Identifier' && node.id.name === 'group') group = text(node.init) ?? '';
      if (node.type !== 'JSXOpeningElement') return;
      const tag = tagName(node.name);
      if (own.has(tag)) draws = true;
      if (tag === 'Example') {
        names ||= node.attributes.some(item => item.type === 'JSXAttribute' && item.name.name === 'component' && text(item.value) === name);
      }
    });
    const found: string[] = [];
    if (!shows) found.push(`${file}: Export the example as default.`);
    if (!groups.includes(group)) found.push(`${file}: Export a group of src/design/groups.ts.`);
    if (!names) found.push(`${file}: Give Example component="${name}".`);
    // A hook or a function that returns elements has no tag of its own.
    if (!draws && !own.size) found.push(`${file}: Draw something of ./${name}.`);
    return found;
  }

  function border(file: string): string[] {
    const found: string[] = [];
    walk(parse(file), node => {
      const source = importedModule(node);
      if (!source || !/^[.@]/.test(source)) return;
      const target = source.startsWith('@/') ? 'src/' + source.slice(2) : path.posix.join(path.posix.dirname(file), source);
      if (target.startsWith('src/scenes/')) found.push(`${file}: A component cannot use the scene ${target.slice(11)}. Take it by props, or make this a scene.`);
      if (target.endsWith('.css')) found.push(`${file}: src/components.css imports the style sheets.`);
      if (GATEWAY.test(target + '.ts')) found.push(`${file}: A component cannot use ${target.slice(4)}. Take the data by props, or make this a scene.`);
      if (/^src\/(?:design|test-)/.test(target) && !file.endsWith('.example.tsx')) found.push(`${file}: ${target.slice(4)} belongs to examples and tests.`);
    });
    return found;
  }
}

function text(node: ESTree.Node | null | undefined): string | undefined {
  return node?.type === 'Literal' && typeof node.value === 'string' ? node.value : undefined;
}

/** `Dialog` of `<Dialog>` and of `<Dialog.Title>`. */
function tagName(name: ESTree.JSXElementName): string {
  if (name.type === 'JSXMemberExpression') return tagName(name.object);
  return name.type === 'JSXIdentifier' ? name.name : '';
}

/** The values that a module exports. A type is no component. */
function exportedNames(program: ESTree.Program): string[] {
  return program.body.flatMap(node => {
    if (node.type !== 'ExportNamedDeclaration' || node.exportKind === 'type') return [];
    const { declaration } = node;
    if (declaration?.type === 'FunctionDeclaration' || declaration?.type === 'ClassDeclaration') return declaration.id ? [declaration.id.name] : [];
    if (declaration?.type === 'VariableDeclaration') return declaration.declarations.flatMap(({ id }) => id.type === 'Identifier' ? [id.name] : []);
    return node.specifiers.flatMap(({ exported }) => exported.type === 'Identifier' ? [exported.name] : []);
  });
}

/** The module whose code `node` loads. An import of types alone loads none. */
function importedModule(node: ESTree.Node): string | undefined {
  switch (node.type) {
    case 'ImportExpression': return text(node.source);
    case 'ExportAllDeclaration': return node.exportKind === 'type' ? undefined : node.source.value;
    case 'ExportNamedDeclaration': return node.exportKind === 'type' ? undefined : node.source?.value;
    case 'ImportDeclaration': {
      const types = node.specifiers.length > 0 && node.specifiers.every(item => item.type === 'ImportSpecifier' && item.importKind === 'type');
      return node.importKind === 'type' || types ? undefined : node.source.value;
    }
    default: return undefined;
  }
}

/** Stop a build of a page that would miss a component. */
export function componentCheck(): Plugin {
  return {
    name: 'vis-components',
    apply: 'build',
    buildStart() {
      const faults = componentFaults();
      if (faults.length) this.error('component-lint:\n' + faults.join('\n'));
    },
  };
}

if (import.meta.main) {
  const faults = componentFaults();
  if (faults.length) {
    console.error(faults.join('\n'));
    process.exitCode = 1;
  } else {
    console.log('component-lint: each component has its folder, its example and its style sheet');
  }
}
