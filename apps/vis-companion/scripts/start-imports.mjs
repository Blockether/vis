import { existsSync, readFileSync, statSync } from 'node:fs';
import path from 'node:path';
import { parseModule } from './syntax.ts';

/** The modules that `source` loads with itself. `import()` and type-only imports are not among them. */
export function staticImports(source, file = 'module.tsx') {
  return parseModule(source, file).body
    .filter((node) => /^(Import|ExportNamed|ExportAll)Declaration$/.test(node.type) && node.source)
    .filter((node) => (node.importKind ?? node.exportKind) !== 'type')
    .map((node) => node.source.value);
}

/** Each module that loads with `entry`, with the imports that lead to it. App files are relative to `src`. */
export function startPaths(entry, src) {
  const locate = (from, name) => {
    // A name with a query, like `./job.ts?worker&url`, is an address and not a module to follow.
    if (!/^(\.|@\/)/.test(name) || name.includes('?')) return name;
    const base = name.startsWith('@/') ? path.join(src, name.slice(2)) : path.resolve(src, path.dirname(from), name);
    const found = ['', '.ts', '.tsx', '/index.ts', '/index.tsx'].map((end) => base + end)
      .find((file) => existsSync(file) && statSync(file).isFile());
    if (!found) throw new Error(`${from}: cannot find ${name}`);
    return path.relative(src, found);
  };
  const paths = new Map([[entry, [entry]]]);
  // A Map also visits the modules that this loop adds.
  for (const [file, trail] of paths) {
    if (!/\.tsx?$/.test(file)) continue;
    for (const name of staticImports(readFileSync(path.join(src, file), 'utf8'), file)) {
      const next = locate(file, name);
      if (!paths.has(next)) paths.set(next, [...trail, next]);
    }
  }
  return paths;
}
