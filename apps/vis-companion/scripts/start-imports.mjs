import { existsSync, readFileSync, statSync } from 'node:fs';
import path from 'node:path';
import ts from 'typescript';

/** The modules that `source` loads with itself. `import()` and type-only imports are not among them. */
export function staticImports(source, file = 'module.tsx') {
  const root = ts.createSourceFile(file, source, ts.ScriptTarget.Latest, false, ts.ScriptKind.TSX);
  return root.statements.flatMap((node) => {
    if (ts.isImportDeclaration(node)) return node.importClause?.isTypeOnly ? [] : [node.moduleSpecifier.text];
    if (ts.isExportDeclaration(node) && node.moduleSpecifier && !node.isTypeOnly) return [node.moduleSpecifier.text];
    return [];
  });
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
