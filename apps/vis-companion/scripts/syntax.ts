import { parseSync, type ESTree } from 'vite';

/** The syntax tree of a module. Throws on a syntax error, because a check of an empty tree finds nothing. */
export function parseModule(source: string, file = 'module.tsx'): ESTree.Program {
  const { program, errors } = parseSync(file, source);
  if (errors.length) throw new Error(`${file}: ${errors[0].message}`);
  return program;
}

/** The nodes directly under `node`, in source order. */
export function childNodes(node: ESTree.Node): ESTree.Node[] {
  return Object.values(node).flat()
    .filter((value): value is ESTree.Node => typeof value?.type === 'string')
    .sort((a, b) => a.start - b.start);
}

/** Visit `node` and each node below it, in source order, with the node around it. */
export function walk(node: ESTree.Node, visit: (node: ESTree.Node, parent?: ESTree.Node) => void, parent?: ESTree.Node) {
  visit(node, parent);
  for (const child of childNodes(node)) walk(child, visit, node);
}
