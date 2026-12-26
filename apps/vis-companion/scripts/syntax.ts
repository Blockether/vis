import { parseSync, type ESTree } from 'vite';

/** The syntax tree of a module. Throws on a syntax error, because a check of an empty tree finds nothing. */
export function parseModule(source: string, file = 'module.tsx'): ESTree.Program {
  const { program, errors } = parseSync(file, source);
  if (errors.length) throw new Error(`${file}: ${errors[0].message}`);
  return program;
}

/** The nodes directly under `node`, in source order. */
export function childNodes(node: ESTree.Node): ESTree.Node[] {
  const nodes: ESTree.Node[] = [];
  for (const value of Object.values(node)) {
    for (const item of Array.isArray(value) ? value : [value]) if (isNode(item)) nodes.push(item);
  }
  return nodes.sort((a, b) => a.start - b.start);
}
const isNode = (value: unknown): value is ESTree.Node =>
  typeof value === 'object' && value !== null && 'type' in value && typeof value.type === 'string';

/** Visit `node` and each node below it, in source order, with the node around it. */
export function walk(node: ESTree.Node, visit: (node: ESTree.Node, parent?: ESTree.Node) => void, parent?: ESTree.Node) {
  visit(node, parent);
  for (const child of childNodes(node)) walk(child, visit, node);
}
