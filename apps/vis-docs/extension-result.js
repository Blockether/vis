// Check local references without compiling or fetching publisher schemas.
const prefix = '#/$defs/';

function* refs(root, shape, descend) {
  const pending = [root];
  while (pending.length) {
    const node = pending.pop();
    if (!node || typeof node !== 'object') continue;
    if (node.$ref?.startsWith(prefix)) yield node.$ref;
    for (const { single, array, map } of descend ? [shape.same, shape.other] : [shape.same]) {
      for (const key of single) if (Object.hasOwn(node, key)) pending.push(node[key]);
      for (const key of array) for (const child of node[key] ?? []) pending.push(child);
      for (const key of map) for (const child of Object.values(node[key] ?? {})) pending.push(child);
    }
  }
}

export function resultReferenceProblem(contract, shape) {
  const definitions = contract.$defs ?? {};
  const entries = Object.entries(definitions).sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0));
  const rows = [
    ...contract.tools.map(({ id, result }) => [`Tool ${id}`, result]),
    ...(contract.groups ?? []).flatMap(({ namespace, methods }) =>
      methods.map(({ id, result }) => [`Tool ${namespace}.${id}`, result]),
    ),
    ...entries.map(([name, schema]) => [`Definition ${name}`, schema]),
  ];
  for (const [owner, schema] of rows) {
    for (const ref of refs(schema, shape, true)) {
      if (!Object.hasOwn(definitions, ref.slice(prefix.length))) {
        return `${owner} has no package definition for ${JSON.stringify(ref)}.`;
      }
    }
  }
  const done = new Set();
  const active = new Set();
  function cycle(name) {
    if (done.has(name)) return null;
    active.add(name);
    for (const ref of refs(definitions[name], shape, false)) {
      const target = ref.slice(prefix.length);
      if (active.has(target)) {
        return `Definition ${name} has a reference cycle at ${JSON.stringify(ref)}.`;
      }
      const problem = cycle(target);
      if (problem) return problem;
    }
    active.delete(name);
    done.add(name);
    return null;
  }
  for (const [name] of entries) {
    const problem = cycle(name);
    if (problem) return problem;
  }
  return null;
}
