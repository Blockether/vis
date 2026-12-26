import { parseModule } from './syntax.ts';

const componentName = /^[A-Z][a-z0-9]/;
const wrapper = /^(React\.)?(memo|forwardRef|lazy)$/;
const base = /^(React\.)?(Pure)?Component$/;

function unwrap(node) {
  while (['ParenthesizedExpression', 'TSAsExpression', 'TSSatisfiesExpression'].includes(node.type)) node = node.expression;
  return node;
}

function literal(node) {
  if (node.type === 'Literal') return node.value === null ? node.raw === 'null' : /^(string|number|boolean)$/.test(typeof node.value);
  return (node.type === 'TemplateLiteral' && node.expressions.length === 0) ||
    (node.type === 'Identifier' && node.name === 'undefined') ||
    (node.type === 'UnaryExpression' && node.operator === '-' && typeof node.argument.value === 'number');
}

function names(binding) {
  switch (binding?.type) {
    case 'Identifier': return [binding.name];
    case 'ObjectPattern': return binding.properties.flatMap((item) => names(item.value ?? item));
    case 'ArrayPattern': return binding.elements.flatMap(names);
    case 'AssignmentPattern': return names(binding.left);
    case 'RestElement': return names(binding.argument);
    default: return [];
  }
}

// Inspect local declarations before aliases. Renaming a hook in an export
// list does not turn it into a component. Type-only exports vanish at runtime.
export function badExports(source, file = 'module.tsx') {
  const text = (node) => node ? source.slice(node.start, node.end) : '';
  function component(node) {
    if (node.type.startsWith('Class')) return base.test(text(node.superClass));
    return /Function/.test(node.type) || (node.type === 'CallExpression' && wrapper.test(text(node.callee)));
  }
  const locals = new Map();
  const exported = [];
  // Each name that a declaration makes, with its value when that value cannot change.
  function declare(node) {
    if (node.declare) return [];
    let made = [];
    if (node.type === 'VariableDeclaration') {
      made = node.declarations.flatMap(({ id, init }) => {
        const value = node.kind === 'const' && id.type === 'Identifier' && init ? unwrap(init) : undefined;
        return names(id).map((name) => [name, value]);
      });
    } else if (/^(FunctionDeclaration|TSDeclareFunction|ClassDeclaration|TSEnumDeclaration|TSModuleDeclaration)$/.test(node.type)) {
      made = [[node.id?.name ?? 'default', node]];
    }
    for (const [name, value] of made) locals.set(name, value);
    return made.map(([name]) => name);
  }
  for (const node of parseModule(source, file).body) {
    if (node.type === 'ExportAllDeclaration') {
      if (node.exportKind !== 'type') exported.push(['*']);
    } else if (node.type === 'ExportNamedDeclaration') {
      if (node.declaration) exported.push(...declare(node.declaration).map((name) => [name, name]));
      if (node.exportKind === 'type') continue;
      for (const item of node.specifiers) {
        if (item.exportKind === 'type') continue;
        exported.push([item.exported.name ?? item.exported.value, node.source ? undefined : item.local.name]);
      }
    } else if (node.type === 'ExportDefaultDeclaration') {
      if (node.declaration.type === 'TSInterfaceDeclaration') continue;
      const [declared] = declare(node.declaration);
      const value = unwrap(node.declaration);
      const name = declared ?? (value.type === 'Identifier' ? value.name : value.id?.name ?? 'default');
      if (!declared && value.type !== 'Identifier') locals.set(name, value);
      exported.push(['default', name]);
    } else declare(node);
  }

  return exported.flatMap(([name, local]) => {
    const value = locals.get(local);
    if (!value) return [name];
    if (literal(value)) return componentName.test(name) ? [name] : [];
    const named = (id) => id === 'default' || componentName.test(id);
    return named(name) && named(local) && component(value) ? [] : [name];
  });
}
