import ts from 'typescript';

const componentName = /^[A-Z][a-z0-9]/;
const wrappers = new Set(['memo', 'forwardRef', 'lazy', 'React.memo', 'React.forwardRef', 'React.lazy']);
const bases = new Set(['Component', 'PureComponent', 'React.Component', 'React.PureComponent']);

function unwrap(node) {
  while (ts.isParenthesizedExpression(node) || ts.isAsExpression(node) || ts.isSatisfiesExpression(node)) {
    node = node.expression;
  }
  return node;
}

function literal(node) {
  return ts.isStringLiteralLike(node) || ts.isNumericLiteral(node) ||
    [ts.SyntaxKind.TrueKeyword, ts.SyntaxKind.FalseKeyword, ts.SyntaxKind.NullKeyword].includes(node.kind) ||
    (ts.isIdentifier(node) && node.text === 'undefined') ||
    (ts.isPrefixUnaryExpression(node) && node.operator === ts.SyntaxKind.MinusToken && ts.isNumericLiteral(node.operand));
}

function component(node) {
  if (ts.isClassDeclaration(node) || ts.isClassExpression(node)) {
    return node.heritageClauses?.some((clause) =>
      clause.token === ts.SyntaxKind.ExtendsKeyword && bases.has(clause.types[0]?.expression.getText()));
  }
  return ts.isFunctionDeclaration(node) || ts.isFunctionExpression(node) || ts.isArrowFunction(node) ||
    (ts.isCallExpression(node) && wrappers.has(node.expression.getText()));
}

function names(binding) {
  if (ts.isIdentifier(binding)) return [binding.text];
  return binding.elements.flatMap((item) => ts.isOmittedExpression(item) ? [] : names(item.name));
}

// Inspect local declarations before aliases. Renaming a hook in an export
// list does not turn it into a component. Type-only exports vanish at runtime.
export function badExports(source, file = 'module.tsx') {
  const root = ts.createSourceFile(file, source, ts.ScriptTarget.Latest, true, ts.ScriptKind.TSX);
  if (root.parseDiagnostics.length) {
    throw new Error(file + ': ' + ts.flattenDiagnosticMessageText(root.parseDiagnostics[0].messageText, '\n'));
  }
  const locals = new Map();
  const exported = [];
  for (const node of root.statements) {
    if (ts.isExportDeclaration(node)) {
      if (node.isTypeOnly) continue;
      const clause = node.exportClause;
      if (!clause || !ts.isNamedExports(clause)) exported.push(['*']);
      else {
        for (const item of clause.elements) {
          if (item.isTypeOnly) continue;
          const local = (item.propertyName ?? item.name).text;
          exported.push([item.name.text, node.moduleSpecifier ? undefined : local]);
        }
      }
      continue;
    }
    if (ts.isExportAssignment(node)) {
      const value = unwrap(node.expression);
      if (ts.isIdentifier(value)) exported.push(['default', value.text]);
      else {
        const name = value.name?.text ?? 'default';
        locals.set(name, value);
        exported.push(['default', name]);
      }
      continue;
    }
    const flags = ts.getCombinedModifierFlags(node);
    if (flags & ts.ModifierFlags.Ambient) continue;
    function record(name, value) {
      locals.set(name, value);
      if (flags & ts.ModifierFlags.Export) {
        exported.push([flags & ts.ModifierFlags.Default ? 'default' : name, name]);
      }
    }
    if (ts.isVariableStatement(node)) {
      const fixed = (node.declarationList.flags & ts.NodeFlags.Const) !== 0;
      for (const decl of node.declarationList.declarations) {
        const value = fixed && ts.isIdentifier(decl.name) && decl.initializer ? unwrap(decl.initializer) : undefined;
        for (const name of names(decl.name)) record(name, value);
      }
    } else if (ts.isFunctionDeclaration(node) || ts.isClassDeclaration(node) ||
               ts.isEnumDeclaration(node) || ts.isModuleDeclaration(node)) {
      record(node.name?.text ?? 'default', node);
    }
  }

  return exported.flatMap(([name, local]) => {
    const value = locals.get(local);
    if (!value) return [name];
    if (literal(value)) return componentName.test(name) ? [name] : [];
    const named = (id) => id === 'default' || componentName.test(id);
    return named(name) && named(local) && component(value) ? [] : [name];
  });
}
