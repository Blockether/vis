//! Conservative selection for flat projects. Never import project code to build the graph.
use std::{
    collections::{BTreeMap, BTreeSet},
    path::Path,
    time::Duration,
};

use vis_extension::CallContext;

// Use the project's parser, not a regex over source lines. Report direct imports
// only for simple modules. Unknown syntax, plugins and config mean full discovery.
const IMPORTS: &str = r#"
import ast, json, os, sys, tomllib
from importlib.metadata import entry_points
from pathlib import Path


def imports(path):
    if path.stat().st_size > 512000:
        raise ValueError('large module')
    tree = ast.parse(path.read_bytes(), str(path))
    deps = set()
    for node in ast.walk(tree):
        if isinstance(node, ast.Import):
            deps.update(a.name for a in node.names)
        elif isinstance(node, ast.ImportFrom):
            if node.level or any(a.name.startswith('_') or a.name == '*' for a in node.names):
                raise ValueError('relative, private or wildcard import')
            deps.add(node.module)
        elif isinstance(node, ast.Name):
            if node.id.startswith(('_', 'pytest_')) or node.id in vars(__builtins__):
                raise ValueError('dynamic or builtin reference')
        elif isinstance(node, ast.Attribute):
            if node.attr.startswith('_'):
                raise ValueError('private attribute')
        elif isinstance(node, ast.FunctionDef):
            if node.decorator_list or node.name.startswith('pytest_'):
                raise ValueError('decorator or plugin hook')
        elif not isinstance(node, (ast.Module, ast.arguments, ast.arg, ast.alias, ast.Load,
                ast.Store, ast.Constant, ast.Return, ast.Assert, ast.Assign, ast.Call, ast.BinOp,
                ast.UnaryOp, ast.Compare, ast.operator, ast.unaryop, ast.cmpop, ast.Expr)):
            raise ValueError('unsupported syntax')
    return sorted(deps)


def inspect():
    if (os.getenv('PYTEST_ADDOPTS') or os.getenv('PYTEST_PLUGINS') or
            entry_points(group='pytest11')):
        raise ValueError('pytest options or plugins')
    result = {}
    def visit(folder):
        for path in folder.iterdir():
            if path.is_symlink():
                raise ValueError('symbolic link')
            if os.path.isdir(path):
                if path == Path('tests'):
                    visit(path)
                elif path.name not in ('.git', '.venv', '__pycache__', '.pytest_cache'):
                    raise ValueError('non-flat project')
            elif path.name in ('pytest.ini', 'pytest.toml', '.pytest.ini', '.pytest.toml',
                                'tox.ini', 'setup.cfg', 'conftest.py', '__init__.py'):
                raise ValueError('pytest configuration or package')
            elif path.name == 'pyproject.toml':
                if 'pytest' in tomllib.loads(path.read_text('utf-8')).get('tool', {}):
                    raise ValueError('pytest configuration')
            elif path.suffix.lower() == '.py':
                if (not path.stem.isidentifier() or not path.stem.isascii() or
                        path.stem in sys.stdlib_module_names or len(result) >= 500):
                    raise ValueError('ambiguous module or large project')
                result[path.as_posix()] = imports(path)
    visit(Path())
    return result

try:
    print(json.dumps(inspect()))
except ValueError as exc:
    print(json.dumps(str(exc)))
"#;

type Graph = BTreeMap<String, Vec<String>>;

pub(crate) async fn tests(
    cx: &CallContext,
    root: &Path,
    paths: &[String],
) -> Result<Vec<String>, String> {
    if paths.is_empty() || paths.iter().any(|p| !p.ends_with(".py")) {
        return Err("empty or non-Python change set".into());
    }
    let unavailable = "dependency scan unavailable";
    let mut python = crate::interpreter::command(cx, root)
        .await
        .map_err(|_| unavailable)?;
    python.extend(["-I", "-B", "-c", IMPORTS].map(str::to_owned));
    let done = vis_lang::run(cx, python)
        .cwd(root)
        .timeout(Duration::from_secs(5))
        .await
        .map_err(|_| unavailable)?;
    if !done.is_ok() {
        return Err(unavailable.into());
    }
    let graph: Graph = serde_json::from_str(&done.out).map_err(|_| {
        serde_json::from_str::<String>(&done.out).unwrap_or_else(|_| unavailable.into())
    })?;
    select(&graph, paths).map_err(str::to_owned)
}

fn select(graph: &Graph, paths: &[String]) -> Result<Vec<String>, &'static str> {
    let mut changed: BTreeSet<_> = paths.iter().collect();
    if paths.iter().any(|p| !graph.contains_key(p)) {
        return Err("removed or unknown source");
    }
    let mut reverse = BTreeMap::<_, Vec<_>>::new();
    for (path, imports) in graph {
        // The interpreter's reply supplies pytest arguments, never options or paths outside root.
        let file = path.strip_prefix("tests/").unwrap_or(path);
        let stem = file.strip_suffix(".py").ok_or("unexpected module path")?;
        if stem.is_empty() || !stem.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_') {
            return Err("unexpected module path");
        }
        if file != path && graph.contains_key(file) {
            return Err("ambiguous module");
        }
        for name in imports {
            let (source, _) = graph
                .get_key_value(&format!("{name}.py"))
                .ok_or("external or unresolved import")?;
            reverse.entry(source).or_default().push(path);
        }
    }
    let mut queue: Vec<_> = changed.iter().copied().collect();
    while let Some(path) = queue.pop() {
        for dependent in reverse.remove(path).unwrap_or_default() {
            if changed.insert(dependent) {
                queue.push(dependent);
            }
        }
    }
    let selected: Vec<_> = changed
        .into_iter()
        .filter(|p| {
            p.rsplit('/')
                .next()
                .is_some_and(|name| name.starts_with("test_") || name.ends_with("_test.py"))
        })
        .cloned()
        .collect();
    if selected.is_empty() {
        return Err("no matching tests");
    }
    Ok(selected)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn follows_transitive_imports_and_cycles_without_running_unrelated_tests() {
        let graph = Graph::from([
            ("a.py".into(), vec!["b".into()]),
            ("b.py".into(), vec!["a".into()]),
            ("tests/test_a.py".into(), vec!["b".into()]),
            ("test_other.py".into(), vec![]),
        ]);
        assert_eq!(
            select(&graph, &["a.py".into()]).unwrap(),
            ["tests/test_a.py"]
        );
        assert!(select(&graph, &["deleted.py".into()]).is_err());
        assert!(select(&graph, &[]).is_err());
    }

    #[test]
    fn uncertain_graphs_cannot_supply_pytest_arguments() {
        for (path, imports) in [
            ("../test_x.py", vec![]),
            ("--custom_test.py", vec![]),
            ("test_x.py", vec!["external".into()]),
        ] {
            let graph = Graph::from([(path.into(), imports)]);
            assert!(select(&graph, &[path.into()]).is_err());
        }
    }
}
