import { spawnSync } from 'node:child_process';
import { copyFileSync, mkdirSync, mkdtempSync, realpathSync, rmSync, symlinkSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { afterEach, expect, it } from 'vitest';

const roots = [];

afterEach(() => {
  for (const root of roots.splice(0)) rmSync(root, { recursive: true, force: true });
});

function lint(source) {
  const root = realpathSync(mkdtempSync(path.join(tmpdir(), 'vis-compiler-lint-')));
  roots.push(root);
  for (const folder of ['scripts', 'src', 'node_modules']) mkdirSync(path.join(root, folder));
  symlinkSync(path.resolve('node_modules/oxc-transform-react'), path.join(root, 'node_modules/oxc-transform-react'), 'junction');
  for (const name of ['react-compiler-lint.mjs', 'react-compiler.ts']) {
    copyFileSync(new URL(`./${name}`, import.meta.url), path.join(root, 'scripts', name));
  }
  writeFileSync(path.join(root, 'src/Example.tsx'), source);
  return spawnSync(process.execPath, [path.join(root, 'scripts/react-compiler-lint.mjs')], { cwd: root, encoding: 'utf8' });
}

it('accepts a component that keeps the rules of React', () => {
  expect(lint('export function Example({ name }) {\n  return <p>{name}</p>;\n}\n')).toMatchObject({ status: 0, stderr: '' });
});

it('names the file and the line of a broken rule', () => {
  const { status, stderr } = lint('export function Example({ name }) {\n  name.x = 1;\n  return <p>{name}</p>;\n}\n');
  expect(status).toBe(1);
  expect(stderr).toContain('src/Example.tsx');
  expect(stderr).toContain('name.x = 1');
});

it('names a memo whose list is not what it reads', () => {
  const { status, stderr } = lint(
    "import { useMemo } from 'react';\nexport function useNames(a, b) {\n  return useMemo(() => [a, b], [a]);\n}\n",
  );
  expect(status).toBe(1);
  expect(stderr).toContain('missing memoization dependencies');
});

// The build only leaves such a function without its cache.
it('names a function that the compiler skipped', () => {
  const { status, stderr } = lint(
    "import { useCallback } from 'react';\nexport function useRun(run) {\n  return useCallback((only) => {\n    (() => {\n      only = 1;\n      run(only);\n    })();\n  }, [run]);\n}\n",
  );
  expect(status).toBe(1);
  expect(stderr).toMatch(/src\/Example\.tsx:2 function skipped/);
});
