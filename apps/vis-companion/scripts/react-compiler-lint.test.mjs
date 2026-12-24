import { spawnSync } from 'node:child_process';
import { copyFileSync, mkdirSync, mkdtempSync, realpathSync, rmSync, symlinkSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { afterEach, expect, it } from 'vitest';

const roots = [];

afterEach(() => {
  for (const root of roots.splice(0)) rmSync(root, { recursive: true, force: true });
});

function project() {
  const root = realpathSync(mkdtempSync(path.join(tmpdir(), 'vis-compiler-lint-')));
  roots.push(root);
  for (const folder of ['scripts', 'src', 'node_modules/@babel']) mkdirSync(path.join(root, folder), { recursive: true });
  for (const name of ['@babel/core', 'babel-plugin-react-compiler']) {
    symlinkSync(path.resolve('node_modules', name), path.join(root, 'node_modules', name), 'junction');
  }
  const script = path.join(root, 'scripts/react-compiler-lint.mjs');
  copyFileSync(new URL('./react-compiler-lint.mjs', import.meta.url), script);
  return {
    write: (source) => writeFileSync(path.join(root, 'src/Example.tsx'), source),
    lint: () => spawnSync(process.execPath, [script], { cwd: root, encoding: 'utf8' }),
  };
}

const clean = 'export function Example({ name }) {\n  return <p>{name}</p>;\n}\n';
const broken = 'export function Example({ name }) {\n  name.x = 1;\n  return <p>{name}</p>;\n}\n';

it('remembers a clean file by its content and never remembers a failure', () => {
  const { write, lint } = project();
  write(clean);
  expect([lint().status, lint().status]).toEqual([0, 0]);
  write(broken);
  const failures = [lint(), lint()];
  expect(failures.map(({ status }) => status)).toEqual([1, 1]);
  expect(failures[1].stderr).toContain('src/Example.tsx');
  write(clean);
  expect(lint().status).toBe(0);
}, 30_000);
