import { execFileSync } from 'node:child_process';
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join } from 'node:path';
import { expect, onTestFinished, test } from 'vitest';
import { androidEvidence, pomUrl } from './license-android-evidence.mjs';
import { digest } from './license-check.mjs';

function archive(files) {
  const root = mkdtempSync(join(tmpdir(), 'vis-evidence-'));
  onTestFinished(() => rmSync(root, { recursive: true, force: true }));
  const zip = (name, entries) => {
    for (const entry of entries) {
      mkdirSync(dirname(join(root, entry)), { recursive: true });
      writeFileSync(join(root, entry), entry);
    }
    execFileSync('zip', ['-q', name, ...entries], { cwd: root });
  };
  for (const [name, entries] of Object.entries(files)) zip(name, entries);
  execFileSync('zip', ['-q', 'lib.aar', ...Object.keys(files)], { cwd: root });
  const path = join(root, 'lib.aar');
  return { path, sha256: digest(path) };
}

const hash = 'a'.repeat(64);
const npm = { root: '/app', packages: {} };
const graph = (id, licenses, file, members = []) => ({
  modules: [{ id, licenses: licenses.map((name) => ({ name })) }],
  projects: [],
  artifacts: [{ id, name: 'lib.aar', ...file, embedded: Object.fromEntries(members.map((member) => [member, hash])) }],
});

test('leaves out unknown, missing and proprietary licenses', () => {
  const file = archive({ 'lint.jar': ['androidx/a.class'] });
  for (const licenses of [[], ['License'], ['ML Kit Terms of Service'], ['The MIT License', 'BSD License']]) {
    const { evidence, open } = androidEvidence(graph('vendor:lib:1', licenses, file), npm);
    expect(evidence).toEqual({});
    expect(open).toHaveLength(1);
  }
});

test('covers a member by the POM only when all its code is from the same project', () => {
  const file = archive({ 'lint.jar': ['androidx/a.class'], 'annotations.zip': ['androidx/a.xml', 'org/other/a.xml'] });
  const id = 'androidx.lib:lib:1';
  const { evidence, open } = androidEvidence(graph(id, ['The Apache Software License, Version 2.0'], file, ['lint.jar', 'annotations.zip', 'jni/libx.so']), npm);
  expect(evidence[id]['lib.aar']).toEqual({
    sha256: file.sha256, license: 'Apache-2.0', source: pomUrl(id),
    embedded: { 'lint.jar': { sha256: hash, license: 'Apache-2.0' } },
  });
  expect(open.join('\n')).toMatch(/annotations\.zip: needs review\n.*libx\.so: needs review/);
});

test('uses a review only for the reviewed bytes', () => {
  const file = archive({ 'lint.jar': ['vendor/a.class'] });
  const input = graph('vendor:lib:1', ['License'], file, ['jni/libx.so']);
  const review = (sha256) => ({ 'vendor:lib:1': { sha256, license: 'MIT', source: 'https://example.com/LICENSE', members: { 'jni/': 'MIT' } } });
  expect(androidEvidence(input, npm, review(file.sha256)).open).toEqual([]);
  expect(androidEvidence(input, npm, review(hash)).evidence).toEqual({});
  writeFileSync(file.path, 'replacement');
  expect(() => androidEvidence(input, npm, review(file.sha256))).toThrow(/artifact changed/);
});

test('binds a Capacitor project to its npm package', () => {
  const packages = { 'node_modules/@capacitor/app': { license: 'MIT', integrity: 'sha512-YQ==' } };
  const projects = [
    { id: ':capacitor-app', dir: '/app/node_modules/@capacitor/app/android' },
    { id: ':other', dir: '/app/node_modules/other/android' },
  ];
  const { evidence, open } = androidEvidence({ modules: [], artifacts: [], projects }, { root: '/app', packages });
  expect(evidence).toEqual({ ':capacitor-app': { package: 'node_modules/@capacitor/app', integrity: 'sha512-YQ==', license: 'MIT' } });
  expect(open).toEqual([':other: unknown project']);
});
