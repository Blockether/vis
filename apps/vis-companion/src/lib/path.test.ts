import { describe, expect, it } from 'vitest';

import { homeifyPath, projectName, rootRelativePath } from './path';

describe('projectName', () => {
  it.each([
    ['/Users/ana/vis', 'vis'],
    ['/Users/ana/vis/', 'vis'],
    ['C:\\code\\app', 'app'],
    [undefined, ''],
    ['', ''],
  ])('names %s as %s', (root, name) => {
    expect(projectName(root)).toBe(name);
  });
});

describe('path labels', () => {
  it.each([
    '/Users/ana/code/vis',
    'C:\\Users\\Ana\\code\\vis',
  ])('shortens the home path %s', (input) => {
    expect(homeifyPath(input)).toBe('~/code/vis');
  });

  // Regression T120: absolute session roots did not match paths shortened with ~.
  it.each([
    ['/repo/vis/src/a.ts', ['/repo', '/repo/vis']],
    ['~/vis/src/a.ts', ['/Users/ana/vis']],
    ['/Users/ana/vis/src/a.ts', ['/Users/ana/vis']],
  ])('makes %s relative to its longest session root', (input, roots) => {
    expect(rootRelativePath(input, roots)).toBe('src/a.ts');
  });
});
