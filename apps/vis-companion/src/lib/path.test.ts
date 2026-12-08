import { describe, expect, it } from 'vitest';

import { homeifyPath, workspaceRelativePath } from './path';

describe('path labels', () => {
  it.each([
    '/Users/ana/code/vis',
    'C:\\Users\\Ana\\code\\vis',
  ])('shortens the home path %s', (input) => {
    expect(homeifyPath(input)).toBe('~/code/vis');
  });

  // Regression T120: absolute workspace roots did not match paths shortened with ~.
  it.each([
    ['/repo/vis/src/a.ts', ['/repo', '/repo/vis']],
    ['~/vis/src/a.ts', ['/Users/ana/vis']],
    ['/Users/ana/vis/src/a.ts', ['/Users/ana/vis']],
  ])('makes %s relative to its longest workspace root', (input, roots) => {
    expect(workspaceRelativePath(input, roots)).toBe('src/a.ts');
  });
});
