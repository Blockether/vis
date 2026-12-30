import { expect, it } from 'vitest';

import * as shell from './App';
import * as diffNode from '@/components/DiffNodeView/DiffNodeView';
import * as globalApps from '@/scenes/GlobalApps/GlobalApps';

// User report: each change to the app shell reloaded the whole desktop app and closed
// its open panel. Vite's React refresh takes a module only when each export is a
// component or keeps its value, and `main.tsx` above `App.tsx` reloads the page.
function notComponents(module: Record<string, unknown>): string[] {
  return Object.entries(module)
    .filter(([name, value]) => typeof value !== 'function' || !/^[A-Z]/.test(name))
    .map(([name]) => name);
}

it.each([
  ['app shell', shell],
  // User report: a review diff edit closed the panel when the update reached the shell.
  ['global apps', globalApps],
  ['review diff', diffNode],
])('exports only components from %s so changes refresh in place', (_name, module) => {
  expect(notComponents(module)).toEqual([]);
});
