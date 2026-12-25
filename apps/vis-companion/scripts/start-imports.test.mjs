import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import path from 'node:path';
import { afterEach, expect, it } from 'vitest';
import { startPaths, staticImports } from './start-imports.mjs';

const folders = [];
afterEach(() => folders.splice(0).forEach((folder) => rmSync(folder, { recursive: true })));

it('lists the modules that load with a file, not the ones that wait', () => {
  expect(staticImports(`
    import './side-effect';
    import Page, { type Props } from './page';
    import { type Row } from './row';
    import type { State } from './state';
    export * from './more';
    export type { Theme } from './theme';
    export const size = 1;
    const later = () => import('./later');
  `)).toEqual(['./side-effect', './page', './row', './more']);
});

it('follows app files to a package and names the way there', () => {
  const src = mkdtempSync(path.join(tmpdir(), 'start-imports-'));
  folders.push(src);
  mkdirSync(path.join(src, 'lib'));
  writeFileSync(path.join(src, 'main.tsx'), "import { App } from './App';");
  writeFileSync(path.join(src, 'App.tsx'), "import '@/lib/math'; const Chat = () => import('./Chat');");
  writeFileSync(path.join(src, 'Chat.tsx'), "import 'prismjs';");
  writeFileSync(path.join(src, 'lib/math.ts'), "import '../App'; import job from './job.ts?worker&url'; import 'katex/dist/katex.min.css';");

  const paths = startPaths('main.tsx', src);

  expect(paths.get('katex/dist/katex.min.css')).toEqual(['main.tsx', 'App.tsx', 'lib/math.ts', 'katex/dist/katex.min.css']);
  expect([...paths.keys()]).not.toContain('prismjs');
});
