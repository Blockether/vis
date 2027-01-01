import { execFile } from 'node:child_process';
import { mkdir, readdir, readFile, rm, symlink, writeFile } from 'node:fs/promises';
import { homedir } from 'node:os';
import { delimiter, join } from 'node:path';
import { promisify } from 'node:util';
import { buildManualStart } from '../vis-companion/scripts/manual-start.ts';

const run = promisify(execFile);

// A parser-blocking entry has to be a classic script. Keep the React module deferred.
export const manualHead = '<link rel="preload" href="assets/fonts/hanken-grotesk.woff2" as="font" type="font/woff2" crossorigin>' +
  '<link rel="stylesheet" href="assets/fonts/faces.css">' +
  '<link rel="stylesheet" href="assets/article.css">' +
  '<script src="manual-start.js" data-manual-start></script>';

// The live preview and public build use the same Rust renderer and search index.
export async function renderManual(repoRoot: string, out: string, stagedPackages: string,
  { sourceFile, renderer }: { sourceFile?: string; renderer?: string } = {}) {
  // Use the runtime packages that `tools/test-env stage` prepared for the runtime lock.
  // Without them, the manual has no runtime pages. Link each package into one flat
  // directory, so that the renderer and the tests read the same packages.
  await rm(stagedPackages, { recursive: true, force: true });
  await mkdir(stagedPackages, { recursive: true });
  const { stdout } = await run('sh', ['tools/test-env', 'staged-packages'], { cwd: repoRoot });
  const store = stdout.trim();
  if (store) {
    // The store also holds files such as the claims lock. Use only the runtime folders.
    const folders = async (dir: string) =>
      (await readdir(dir, { withFileTypes: true }))
        .filter((entry) => entry.isDirectory() && !entry.name.startsWith('.'))
        .map((entry) => entry.name);
    for (const runtime of await folders(store)) {
      for (const version of await folders(join(store, runtime))) {
        await symlink(join(store, runtime, version), join(stagedPackages, `${runtime}-${version}`));
      }
    }
  } else {
    console.warn('No staged runtime packages. Run tools/test-env stage to add the runtime manuals.');
  }

  await run(renderer ?? 'cargo', [
    ...(renderer ? [] : ['run', '-q', '--bin', 'vis-manual', '--']),
    out, '--public', '--packages', stagedPackages,
    ...(sourceFile ? ['--source-json', sourceFile] : []),
  ], {
    cwd: repoRoot,
    // The launchd web service has a minimal PATH without rustup.
    env: { ...process.env, PATH: [process.env.PATH, join(homedir(), '.cargo', 'bin')].join(delimiter) },
  });

  // Preserve the standalone stylesheet. Keep its button rules off Companion controls.
  const css = await readFile(join(out, 'assets/theme.css'), 'utf8');
  await Promise.all([writeFile(join(out, 'assets/article.css'), articleCss(css)), buildManualStart(repoRoot, out)]);
}

export function articleCss(css: string) {
  const scoped = css.replace(/@font-face\s*\{[^}]*\}/g, '').replaceAll(':root', ':scope');
  return 'html[data-manual-pending] body { background: transparent }\n' +
    'html[data-manual-pending] body > :not(#root) { display: none }\n' +
    '@scope (.manual-content) to ([data-code-copy]) {\n' + scoped + '\n}';
}
