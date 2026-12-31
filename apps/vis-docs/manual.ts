import { execFile } from 'node:child_process';
import { mkdir, readdir, readFile, rm, symlink, writeFile } from 'node:fs/promises';
import { homedir } from 'node:os';
import { delimiter, join } from 'node:path';
import { promisify } from 'node:util';

const run = promisify(execFile);

// The live preview and public build use the same Rust renderer and search index.
export async function renderManual(repoRoot: string, out: string, stagedPackages: string,
  { sourceFile, renderer }: { sourceFile?: string; renderer?: string } = {}) {
  // Use the runtime packages that `tools/test-env stage` prepared for the runtime lock.
  // Without them, the manual has no runtime pages. Link each package into one flat
  // directory, so that the renderer and the tests read the same packages.
  await rm(stagedPackages, { recursive: true, force: true });
  await mkdir(stagedPackages, { recursive: true });
  const { stdout } = await run(
    'python3',
    [
      '-c',
      'import sys; sys.path.insert(0, "tools/testenv"); from stage import staged_packages; print(staged_packages() or "")',
    ],
    { cwd: repoRoot, encoding: 'utf8' },
  );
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
  await writeFile(join(out, 'assets/article.css'),
    '@scope (.manual-content) to ([data-code-copy]) {\n' + css.replaceAll(':root', ':scope') + '\n}');
}
