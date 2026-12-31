import { execFile } from 'node:child_process';
import { lstatSync, watch, type FSWatcher } from 'node:fs';
import { mkdtemp, readdir, readFile, rm } from 'node:fs/promises';
import { tmpdir } from 'node:os';
import { join, relative, sep } from 'node:path';
import { promisify } from 'node:util';
import { articleCss, renderManual } from '../../vis-docs/manual.ts';

const run = promisify(execFile);
const search = 'assets/search.json';
const article = 'assets/article.css';
type Row = { href: string };
type Preview = { html: string; rows: Row[] };
type Manual = { files: Map<string, Buffer>; navigation: string; updates: string[] };

function sourceAsset(name: string) {
  return name.startsWith('assets/') && name !== search && name !== article;
}

// A new image may be requested before Vite sees its directory event.
// Serve only regular source files, with the same link policy as vis-manual.
export async function manualAsset(root: string, name: string) {
  if (!sourceAsset(name) || name.endsWith('.js')) return;
  const parts = name.split('/');
  let path = root;
  for (const [index, part] of parts.entries()) {
    if (!/^[\w-][\w.-]*$/.test(part)) return;
    path = join(path, part);
    const meta = lstatSync(path, { throwIfNoEntry: false });
    if (index === parts.length - 1) return meta?.isFile() ? readFile(path) : undefined;
    if (!meta?.isDirectory()) return;
  }
}

// Keep the full build for changes to navigation, runtime links and the renderer.
export async function manualFiles(repo: string, renderer?: string): Promise<Manual> {
  const temp = await mkdtemp(join(tmpdir(), 'vis-manual-'));
  const out = join(temp, 'docs');
  const sourceFile = join(temp, 'source.json');
  try {
    await renderManual(repo, out, join(temp, 'packages'), { renderer, sourceFile });
    const files = new Map<string, Buffer>();
    const entries = await readdir(out, { recursive: true, withFileTypes: true });
    await Promise.all(entries.filter(entry => entry.isFile()).map(async entry => {
      const file = join(entry.parentPath, entry.name);
      const name = relative(out, file).split(sep).join('/');
      if (!sourceAsset(name)) files.set(name, await readFile(file));
    }));
    const source: { pages: { md: string; html: string }[] } = JSON.parse(await readFile(sourceFile, 'utf8'));
    for (const page of source.pages) {
      page.md = '';
      page.html = '';
    }
    return { files, navigation: JSON.stringify(source), updates: ['docs'] };
  } finally {
    await rm(temp, { recursive: true, force: true });
  }
}

async function renderPage(repo: string, binary: string, slug: string, navigation: string): Promise<Preview | null> {
  const task = run(binary, ['--preview-page', slug], { cwd: repo, maxBuffer: 8 * 1024 * 1024 });
  // execFile reports a renderer failure even if it exits before reading stdin.
  task.child.stdin?.on('error', () => {}).end(navigation);
  return JSON.parse((await task).stdout);
}

export function replaceRows(index: Buffer, name: string, rows: Row[]) {
  const { pages }: { pages: Row[] } = JSON.parse(index.toString());
  const matches = (row: Row) => row.href === name || row.href.startsWith(name + '#');
  const start = pages.findIndex(matches);
  if (start < 0) throw Error('Missing manual search rows for ' + name);
  let end = start;
  while (end < pages.length && matches(pages[end])) end++;
  pages.splice(start, end - start, ...rows);
  return Buffer.from(JSON.stringify({ pages }));
}

// Publish a single snapshot even when the editor saves several files together.
export async function updateManual(repo: string, binary: string, previous: Manual, changes: string[]) {
  const files = new Map(previous.files);
  const updates: string[] = [];
  for (const name of changes) {
    if (sourceAsset(name)) {
      if (name.split('/').includes('..') || name.endsWith('.js')) return;
      if (name === 'assets/theme.css') {
        const body = await manualAsset(join(repo, 'resources/vis-docs'), name);
        if (!body) return;
        files.set(article, Buffer.from(articleCss(body.toString())));
        updates.push(article);
      } else updates.push(name);
      continue;
    }
    if (!/^[\w.-]+\.md$/.test(name)) return;
    const slug = name.slice(0, -3);
    const file = slug + '.html';
    if (!files.has(file)) return;
    const preview = await renderPage(repo, binary, slug, previous.navigation);
    if (!preview) return;
    files.set(file, Buffer.from(preview.html));
    files.set(search, replaceRows(files.get(search)!, file, preview.rows));
    updates.push('docs/' + file);
  }
  return { files, navigation: previous.navigation, updates };
}

// On macOS directory notifications can arrive seconds late. Watch the open files
// directly with kqueue. Vite still handles new files and replacements.
export function manualWatcher(root: string, change: (name: string) => void, report: (error: unknown) => void) {
  let closed = false;
  const direct = new Map<string, { watcher: FSWatcher; inode: number; stamp: number }>();
  function track(name: string, notify = false) {
    if (closed) return;
    const file = join(root, name);
    const previous = direct.get(file);
    try {
      const meta = lstatSync(file, { throwIfNoEntry: false });
      if (previous && previous.inode === meta?.ino) {
        if (previous.stamp === meta.mtimeMs) return;
        previous.stamp = meta.mtimeMs;
      } else {
        previous?.watcher.close();
        direct.delete(file);
        if (meta?.isFile()) {
          const watcher = watch(file, { persistent: false }, () => track(name, true));
          watcher.on('error', error => {
            watcher.close();
            direct.delete(file);
            report(error);
          });
          direct.set(file, { watcher, inode: meta.ino, stamp: meta.mtimeMs });
        }
      }
    } catch (error) {
      // The directory watcher stays active during an atomic rename.
      report(error);
    }
    if (notify || previous) change(name);
  }
  return {
    open(name: string) {
      if (process.platform !== 'darwin') return;
      if (name.endsWith('.html')) track(name.slice(0, -5) + '.md');
      else if (name.startsWith('assets/')) track(name === article ? 'assets/theme.css' : name);
    },
    changed(file: string) {
      if (closed) return;
      const name = relative(root, file).split(sep).join('/');
      if (name.startsWith('assets/') && name.endsWith('.js')) return;
      if (direct.has(file)) track(name, true);
      else change(name);
    },
    close() {
      closed = true;
      for (const { watcher } of direct.values()) watcher.close();
      direct.clear();
    },
  };
}
