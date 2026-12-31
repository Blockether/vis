import { AsyncLocalStorage } from 'node:async_hooks';
import { statSync } from 'node:fs';
import { mkdtemp, readdir, readFile, rm } from 'node:fs/promises';
import { createServer, type ServerResponse } from 'node:http';
import { tmpdir } from 'node:os';
import { extname, join, relative, resolve, sep } from 'node:path';
import type { Plugin, ViteDevServer } from 'vite';
import { readCatalog } from '../../../plugins/map/catalog.mjs';
import { renderManual } from '../../vis-docs/manual.ts';
import references from '../src/design/references.json' with { type: 'json' };

const types: Record<string, string> = {
  '.html': 'text/html', '.css': 'text/css', '.js': 'text/javascript', '.json': 'application/json',
  '.md': 'text/markdown', '.svg': 'image/svg+xml', '.png': 'image/png', '.ico': 'image/x-icon',
  '.webm': 'video/webm', '.wav': 'audio/wav', '.txt': 'text/plain',
  '.jpg': 'image/jpeg', '.webp': 'image/webp', '.woff2': 'font/woff2',
};

const sdkPage = `<!doctype html><html lang="en"><head><meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1, viewport-fit=cover">
  <title>${references.find(section => section.id === 'sdk')!.title}</title></head><body><div id="root"></div>
  <script id="catalog" type="application/json"></script>
  <script type="module" src="/src/design/SdkMap.tsx"></script></body></html>`;

// A save during a build can start a new generation. Never serve a mix of the two.
async function manualFiles(repo: string, renderer?: string) {
  const temp = await mkdtemp(join(tmpdir(), 'vis-manual-'));
  const out = join(temp, 'docs');
  try {
    await renderManual(repo, out, join(temp, 'packages'), { renderer });
    const files = new Map<string, Buffer>();
    for (const entry of await readdir(out, { recursive: true, withFileTypes: true })) {
      if (!entry.isFile()) continue;
      const file = join(entry.parentPath, entry.name);
      files.set(relative(out, file).split(sep).join('/'), await readFile(file));
    }
    return files;
  } finally {
    await rm(temp, { recursive: true, force: true });
  }
}

// Coalesce saves. Keep serving the last successful build until its replacement is complete.
export function referenceSource<T>(build: () => Promise<T>, notify: () => void, report: (error: unknown) => void) {
  let current: Promise<T> | undefined;
  let timer: NodeJS.Timeout | undefined;
  let revision = 0;
  return {
    read() {
      if (!current) {
        const first = build();
        current = first;
        void first.catch(() => { if (current === first) current = undefined; });
      }
      return current;
    },
    change() {
      if (!current) return;
      const save = ++revision;
      clearTimeout(timer);
      timer = setTimeout(() => {
        const next = build();
        void next.then(() => {
          if (revision !== save) return;
          current = next;
          notify();
        }, report);
      }, 100);
    },
  };
}

function referencePages(server: ViteDevServer) {
  const repo = resolve(server.config.root, '../..');
  const rust = join(repo, 'crates/tools/vis-dev/src');
  const docs = [join(repo, 'resources/vis-docs'), join(repo, 'contract/schema'), rust];
  const binary = resolve(repo, process.env.CARGO_TARGET_DIR ?? 'target', 'debug',
    process.platform === 'win32' ? 'vis-manual.exe' : 'vis-manual');
  const report = (error: unknown) => server.config.logger.error('Reference page: ' + String(error));
  const manual = referenceSource(async () => {
    // Reuse a current renderer without waiting for unrelated Cargo jobs.
    const built = statSync(binary, { throwIfNoEntry: false })?.mtimeMs;
    const current = built && (await readdir(rust, { recursive: true }))
      .filter(file => file.endsWith('.rs'))
      .every(file => statSync(join(rust, file)).mtimeMs <= built);
    return manualFiles(repo, current ? binary : undefined);
  }, () => server.ws.send('vis:reference', 'docs'), report);
  let inputs = new Set<string>();
  const catalog = referenceSource(async () => {
    const next = new Set<string>();
    const { catalogJson } = readCatalog(file => next.add(file));
    server.watcher.add([...next].filter(file => !inputs.has(file)));
    inputs = next;
    return catalogJson;
  }, () => server.ws.send('vis:reference', 'sdk'), report);
  server.watcher.add(docs);
  server.watcher.on('all', (_, file) => {
    if (docs.some(dir => file.startsWith(dir + sep))) manual.change();
    if (inputs.has(file)) catalog.change();
  });

  return async (url: string, response: ServerResponse) => {
    const path = url.split('?')[0];
    response.setHeader('Cache-Control', 'no-store');
    if (path === '/docs' || path === '/sdk') {
      response.writeHead(302, { Location: path + '/' + url.slice(path.length) }).end();
      return;
    }
    response.setHeader('Content-Type', 'text/html; charset=utf-8');
    if (path === '/sdk/') {
      const snapshot = await catalog.read();
      const html = await server.transformIndexHtml('/sdk/index.html', sdkPage);
      response.end(html.replace('type="application/json">', match => match + snapshot));
      return;
    }

    const name = path.slice('/docs/'.length) || 'index.html';
    const type = types[extname(name)];
    if (!type) return response.writeHead(404).end();
    const files = await manual.read();
    const body = files.get(name);
    if (!body) return response.writeHead(404).end();
    if (type !== 'text/html') {
      response.setHeader('Content-Type', type);
      response.end(body);
      return;
    }
    const page = body.toString()
      // Rust emits these modules alongside the article, outside Vite's root.
      .replaceAll('<script type="module" src="assets/', '<script vite-ignore type="module" src="assets/')
      .replaceAll('href="/openapi.json"', 'href="openapi.json"')
      .replace('</head>', '<link rel="stylesheet" href="assets/article.css"></head>')
      .replace('</body>', '<script data-reference-entry type="module" src="/src/design/Manual.tsx"></script></body>');
    response.end(await server.transformIndexHtml('/docs/' + name, page));
  };
}

// Include SPA fallback requests when suppressing the web origin's gateway bootstrap.
export const designRequest = new AsyncLocalStorage<boolean>();

/** A separate loopback origin for examples. Share one compiler and one file watcher. */
export function designServer(): Plugin {
  return {
    name: 'vis-design',
    apply: 'serve',
    configureServer(server) {
      const web = server.httpServer;
      // Layout checks and other programmatic Vite callers use ephemeral ports.
      if (!web || ![5273, 15273].includes(server.config.server.port)) return;
      const reference = referencePages(server);
      const design = createServer((request, response) => {
        if (!['GET', 'HEAD'].includes(request.method ?? '')) {
          response.writeHead(405).end();
          return;
        }
        const path = request.url?.split('?')[0];
        if (path === '/sdk' || path === '/sdk/' || path === '/docs' || path?.startsWith('/docs/')) {
          void designRequest.run(true, () => reference(request.url!, response)).catch(error => {
            server.config.logger.error('Reference page: ' + error.message);
            response.writeHead(500).end('Could not render the reference page. Check the dev server log.');
          });
          return;
        }
        if (path === '/' || path === '/design/' || path === '/design') request.url = '/design.html' + request.url!.slice(path.length);
        else if (path === '/index.html' || path?.startsWith('/v1/')) {
          response.writeHead(404).end();
          return;
        }
        designRequest.run(true, () => server.middlewares(request, response));
      });
      // Keep live updates on the same origin as the reference page.
      design.on('upgrade', (request, socket, head) => web.emit('upgrade', request, socket, head));
      design.on('error', error => server.config.logger.error('Design system: ' + error.message));
      web.once('listening', () => design.listen(15274, '127.0.0.1', () => {
        server.config.logger.info('  Design system: http://127.0.0.1:15274/');
      }));
      web.once('close', () => design.close());
    },
  };
}
