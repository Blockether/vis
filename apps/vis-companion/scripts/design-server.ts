import { AsyncLocalStorage } from 'node:async_hooks';
import { statSync } from 'node:fs';
import { createServer, type ServerResponse } from 'node:http';
import { extname, join, resolve, sep } from 'node:path';
import type { Plugin, ViteDevServer } from 'vite';
import { readCatalog } from '../../../plugins/map/catalog.mjs';
import { manualHead } from '../../vis-docs/manual.ts';
import { manualAsset, manualFiles, manualWatcher, updateManual } from './manual-preview.ts';
import references from '../src/design/references.json' with { type: 'json' };

const types: Record<string, string> = {
  '.html': 'text/html', '.css': 'text/css', '.js': 'text/javascript', '.json': 'application/json',
  '.md': 'text/markdown', '.svg': 'image/svg+xml', '.png': 'image/png', '.ico': 'image/x-icon',
  '.webm': 'video/webm', '.wav': 'audio/wav', '.txt': 'text/plain',
  '.jpg': 'image/jpeg', '.webp': 'image/webp', '.woff2': 'font/woff2',
};

const sdkPage = `<!doctype html><html lang="en"><head><meta charset="utf-8">
  <meta name="viewport" content="width=device-width, initial-scale=1, viewport-fit=cover">
  <link rel="stylesheet" href="/docs/assets/fonts/faces.css">
  <title>${references.find(section => section.id === 'sdk')!.title}</title></head><body><div id="root"></div>
  <script id="catalog" type="application/json"></script>
  <script type="module" src="/src/design/main.tsx"></script></body></html>`;

// Coalesce saves. Keep serving the last successful build until its replacement is complete.
export function referenceSource<T>(
  build: (previous: T | undefined, changes: string[]) => Promise<T>,
  notify: (value: T) => void, report: (error: unknown) => void,
) {
  const dirty = new Set<string>();
  let current: Promise<T> | undefined;
  let timer: NodeJS.Timeout | undefined;
  let revision = 0;
  let running = false;

  async function rebuild() {
    if (!current || running) return;
    running = true;
    const save = revision;
    try {
      const value = await build(await current, [...dirty]);
      if (revision !== save) return;
      current = Promise.resolve(value);
      dirty.clear();
      notify(value);
    } catch (error) {
      if (revision === save) report(error);
    } finally {
      running = false;
      if (revision !== save) schedule();
    }
  }

  function schedule() {
    clearTimeout(timer);
    timer = setTimeout(() => { void rebuild(); }, 12);
  }

  return {
    read() {
      if (!current) {
        dirty.clear();
        const first = build(undefined, []);
        current = first;
        void first.catch(() => { if (current === first) current = undefined; });
      }
      return current;
    },
    change(file = '') {
      if (!current) return;
      dirty.add(file);
      revision++;
      if (!running) schedule();
    },
  };
}

function referencePages(server: ViteDevServer) {
  const repo = resolve(server.config.root, '../..');
  const ws = server.ws;
  const rust = join(repo, 'crates/tools/vis-dev/src');
  const root = join(repo, 'resources/vis-docs');
  const schema = join(repo, 'contract/schema');
  const sources = ['manual.rs', 'manual_md.rs', 'openapi.rs', 'lib.rs'].map(name => join(rust, name));
  const start = ['design/manualStart.ts', 'design/referenceTheme.ts', 'lib/appearance.ts', 'lib/themes.generated.ts']
    .map(name => join(server.config.root, 'src', name));
  const binary = resolve(repo, process.env.CARGO_TARGET_DIR ?? 'target', 'debug',
    process.platform === 'win32' ? 'vis-manual.exe' : 'vis-manual');
  const report = (error: unknown) => server.config.logger.error('Reference page: ' + String(error));
  const manual = referenceSource<Awaited<ReturnType<typeof manualFiles>>>(async (previous, changes) => {
    if (previous && changes.length && !changes.includes('')) {
      const updated = await updateManual(repo, binary, previous, changes);
      if (updated) return updated;
    }
    // Reuse a current renderer without waiting for unrelated Cargo jobs.
    const built = statSync(binary, { throwIfNoEntry: false })?.mtimeMs;
    const current = built && sources.every(file => statSync(file).mtimeMs <= built);
    return manualFiles(repo, current ? binary : undefined);
  }, ({ updates }) => {
    for (const name of updates) {
      ws.send(name.startsWith('assets/') ? 'vis:asset' : 'vis:reference', name);
    }
  }, report);
  const watcher = manualWatcher(root, manual.change, report);
  server.httpServer?.once('close', watcher.close);
  let inputs = new Set<string>();
  const catalog = referenceSource(async () => {
    const next = new Set<string>();
    const { catalogJson } = readCatalog(file => next.add(file));
    server.watcher.add([...next].filter(file => !inputs.has(file)));
    inputs = next;
    return catalogJson;
  }, () => ws.send('vis:reference', 'sdk'), report);
  server.watcher.add([root, schema, ...sources]);
  server.watcher.on('all', (_, file) => {
    if (file.startsWith(root + sep)) watcher.changed(file);
    else if (sources.includes(file) || start.includes(file) || file.startsWith(schema + sep)) manual.change();
    if (inputs.has(file)) catalog.change();
  });

  // The manual reuses unchanged buffers across saves. Invalidate those pages if Vite replaces the renderer.
  const rendered = new WeakMap<Buffer, { render: (html: string, file: string) => string; html: string }>();
  return async (url: string, response: ServerResponse) => {
    const path = url.split('?')[0];
    // Let the first render reuse font preloads. Other preview assets must always reflect the last save.
    response.setHeader('Cache-Control', path.endsWith('.woff2') ? 'private, max-age=60' : 'no-store');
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
    const body = await manualAsset(root, name) ?? (await manual.read()).files.get(name);
    if (!body) return response.writeHead(404).end();
    watcher.open(name);
    if (type !== 'text/html') {
      response.setHeader('Content-Type', type);
      response.end(body);
      return;
    }
    const { renderPreview } = await server.ssrLoadModule('/scripts/prerender-preview.mjs');
    let cached = rendered.get(body);
    if (!cached || cached.render !== renderPreview) {
      const raw = body.toString().replaceAll('href="/openapi.json"', 'href="openapi.json"');
      cached = { render: renderPreview, html: renderPreview(raw, name) };
      rendered.set(body, cached);
    }
    const styles = '<link rel="stylesheet" href="/src/index.css?direct">' +
      '<link rel="stylesheet" href="/src/design/reference.css?direct">';
    const entry = '<script data-reference-entry type="module" src="/src/design/main.tsx"></script>';
    const page = cached.html.replace('</head>', manualHead + styles + entry + '</head>');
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
