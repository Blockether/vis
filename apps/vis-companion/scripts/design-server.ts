import { AsyncLocalStorage } from 'node:async_hooks';
import { execFile } from 'node:child_process';
import { createServer } from 'node:http';
import { resolve } from 'node:path';
import { promisify } from 'node:util';
import type { Plugin } from 'vite';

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
      const generator = resolve(server.config.root, '../../plugins/map/build.mjs');
      let building: Promise<{ stdout: string }> | undefined;
      const design = createServer((request, response) => {
        if (!['GET', 'HEAD'].includes(request.method ?? '')) {
          response.writeHead(405).end();
          return;
        }
        const path = request.url?.split('?')[0];
        if (path === '/sdk' || path === '/sdk/') {
          // Read the current generated bindings on every refresh. Share concurrent builds.
          building ??= promisify(execFile)(process.execPath, [generator, '--stdout'], {
            encoding: 'utf8', maxBuffer: 4 * 1024 * 1024, timeout: 10_000,
          }).finally(() => { building = undefined; });
          response.setHeader('Cache-Control', 'no-store');
          void building.then(({ stdout }) => {
            response.writeHead(200, { 'Content-Type': 'text/html; charset=utf-8' }).end(stdout);
          }, error => {
            server.config.logger.error('SDK map: ' + error.message);
            response.writeHead(500).end('Could not generate the SDK map. Check the dev server log.');
          });
          return;
        }
        if (path === '/') request.url = '/design.html' + request.url!.slice(1);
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
