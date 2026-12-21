import { createHash } from 'node:crypto';
import { readFileSync, writeFileSync } from 'node:fs';
import { isAbsolute, relative, resolve } from 'node:path';
import { defineConfig, type Plugin } from 'vite';
import { fontNotices } from './license-font.mjs';
import companion from '../vite.config.ts';

// The same build as release, with a sidecar kept outside the shipping directory.
export default defineConfig(async (env) => {
  const sidecar = process.env.VIS_LICENSE_OUTPUT;
  if (!sidecar || env.command !== 'build' || !['production', 'web', 'export'].includes(env.mode)) {
    throw new Error('Use VIS_LICENSE_OUTPUT with a Companion production, web or export build');
  }
  const config = await companion(env);
  const root = resolve(import.meta.dirname, '..');
  const npmLockSha256 = createHash('sha256').update(readFileSync(resolve(root, 'package-lock.json'))).digest('hex');
  const modules = new Set<string>();
  const workers = new Set<string>();
  const collect = (worker: boolean): Plugin => ({
    name: 'vis-license-inputs',
    // Capture modules before the export plugin folds the JS and CSS into HTML.
    generateBundle: {
      order: 'pre',
      handler(_options, bundle) {
        for (const [name, output] of Object.entries(bundle)) {
          if (worker) workers.add(name);
          if (output.type === 'chunk') {
            for (const id of output.moduleIds) modules.add(id);
            continue;
          }
          if (!output.originalFileNames.length && !/\.(css|html)$/.test(name) && !workers.has(name)) {
            throw new Error(`${name}: generated web asset has no input provenance`);
          }
          for (const id of output.originalFileNames) modules.add(isAbsolute(id) ? id : resolve(root, id));
        }
        // Includes CSS inputs and inlined assets, which do not always get an output file.
        for (const id of this.getModuleIds()) modules.add(id);
      },
    },
  });
  const evidence: Plugin = {
    name: 'vis-license-output',
    enforce: 'post',
    generateBundle: {
      order: 'post',
      handler(_options, bundle) {
        const notices = Object.entries(fontNotices).map(([path, { label }]) => {
          const notice = readFileSync(resolve(root, path, 'LICENSE'), 'utf8');
          return `<details id="${path.split('/').at(-1)}-license"><summary>${label} license</summary><pre>${notice}</pre></details>`;
        }).join('');
        for (const [name, output] of Object.entries(bundle)) {
          if (output.type !== 'asset' || !name.endsWith('.html')) continue;
          output.source = String(output.source).replace('</body>', () =>
            `${notices}</body>`);
        }
      },
    },
    writeBundle(_options, bundle) {
      const files = Object.fromEntries(Object.entries(bundle).map(([name, output]) => [
        name,
        createHash('sha256').update(output.type === 'chunk' ? output.code : output.source).digest('hex'),
      ]));
      // Desktop installers consume the same bundle from another checkout.
      const inputs = [...modules].map((id) => {
        const path = id.replace(/^\0(?=(?:[A-Za-z]:)?[\\/])/, '').split('?')[0];
        return isAbsolute(path) ? `app:${relative(root, path).replaceAll('\\', '/')}` : id;
      });
      writeFileSync(sidecar, JSON.stringify({ mode: env.mode, npmLockSha256, modules: inputs.sort(), files }));
    },
  };
  return {
    ...config,
    plugins: [collect(false), config.plugins, evidence],
    worker: { ...config.worker, plugins: () => [collect(true), ...(config.worker?.plugins?.() ?? [])] },
  };
});
