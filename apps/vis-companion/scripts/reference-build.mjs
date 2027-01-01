import { designMetadataPlugin } from './design-metadata.ts';
import { mkdtemp, rm } from 'node:fs/promises';
import { pathToFileURL } from 'node:url';
import { join, resolve } from 'node:path';
import { build } from 'vite';
import tailwindcss from '@tailwindcss/vite';
import * as samples from '../src/test-data/media-sample.ts';
import pkg from '../package.json' with { type: 'json' };

// The static site serves media from its own origin. Emit the gallery fixtures
// as files so the public examples need no data: fetches or blob: media URLs.
function gallerySamples(root) {
  return {
    name: 'gallery-samples',
    enforce: 'pre',
    load(id) {
      if (id !== join(root, 'src/test-data/media-sample.ts')) return;
      return Object.entries(samples).map(([key, value]) => {
        const match = typeof value === 'string' && /^data:(?:audio|video)\/(\w+);base64,(.+)$/.exec(value);
        if (!match) return 'export const ' + key + ' = ' + JSON.stringify(value);
        const ref = this.emitFile({ type: 'asset', name: key + '.' + match[1], source: Buffer.from(match[2], 'base64') });
        return 'export const ' + key + ' = import.meta.ROLLUP_FILE_URL_' + ref;
      }).join(';\n');
    },
  };
}

// Three public documents share one React runtime, one stylesheet and one layout.
// The gallery's examples and source code stay out of the manual's startup path.
export async function buildReferences(outDir) {
  const root = resolve(import.meta.dirname, '..');
  const shared = {
    root, configFile: false, publicDir: false, envFile: false, envPrefix: [], logLevel: 'error',
    resolve: { alias: { '@': join(root, 'src') } },
    define: {
      __VIS_APP_VERSION__: JSON.stringify(pkg.version),
      __VIS_APP_BUILD_NUMBER__: '"reference"',
      __VIS_APP_BUILD_COMMIT__: '"reference"',
    },
  };
  const { output } = await build({
    ...shared, base: './',
    plugins: [designMetadataPlugin(), gallerySamples(root), tailwindcss()],
    build: {
      outDir, emptyOutDir: true, assetsInlineLimit: 0, cssCodeSplit: false,
      license: { fileName: 'licenses.md' },
      rolldownOptions: {
        input: { portal: join(root, 'src/design/main.tsx') },
      },
    },
  });
  const result = {};
  for (const asset of output) {
    if (asset.type === 'chunk' && asset.isEntry) result[asset.name] = asset.fileName;
    if (asset.fileName.endsWith('.css')) result.css = asset.fileName;
  }
  for (const name of ['portal', 'css']) {
    if (!result[name]) throw Error('Missing reference asset: ' + name);
  }
  // Keep the server entry outside the public directory. It only runs during generation.
  const temp = await mkdtemp(join(root, 'node_modules/.vis-prerender-'));
  try {
    await build({
      ...shared,
      build: {
        ssr: join(root, 'src/design/prerender.ts'), outDir: temp,
        rolldownOptions: { output: { entryFileNames: 'prerender.mjs' } },
      },
    });
    const { prerender } = await import(pathToFileURL(join(temp, 'prerender.mjs')));
    return { ...result, prerender };
  } finally {
    await rm(temp, { recursive: true, force: true });
  }
}
