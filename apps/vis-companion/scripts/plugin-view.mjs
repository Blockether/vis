import { readFileSync } from 'node:fs';
import { join, relative, resolve } from 'node:path';
import tailwindcss from '@tailwindcss/vite';
import { build } from 'vite';
import pkg from '../package.json' with { type: 'json' };

const root = resolve(import.meta.dirname, '..');

// Compile only the plugin entry. Do not load the app, its Vite config or the developer's environment.
export async function pluginView(directory, source) {
  const entry = join(directory, 'web.entry.ts');
  const result = await build({
    root, configFile: false, publicDir: false, envFile: false, envPrefix: [], logLevel: 'error',
    resolve: {
      alias: { '@': join(root, 'src') },
      dedupe: ['react', 'react-dom'],
    },
    define: {
      'process.env.NODE_ENV': '"production"',
      __VIS_APP_VERSION__: JSON.stringify(pkg.version),
      __VIS_APP_BUILD_NUMBER__: '"plugin"',
      __VIS_APP_BUILD_COMMIT__: '"plugin"',
    },
    plugins: [{
      name: 'vis-plugin-view', enforce: 'pre',
      transform(css, path) {
        if (path !== join(root, 'src/index.css')) return;
        const folder = relative(join(root, 'src'), directory).replaceAll('\\', '/');
        return css + '\n@source ' + JSON.stringify(folder + '/**/*.{ts,tsx}') + ';';
      },
      resolveId(path) { if (path === entry) return entry; },
      load(path) { if (path === entry) return source; },
    }, tailwindcss()],
    build: {
      write: false, cssCodeSplit: false, license: { fileName: 'licenses.md' },
      lib: { entry, name: 'VisPlugin', formats: ['iife'] },
      rolldownOptions: { output: { codeSplitting: false } },
    },
  });
  let css = '';
  let notices = '';
  let script = '';
  for (const item of [result].flat().flatMap(build => build.output)) {
    if (item.type === 'chunk' && item.isEntry) script = item.code;
    else if (item.fileName.endsWith('.css')) css += item.source;
    else if (item.fileName === 'licenses.md') notices += item.source;
    else throw Error('Unexpected plugin asset: ' + item.fileName);
  }
  if (css.includes('@font-face')) {
    for (const font of ['jetbrains-mono', 'fira-code']) {
      notices += '\n' + readFileSync(join(root, 'node_modules/@fontsource-variable', font, 'LICENSE'), 'utf8');
    }
  }
  const styles = css ? 'const style=document.createElement("style");style.textContent=' +
    JSON.stringify(css) + ';document.head.append(style);' : '';
  return '/*!\n' + notices.replaceAll('*/', '* /') + '*/\n' + styles + script;
}
