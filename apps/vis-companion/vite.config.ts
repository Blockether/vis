import { designMetadataPlugin } from './scripts/design-metadata.ts';
import { readFileSync } from 'node:fs';
import { resolve } from 'node:path';
import { constants, deflateRawSync } from 'node:zlib';
import tailwindcss from '@tailwindcss/vite';
import react from '@vitejs/plugin-react';
import { defineConfig, searchForWorkspaceRoot, type IndexHtmlTransformContext, type Plugin, type PreviewServer, type ViteDevServer } from 'vite';
import { componentCheck } from './scripts/component-lint.ts';
import { designRequest, designServer } from './scripts/design-server';
import pkg from './package.json' with { type: 'json' };
import {
  devConnectionStorageScript,
  discoverDevGatewayConnections,
  prependHeadScript,
  sameOriginConnectionStorageScript,
  scriptLiteral,
} from './scripts/dev-gateway.ts';
import { browserScript, browserSource } from './scripts/browser-script.ts';
import { companionBuildInfo } from './scripts/build-info.ts';
import { REACT_COMPILER } from './scripts/react-compiler.ts';
import { brandFault } from './src/lib/brand-record.ts';
import type { WebBrand } from './src/lib/wire.generated.ts';

const buildInfo = companionBuildInfo();
/**
 * The white label of this build: the JSON file that `VIS_WEB_BRAND` names, with the
 * rules of `web_brand` in the gateway contract. A brand that breaks a rule stops the build.
 */
function buildBrand(): WebBrand | null {
  const file = process.env.VIS_WEB_BRAND;
  if (!file) return null;
  const brand: unknown = JSON.parse(readFileSync(resolve(file), 'utf8'));
  const fault = brandFault(brand);
  if (fault) throw new Error(`VIS_WEB_BRAND ${file}: ${fault}`);
  return brand as WebBrand;
}
const escapeHtml = (text: string) =>
  text.replaceAll('&', '&amp;').replaceAll('<', '&lt;').replaceAll('>', '&gt;').replaceAll('"', '&quot;');
// `vite build --mode export` writes the HTML transcript export template (`transcript-export.html`)
// beside the web bundle. The engine copies that one file and writes a session's JSON into it, so
// the page must hold all its code, styles and fonts: an export opens without a gateway or network.
const EXPORT_PAGE = 'transcript-export.html';
// The code of the export page is raw DEFLATE in base64, in one element: it is most of a small
// export, and a third of its size this way. The loader inflates it and runs it as the module.
// The styles stay inline, so the first frame of the page already has its colors.
const EXPORT_CODE_ID = 'vis-app-code';
const EXPORT_CODE_LOADER = [
  `const packed = document.getElementById('${EXPORT_CODE_ID}').textContent;`,
  'const bytes = Uint8Array.from(atob(packed), (char) => char.charCodeAt(0));',
  "const inflated = new Blob([bytes]).stream().pipeThrough(new DecompressionStream('deflate-raw'));",
  "const app = document.createElement('script');",
  "app.type = 'module';",
  'app.textContent = await new Response(inflated).text();',
  'document.head.append(app);',
].join('\n');
function inlineExportPage(): Plugin {
  return {
    name: 'vis-export-single-file',
    apply: 'build',
    enforce: 'post',
    generateBundle(_options, bundle) {
      const page = bundle[EXPORT_PAGE];
      if (!page || page.type !== 'asset') throw new Error(`export build: ${EXPORT_PAGE} is missing`);
      let html = String(page.source);
      for (const [name, file] of Object.entries(bundle)) {
        if (file.type === 'chunk' && file.isEntry) {
          // Module scripts run after the parse, as the external file did. Base64 holds no `<`.
          const packed = deflateRawSync(file.code, { level: constants.Z_BEST_COMPRESSION }).toString('base64');
          html = html.replace(
            new RegExp(`<script type="module" crossorigin src="[^"]*${name}"></script>`),
            () =>
              `<script type="application/octet-stream" id="${EXPORT_CODE_ID}">${packed}</script>` +
              `<script type="module">${EXPORT_CODE_LOADER}</script>`,
          );
          delete bundle[name];
        } else if (file.type === 'asset' && name.endsWith('.css')) {
          html = html.replace(new RegExp(`<link rel="stylesheet" crossorigin href="[^"]*${name}">`), () => `<style>${String(file.source)}</style>`);
          delete bundle[name];
        }
      }
      const left = Object.keys(bundle).filter((name) => name !== EXPORT_PAGE);
      if (left.length > 0 || /<script[^>]+src=|<link[^>]+stylesheet/.test(html)) {
        throw new Error(`export build: files are not inlined: ${left.join(', ')}`);
      }
      // The standalone export travels without the public assets.
      const notices = readFileSync(resolve(import.meta.dirname, 'public/THIRD_PARTY_NOTICES.txt'), 'utf8');
      page.source = html.replace('</head>', () => `<!--
${notices}
-->
</head>`);
    },
  };
}
// KaTeX names each font in three formats, and a build copies all of them. Each browser that
// runs the app reads WOFF2, so the two older formats only make the release and an export bigger.
function katexFonts(): Plugin {
  return {
    name: 'vis-katex-woff2',
    enforce: 'pre',
    transform: {
      filter: { id: /katex(\.min)?\.css$/ },
      handler: (css) => css.replace(/,url\([^)]*\) format\("(?:woff|truetype)"\)/g, ''),
    },
  };
}
// The dev page imports only Vite's client here, never the app, so it runs when the app cannot.
const DEV_BLANK_PAGE_RECOVERY = [
  "import { createHotContext } from '/@vite/client';",
  "const hot = createHotContext('/@vis/blank-page-recovery');",
  "hot.on('vite:beforeUpdate', () => {",
  "  if (document.getElementById('root')?.childElementCount === 0) location.reload();",
  '});',
].join('\n');
// https://vite.dev/config/
export default defineConfig(async ({ command, mode }) => {
  // The transcript export is a document of a session, not the app: it keeps the Vis look.
  const brand = mode === 'export' ? null : buildBrand();
  // VIS_DEV_AT_GATEWAY=1: a proxy shows this dev server at the address of a gateway, also to other
  // devices. The page then gets no token, and the machines that a browser has saved stay.
  const atGateway = command === 'serve' && process.env.VIS_DEV_AT_GATEWAY === '1';
  const devGateways = command === 'serve' && !atGateway ? await discoverDevGatewayConnections() : [];
  if (command === 'serve' && !atGateway) {
    console.info(
      devGateways.length > 0
        ? `[vis] auto-connecting ${devGateways.length} local gateway${devGateways.length === 1 ? '' : 's'}`
        : '[vis] no live local gateway found; starting unpaired',
    );
  }

  return {
    // The app stamps its release version on every gateway request and shows it
    // on the version-mismatch screen. package.json is only a MIRROR of the
    // workspace version in the repo-root Cargo.toml (stamped by `scripts/version.mjs`, run from
    // `prebuild`/`predev` and every release script) so app and gateway ship the
    // same number.
    define: {
      __VIS_APP_VERSION__: JSON.stringify(pkg.version),
      __VIS_APP_BUILD_NUMBER__: JSON.stringify(buildInfo.buildNumber),
      __VIS_APP_BUILD_COMMIT__: JSON.stringify(buildInfo.commit),
    },
    // `@/` is `src/`, the alias that `components.json` gives to shadcn/ui.
    resolve: { alias: { '@': resolve(import.meta.dirname, 'src') } },
    // `vite build --mode web` is the bundle a gateway serves from its own root
    // (`vis-agent web`, attached to every release as vis-web.tar.gz). It gets its
    // own folder so it never mixes with the Capacitor build in `dist/`.
    // `--mode perf` (`npm run perf`) is the released bundle with the memory overlay on:
    // React's production build, left unminified with source maps so the overlay and
    // heap snapshots name the app's own functions.
    build:
      mode === 'perf'
        ? { outDir: 'dist-perf', minify: false, sourcemap: true }
        : mode === 'export'
          ? {
              outDir: 'dist-web',
              // `build:web` writes the web bundle first; the export page joins it.
              emptyOutDir: false,
              assetsInlineLimit: () => true,
              cssCodeSplit: false,
              modulePreload: false,
              copyPublicDir: false,
              rolldownOptions: {
                input: resolve(import.meta.dirname, EXPORT_PAGE),
                output: { codeSplitting: false },
              },
            }
          : { outDir: mode === 'web' ? 'dist-web' : 'dist' },
    ...(mode === 'export' ? { base: './' } : {}),
    // The preview page carries the same bearer tokens as the dev page: loopback only.
    preview: { host: '127.0.0.1', port: 5274 },
    plugins: [
      componentCheck(),
      designServer(),
      designMetadataPlugin(),
      katexFonts(),
      mode !== 'export' && {
        name: 'vis-browser-script',
        buildStart() {
          if (command !== 'build') return;
          this.addWatchFile(browserSource);
          this.emitFile({
            type: 'asset', fileName: 'vis-browser.js', originalFileName: browserSource, source: browserScript(),
          });
        },
        configureServer(server: ViteDevServer) {
          server.middlewares.use('/vis-browser.js', (_request, response) => {
            response.setHeader('Content-Type', 'text/javascript; charset=utf-8');
            response.end(browserScript());
          });
        },
      },
      {
        // Every edit to a module without a hot boundary reloads the dev page. A reload
        // that lands mid-edit (a syntax error, an import of an export that is not
        // written yet) leaves `#root` empty, and the module graph never loaded, so the
        // fixed file has nothing to hot-update. The next change starts the page again.
        name: 'vis-dev-blank-page-recovery',
        apply: 'serve',
        transformIndexHtml() {
          return [
            {
              tag: 'script',
              attrs: { type: 'module' },
              children: DEV_BLANK_PAGE_RECOVERY,
              injectTo: 'head' as const,
            },
          ];
        },
      },
      {
        name: 'vis-dev-gateway-autoconnect',
        apply: 'serve',
        transformIndexHtml(_: string, context: IndexHtmlTransformContext) {
          if (designRequest.getStore() || context.path !== '/index.html') return [];
          const children = atGateway ? sameOriginConnectionStorageScript() : devConnectionStorageScript(devGateways);
          return children ? [{ tag: 'script', children, injectTo: 'head-prepend' as const }] : [];
        },
      },
      {
        // `vite preview` has no HTML transform, so the preview server seeds the same
        // connections into each page response itself.
        name: 'vis-preview-gateway-autoconnect',
        configurePreviewServer(server: PreviewServer) {
          if (devGateways.length === 0) return;
          const script = devConnectionStorageScript(devGateways);
          const page = resolve(server.config.root, server.config.build.outDir, 'index.html');
          server.middlewares.use((request, response, next) => {
            const path = (request.url ?? '/').split('?')[0];
            if (request.method !== 'GET' || (path !== '/' && path !== '/index.html')) return next();
            response.setHeader('Content-Type', 'text/html; charset=utf-8');
            response.setHeader('Cache-Control', 'no-store');
            response.end(prependHeadScript(readFileSync(page, 'utf8'), script));
          });
        },
      },
      {
        // Only the gateway-served bundle knows its origin is a gateway. Capacitor
        // builds run on `https://localhost` and must never save that as a machine.
        name: 'vis-gateway-same-origin',
        apply: 'build',
        transformIndexHtml() {
          const children = mode === 'web' ? sameOriginConnectionStorageScript() : '';
          return children ? [{ tag: 'script', children, injectTo: 'head-prepend' as const }] : [];
        },
      },
      {
        // The page carries the build brand before the bundle loads: the title and the
        // tab icon as markup, the record itself for `index.html` and `brand.ts`.
        name: 'vis-web-brand',
        transformIndexHtml(html: string) {
          if (!brand) return html;
          const { name, logo } = brand;
          return {
            html: html
              .replace('<title>Vis</title>', () => `<title>${escapeHtml(name ?? 'Vis')}</title>`)
              .replace('<link rel="icon" type="image/png" href="/vis-logo.png" />', (icon) =>
                logo ? `<link rel="icon" href="${escapeHtml(logo)}" />` : icon,
              )
              .replace('<link rel="apple-touch-icon" href="/assets/apple-touch-icon.png" />', (icon) =>
                logo ? `<link rel="apple-touch-icon" href="${escapeHtml(logo)}" />` : icon,
              ),
            tags: [
              {
                tag: 'script',
                children: `window.__VIS_BRAND__ = ${scriptLiteral(brand)};`,
                injectTo: 'head-prepend' as const,
              },
            ],
          };
        },
      },
      ...(mode === 'export' ? [inlineExportPage()] : []),
      react({ compiler: REACT_COMPILER }),
      tailwindcss(),
    ],
    optimizeDeps: {
      // Pre-bundle Prism + its language components together at startup so a
      // lazy cold re-optimize can't reload them out of dependency order
      // (prism-tsx extends prism-typescript + prism-jsx and crashes if they
      // haven't executed first).
      include: [
        'prismjs',
        'prismjs/components/prism-bash',
        'prismjs/components/prism-clojure',
        'prismjs/components/prism-css',
        'prismjs/components/prism-diff',
        'prismjs/components/prism-java',
        'prismjs/components/prism-json',
        'prismjs/components/prism-markdown',
        'prismjs/components/prism-python',
        'prismjs/components/prism-typescript',
        'prismjs/components/prism-jsx',
        'prismjs/components/prism-tsx',
        'prismjs/components/prism-yaml',
      ],
    },
    server: {
      // The injected bearer tokens make the dev page privileged. Keep the default
      // on loopback; a deliberate CLI --host may still override it.
      host: '127.0.0.1',
      port: 5273,
      // The reference layout reads these two public fonts from the manual.
      fs: { allow: [searchForWorkspaceRoot(import.meta.dirname), resolve(import.meta.dirname, '../../resources/vis-docs/assets/fonts')] },
      // The first transform of the app takes about a second, so the server does it at start.
      // The session screen loads after the list, and the first click must not wait for it.
      warmup: { clientFiles: ['./src/main.tsx', './src/scenes/Session/SessionScreen.tsx'] },
    },
  };
});
