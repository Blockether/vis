import { cp, mkdir, readdir, readFile, rm, symlink, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { execFileSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import { security } from './headers.js';
import { JSDOM } from 'jsdom';
import sharp from 'sharp';
import { origin, metadataHead, sitemap } from './discovery.js';
import { buildPortal } from './references.mjs';
import { buildPythonApi } from './python-api.mjs';
import { manualRedirects } from './manual-redirects.mjs';

const repoRoot = fileURLToPath(new URL('../../', import.meta.url));
const stage = new URL('../../target/docs-runtime-packages/', import.meta.url);
const stagedPackages = fileURLToPath(stage);
// The renderer's page list is a build input. Do not publish it.
const sourceFile = fileURLToPath(new URL('../../target/docs-source.json', import.meta.url));
// Use the runtime packages that `tools/test-env stage` prepared for the runtime lock.
// Without them, the manual has no runtime pages. Link each package into one flat
// directory, so that the renderer and the tests read the same packages.
await rm(stage, { recursive: true, force: true });
await mkdir(stage, { recursive: true });
const store = execFileSync(
  'python3',
  [
    '-c',
    'import sys; sys.path.insert(0, "tools/testenv"); from stage import staged_packages; print(staged_packages() or "")',
  ],
  { cwd: repoRoot, encoding: 'utf8' },
).trim();
if (store) {
  // The store also holds files such as the claims lock. Use only the runtime folders.
  const folders = async (dir) =>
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

const dist = new URL('./dist/', import.meta.url);
await rm(dist, { recursive: true, force: true });
// Use the gateway manual renderer (vis-manual), not a second Markdown implementation.
execFileSync(
  'cargo',
  [
    'run',
    '-q',
    '--bin',
    'vis-manual',
    '--',
    fileURLToPath(dist),
    '--public',
    '--source-json',
    sourceFile,
    '--packages',
    stagedPackages,
  ],
  { cwd: repoRoot, stdio: 'inherit' },
);
const { site, pages, aliases } = JSON.parse(await readFile(sourceFile, 'utf8'));
const attachManual = await buildPortal(dist);
for (const page of pages) {
  const file = new URL(page.slug + '.html', dist);
  const dom = new JSDOM(await readFile(file, 'utf8'));
  const document = dom.window.document;
  document.querySelector('title').remove();
  document.querySelector('meta[name="description"]').remove();
  document.head.insertAdjacentHTML(
    'beforeend',
    metadataHead({
      title: page.title + ' · ' + site.title + ' · Blockether',
      description: page.blurb,
      path: page.slug === 'index' ? '/' : '/' + page.slug + '.html',
      type: 'TechArticle',
      markdown: '/' + page.slug + '.md',
    }),
  );
  attachManual(document);
  await writeFile(file, dom.serialize());
  dom.window.close();
  await writeFile(new URL(page.slug + '.md', dist), page.md);
}
const pythonApi = await buildPythonApi(dist);
await writeFile(
  new URL('sitemap.xml', dist),
  sitemap(['/sitemap-docs.xml', '/sitemap-python-sdk.xml'], true),
);
await writeFile(
  new URL('sitemap-docs.xml', dist),
  sitemap(pages.map((page) => (page.slug === 'index' ? '/' : '/' + page.slug + '.html'))),
);
await writeFile(
  new URL('sitemap-python-sdk.xml', dist),
  sitemap(pythonApi.map((page) => page.path)),
);
await writeFile(
  new URL('robots.txt', dist),
  `User-agent: *\nAllow: /\n\nSitemap: ${origin}/sitemap.xml\n`,
);
await writeFile(
  new URL('llms.txt', dist),
  `# Vis\n\n## Documentation\n\n` +
    pages.map((page) => `- [${page.title}](${origin}/${page.slug}.md): ${page.blurb}\n`).join('') +
    '\n## Python SDK API reference\n\n' +
    pythonApi
      .map((page) => `- [${page.title}](${origin}${page.path}): Generated development API reference.\n`)
      .join('') +
    `\n## Optional\n\n- [Full documentation](${origin}/llms-full.txt)\n`,
);
await writeFile(
  new URL('llms-full.txt', dist),
  '# Vis documentation\n\n' +
    pages.map((page) => `Source: ${origin}/${page.slug}.md\n\n${page.md}`).join('\n\n---\n\n') +
    `\n\nGenerated Python SDK API reference: ${origin}/python-sdk-api/\n`,
);
// Every site icon uses Companion's transparent artwork, including Safari's touch icon.
const companionIcon = await readFile(
  new URL('../vis-companion/public/vis-logo.png', import.meta.url),
);
await writeFile(new URL('vis-logo.png', dist), companionIcon);
await cp(new URL('../vis-companion/public/assets/vis-icon.svg', import.meta.url), new URL('assets/vis-icon.svg', dist));
for (const size of [16, 32, 48, 180, 192, 512]) {
  await sharp(companionIcon)
    .resize(size, size, { fit: 'contain', background: '#00000000' })
    .png()
    .toFile(fileURLToPath(new URL(`${size < 192 ? 'vis-cut' : 'vis-icon'}-${size}.png`, dist)));
}

// Only link previews use opaque, full-resolution artwork.
const logo = await sharp(fileURLToPath(new URL('../../logo.png', import.meta.url)))
  .trim()
  .png()
  .toBuffer();
// Opaque pixels and explicit margins keep link previews legible on client-selected backgrounds.
await sharp(logo)
  .resize(800, 480, { fit: 'contain', background: '#ffffff' })
  .flatten({ background: '#ffffff' })
  .extend({ left: 200, right: 200, top: 75, bottom: 75, background: '#ffffff' })
  .png()
  .toFile(fileURLToPath(new URL('assets/social-preview.png', dist)));
const favicon = await readFile(new URL('vis-cut-32.png', dist));
const ico = Buffer.alloc(22);
ico.writeUInt16LE(1, 2);
ico.writeUInt16LE(1, 4);
ico[6] = 32;
ico[7] = 32;
ico.writeUInt16LE(1, 10);
ico.writeUInt16LE(32, 12);
ico.writeUInt32LE(favicon.length, 14);
ico.writeUInt32LE(22, 18);
await writeFile(new URL('vis-cut.ico', dist), Buffer.concat([ico, favicon]));
// Keep the standard fallback for browsers that request it without a link declaration.
await cp(new URL('vis-cut.ico', dist), new URL('favicon.ico', dist));
await writeFile(
  new URL('vis.webmanifest', dist),
  JSON.stringify({
    name: 'Vis documentation',
    short_name: 'Vis',
    start_url: '/',
    display: 'browser',
    icons: [192, 512].map((size) => ({
      src: `/vis-icon-${size}.png`,
      sizes: `${size}x${size}`,
      type: 'image/png',
    })),
  }),
);
// Each contract schema `$id` is its public URL, so serve the schemas there.
await cp(
  new URL('../../contract/schema/', import.meta.url),
  new URL('schema/', dist),
  { recursive: true },
);
// The OAuth client of Vis has its public URL as its `client_id`: an authorization
// server reads the document there.
await cp(
  new URL('../../contract/oauth/', import.meta.url),
  new URL('oauth/', dist),
  { recursive: true },
);
await writeFile(
  new URL('_headers', dist),
  '/*\n' +
    Object.entries(security)
      .map(([key, value]) => `  ${key}: ${value}\n`)
      .join('') +
    '  Cache-Control: public, max-age=0, must-revalidate\n',
);
// Serve / and explicit .html URLs without redirecting the home page.
// The app setup guide is now part of Quickstart, and the guides to control and export
// sessions are now part of Sessions. The HTTP API basics page is removed, so its bookmarks
// open the home page, which links the OpenAPI document. The
// motivation, token and prompt pages are renamed to Rationale, Context management and Project
// instructions. Each python-<topic> and http-<topic> pair is now one <topic>-api page. Keep
// bookmarks working.
await writeFile(
  new URL('_redirects', dist),
  '/ /index.html 200\n/gateway /quickstart.html 301\n/gateway.html /quickstart.html 301\n/gateway.md /quickstart.md 301\n' +
    '/sdk /sdk/ 301\n/sdk/ /sdk/index.html 200\n/design /design/ 301\n/design/ /design/index.html 200\n' +
    '/queue-and-cancel /sessions.html 301\n/queue-and-cancel.html /sessions.html 301\n' +
    '/queue-and-cancel.md /sessions.md 301\n/exporting-sessions /sessions.html 301\n' +
    '/exporting-sessions.html /sessions.html 301\n/exporting-sessions.md /sessions.md 301\n' +
    '/http-api / 301\n/http-api.html / 301\n/http-api.md /index.md 301\n' +
    '/motivation /rationale.html 301\n/motivation.html /rationale.html 301\n' +
    '/motivation.md /rationale.md 301\n' +
    '/token-optimization /context-management.html 301\n' +
    '/token-optimization.html /context-management.html 301\n' +
    '/token-optimization.md /context-management.md 301\n' +
    '/context-and-prompts /project-instructions.html 301\n' +
    '/context-and-prompts.html /project-instructions.html 301\n' +
    '/context-and-prompts.md /project-instructions.md 301\n' +
    '/python-sdk-api /python-sdk-api/blockether/vis.html 301\n' +
    '/python-sdk-api/ /python-sdk-api/blockether/vis.html 301\n' +
    '/python-sessions /sessions-api.html 301\n/python-sessions.html /sessions-api.html 301\n' +
    '/python-sessions.md /sessions-api.md 301\n' +
    '/http-sessions /sessions-api.html 301\n/http-sessions.html /sessions-api.html 301\n' +
    '/http-sessions.md /sessions-api.md 301\n' +
    '/python-context-management /context-management-api.html 301\n/python-context-management.html /context-management-api.html 301\n' +
    '/python-context-management.md /context-management-api.md 301\n' +
    '/http-context-management /context-management-api.html 301\n/http-context-management.html /context-management-api.html 301\n' +
    '/http-context-management.md /context-management-api.md 301\n' +
    '/python-project-instructions /project-instructions-api.html 301\n/python-project-instructions.html /project-instructions-api.html 301\n' +
    '/python-project-instructions.md /project-instructions-api.md 301\n' +
    '/http-project-instructions /project-instructions-api.html 301\n/http-project-instructions.html /project-instructions-api.html 301\n' +
    '/http-project-instructions.md /project-instructions-api.md 301\n' +
    '/python-council /council-api.html 301\n/python-council.html /council-api.html 301\n' +
    '/python-council.md /council-api.md 301\n' +
    '/http-council /council-api.html 301\n/http-council.html /council-api.html 301\n' +
    '/http-council.md /council-api.md 301\n' +
    '/python-automations /automations-api.html 301\n/python-automations.html /automations-api.html 301\n' +
    '/python-automations.md /automations-api.md 301\n' +
    '/http-automations /automations-api.html 301\n/http-automations.html /automations-api.html 301\n' +
    '/http-automations.md /automations-api.md 301\n' +
    '/python-configuration /configuration-api.html 301\n/python-configuration.html /configuration-api.html 301\n' +
    '/python-configuration.md /configuration-api.md 301\n' +
    '/http-configuration /configuration-api.html 301\n/http-configuration.html /configuration-api.html 301\n' +
    '/http-configuration.md /configuration-api.md 301\n' +
    manualRedirects({
      'extension-api': 'plugin-api',
      'extension-design': 'plugin-design',
      'extension-development': 'plugin-development',
      'extension-packages': 'plugin-packages',
      'extension-troubleshooting': 'plugin-troubleshooting',
      'provider-extensions': 'provider-plugins',
      ...aliases,
    }),
);
// A mismatch must fail the build, not silently introduce another theme.
const source = await readFile(
  new URL('../../resources/vis-docs/assets/theme.css', import.meta.url),
);
const output = await readFile(new URL('assets/theme.css', dist));
if (!source.equals(output)) throw new Error('Documentation stylesheet differs');
