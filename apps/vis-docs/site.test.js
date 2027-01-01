import { expect, test } from 'vitest';
import { copyFileSync, existsSync, mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { createHash } from 'node:crypto';
import Ajv from 'ajv/dist/2020.js';
import { JSDOM } from 'jsdom';
import { security } from './headers.js';
import { createTestHarness } from 'wrangler';
import sharp from 'sharp';
import { manualRedirects } from './manual-redirects.mjs';
import { installerPath } from '../vis-companion/scripts/version.mjs';

const htmlFiles = readdirSync('dist').filter((file) => file.endsWith('.html'));
test('the site schema covers the manual navigation and rejects unknown site settings', () => {
  const schema = JSON.parse(readFileSync('../../contract/schema/docs-site.json', 'utf8'));
  const site = JSON.parse(readFileSync('../../resources/vis-docs/site.json', 'utf8'));
  const validate = new Ajv({ validateFormats: false, strictRequired: false }).compile(schema);
  expect(validate(site), JSON.stringify(validate.errors)).toBe(true);
  expect(validate({ ...site, site: { ...site.site, unknown: true } })).toBe(false);
});
test('Getting Started links to real steps and keeps advanced guides reachable', () => {
  const home = new JSDOM(readFileSync('dist/index.html', 'utf8'));
  const start = new JSDOM(readFileSync('dist/quickstart.html', 'utf8'));
  try {
    const nav = home.window.document.querySelector('nav[aria-label="Manual sections"]');
    const gettingStarted = [...nav.children].slice(0, 4);
    expect(gettingStarted.map(row => row.querySelector('a').textContent)).toEqual([
      'Overview', 'Installation', 'First session', 'Connect Companion',
    ]);
    expect(nav.children[4].querySelector('h2').textContent).toBe('Use Vis');
    expect(nav.querySelector('a[href="plugin-packages.html"]').textContent).toBe('Install plugins');
    for (const step of nav.querySelectorAll('a[href^="quickstart.html#"]')) {
      const [page, id] = step.getAttribute('href').split('#');
      expect(page).toBe('quickstart.html');
      expect(start.window.document.getElementById(id)?.tagName).toBe('H2');
    }
    expect(nav.querySelector('a[href="python-sdk.html"]')).not.toBeNull();
  } finally {
    home.window.close();
    start.window.close();
  }
});

test('the manual, plugin reference and design system share the reference layout', () => {
  for (const [file, section] of [['index.html', 'docs'], ['sdk/index.html', 'sdk'], ['design/index.html', 'design']]) {
    const dom = new JSDOM(readFileSync('dist/' + file, 'utf8'));
    const doc = dom.window.document;
    try {
      expect(doc.documentElement.dataset.reference, file).toBe(section);
      const links = [...doc.querySelectorAll('[data-reference-links] a')];
      expect(links.map(link => link.textContent)).toEqual(['Docs', 'Plugin SDK', 'Design System']);
      expect(doc.querySelector('script[type="module"][data-reference-entry]')?.src).toMatch(/reference\//);
      expect(doc.querySelector('script:not([src]):not([type="application/ld+json"]):not([type="application/json"])')).toBeNull();
      expect(doc.querySelector('link[data-reference-style]')?.href).toMatch(/reference\//);
      if (section === 'sdk') expect(JSON.parse(doc.querySelector('#catalog').textContent).routes.length).toBeGreaterThan(100);
    } finally { dom.window.close(); }
  }
});

test('the plugin guide distinguishes gateway panels and pinned Git sources', () => {
  const guide = readFileSync('dist/plugin-packages.md', 'utf8');
  for (const command of [
    'vis-agent plugin install ./notice.visplugin --trust',
    'vis-agent plugin update ./notice.visplugin --trust',
    'vis-agent plugin install https://example.org/notice.visplugin --trust',
    'vis-agent plugin update https://example.org/notice.visplugin --trust',
    'vis-agent plugin install https://example.org/plugins/notice --trust',
    'vis-agent plugin install https://example.org/notice.json --trust',
    'vis-agent plugin update https://example.org/notice.json --trust',
    'vis-agent plugin list --panel',
    'vis-agent plugin remove notice --panel',
  ]) expect(guide).toContain(command);
  expect(guide).toMatch(/vis-agent plugin install example\/greeting\s+--revision [0-9a-f]{40} --trust/);
  expect(guide).toContain('--sha256 DIGEST');
  expect(guide).not.toContain('--version');
  expect(guide).not.toContain('version: latest');
  expect(guide).toContain('\nplugins:\n');
  expect(guide).toContain('\nplugin_artifact_limits:\n');
  expect(readFileSync('dist/plugin-api.md', 'utf8')).toContain('`vis.plugins`');
  const full = readFileSync('dist/llms-full.txt', 'utf8');
  expect(full).not.toMatch(/vis(?:-agent)? (?:ext|extension) (?:install|list|remove|update|sync|versions)\b/);
  expect(full).not.toContain('vis.blockether.com/extensions/');
});

const stage = '../../target/docs-runtime-packages';
const runtimePages = readdirSync(stage).flatMap((dir) => {
  const manifest = JSON.parse(readFileSync(`${stage}/${dir}/vis-runtime.json`, 'utf8'));
  return (manifest.docs?.pages ?? []).map((page) => ({
    ...page,
    handle: `runtime.${manifest.id}.${page.slug}`,
  }));
});

// build.mjs links the staged packages here. Without a stage the manual has no runtime pages.
test.skipIf(runtimePages.length === 0)('the staged packages supply the public runtime manuals', () => {
  expect(runtimePages.length).toBeGreaterThanOrEqual(3);
  const source = JSON.parse(readFileSync('../../target/docs-source.json', 'utf8'));
  const home = new JSDOM(readFileSync('dist/index.html', 'utf8'));
  try {
    const nav = home.window.document.querySelector('nav[aria-label="Manual sections"]');
    const section = [...nav.querySelectorAll('h2')].find(
      (heading) => heading.textContent === 'Runtime manuals',
    );
    expect(section).toBeDefined();
    for (const { handle, title, blurb, label } of runtimePages) {
      const page = source.pages.find(({ slug }) => slug === handle);
      expect(page).toMatchObject({ title, blurb, section: 'Runtime manuals' });
      expect(htmlFiles).toContain(`${handle}.html`);
      expect(readFileSync(`dist/${handle}.md`, 'utf8')).toBe(page.md);
      expect(nav.querySelector(`a[href="${handle}.html"]`).textContent).toBe(label ?? title);
    }
  } finally {
    home.window.close();
  }
});

test.skipIf(runtimePages.length === 0)('static assets redirect old manual aliases to dotted pages without a fragment', async ({ onTestFailed }) => {
  const slug = runtimePages[0].handle;
  const root = mkdtempSync(join(tmpdir(), 'vis-docs-redirect-'));
  const site = createTestHarness({
    workers: [{
      config: {
        name: 'runtime-manual-redirect',
        compatibility_date: '2026-02-01',
        assets: { directory: root, html_handling: 'none' },
      },
    }],
  });
  onTestFailed(() => site.debug());
  try {
    for (const ext of ['html', 'md']) copyFileSync(`dist/${slug}.${ext}`, join(root, `${slug}.${ext}`));
    // The current pins declare no aliases. Use one old slug with the real asset router.
    writeFileSync(join(root, '_redirects'), manualRedirects({ 'old-manual': slug }));
    await site.listen();
    for (const [suffix, target] of [['', 'html'], ['.html', 'html'], ['.md', 'md']]) {
      const response = await site.fetch(`/old-manual${suffix}`, { redirect: 'manual' });
      await response.arrayBuffer();
      expect(response.status).toBe(301);
      const location = new URL(response.headers.get('location'), 'https://gateway.example.com');
      expect(location.pathname).toBe(`/${slug}.${target}`);
      expect(location.hash).toBe('');
    }
  } finally {
    await site.close();
    rmSync(root, { force: true, recursive: true });
  }
});
test('the canonical renderer builds documentation, with one exact CSS and no inline executables', () => {
  expect(htmlFiles.length).toBeGreaterThan(10);
  expect(
    readFileSync('dist/assets/theme.css').equals(
      readFileSync('../../resources/vis-docs/assets/theme.css'),
    ),
  ).toBe(true);
  expect(readdirSync('dist/assets').filter(name => name.endsWith('.js'))).toEqual([]);
  const entry = new JSDOM(readFileSync('dist/design/index.html', 'utf8')).window.document
    .querySelector('script[data-reference-entry]').getAttribute('src').replace(/^\.\.\//, '');
  for (const file of htmlFiles) {
    const dom = new JSDOM(readFileSync('dist/' + file, 'utf8'), {
      url: 'https://gateway.example.com/' + file,
    });
    try {
      const document = dom.window.document;
      expect(
        document.querySelector(
          'style, script:not([src]):not([type="application/ld+json"]), [onclick]',
        ),
        file,
      ).toBeNull();
      const start = document.head.querySelector('script[data-manual-start]');
      expect(start?.getAttribute('src')).toBe('manual-start.js');
      expect(start.matches('[async], [defer], [type="module"]')).toBe(false);
      expect(document.head.querySelector('[data-reference-style]').media).toBe('');
      expect(document.querySelector('header.top, .shell, link[href="assets/theme.css"]')).toBeNull();
      const layout = document.querySelector('#root[data-prerendered] > [data-reference-layout="docs"]');
      expect(layout.querySelector('header h1').textContent).toBe('Docs');
      expect(layout.querySelector('main article.content h1')).not.toBeNull();
      expect(layout.querySelectorAll('main .foot')).toHaveLength(1);
      expect([...document.querySelectorAll('script[src]')].map(script => script.getAttribute('src'))).toEqual(['manual-start.js', entry]);
      for (const node of document.querySelectorAll('a[href], link[href], script[src], img[src]')) {
        const url = new URL(
          node.getAttribute('href') || node.getAttribute('src'),
          dom.window.location.href,
        );
        if (url.origin !== 'https://gateway.example.com') continue;
        expect(
          existsSync('dist' + (url.pathname === '/' ? '/index.html' : url.pathname)),
          file + ': ' + url.pathname,
        ).toBe(true);
      }
    } finally {
      dom.window.close();
    }
  }
});

test('the manual search index covers every page and answers with reachable anchors', () => {
  const index = JSON.parse(readFileSync('dist/assets/search.json', 'utf8'));
  const slugs = new Set(htmlFiles.map((file) => file.replace(/\.html$/, '')));
  const covered = new Set(index.pages.map((entry) => entry.href.split('#')[0].replace(/\.html$/, '')));
  for (const slug of slugs) expect(covered.has(slug), slug).toBe(true);
  expect(index.pages.length).toBeGreaterThan(htmlFiles.length);
  const pages = new Map();
  for (const entry of index.pages) {
    const [file, anchor] = entry.href.split('#');
    if (!pages.has(file)) pages.set(file, readFileSync('dist/' + file, 'utf8'));
    if (anchor) expect(pages.get(file).includes(`id="${anchor}"`), entry.href).toBe(true);
  }
  const dom = new JSDOM(readFileSync('dist/index.html', 'utf8'));
  try {
    expect(
      dom.window.document.querySelector('header #reference-search input[type="search"]'),
    ).not.toBeNull();
  } finally {
    dom.window.close();
  }
});

test('Quickstart is the only app setup guide in the published indexes', () => {
  expect(htmlFiles).not.toContain('gateway.html');
  expect(existsSync('dist/gateway.md')).toBe(false);
  for (const file of ['sitemap-docs.xml', 'llms.txt', 'llms-full.txt']) {
    expect(readFileSync(`dist/${file}`, 'utf8'), file).not.toMatch(/\/gateway\.(?:html|md)/);
  }
  const dom = new JSDOM(readFileSync('dist/quickstart.html', 'utf8'));
  try {
    for (const anchor of ['connecting-the-companion-app', 'pair-a-phone', 'gateway-reference']) {
      expect(dom.window.document.getElementById(anchor), anchor).not.toBeNull();
    }
    expect(dom.window.document.querySelector('a[href="gateway.html"]')).toBeNull();
  } finally {
    dom.window.close();
  }
});

test('Documentation diagrams are accessible, self-contained and match their Mermaid sources', () => {
  const font = readFileSync('../../resources/vis-docs/assets/fonts/jetbrains-mono.woff2').toString(
    'base64',
  );
  for (const name of ['council-messages', 'council-modules', 'execution-model', 'improvement-loop']) {
    const source = readFileSync(`dist/assets/diagrams/${name}.mmd`);
    const svg = readFileSync(`dist/assets/diagrams/${name}.svg`, 'utf8');
    expect(source).toEqual(readFileSync(`../../resources/vis-docs/assets/diagrams/${name}.mmd`));
    expect(svg).toBe(readFileSync(`../../resources/vis-docs/assets/diagrams/${name}.svg`, 'utf8'));
    const dom = new JSDOM(svg, {
      contentType: 'image/svg+xml',
      url: `https://gateway.example.com/assets/diagrams/${name}.svg`,
    });
    try {
      const image = dom.window.document.documentElement;
      expect(image.getAttribute('data-source-sha256')).toBe(
        createHash('sha256').update(source).digest('hex'),
      );
      for (const attribute of ['aria-labelledby', 'aria-describedby']) {
        const label = dom.window.document.getElementById(image.getAttribute(attribute));
        expect(label?.textContent.length).toBeGreaterThan(20);
      }
      if (name === 'execution-model') expect(image.textContent.includes('plugin functions')).toBe(true);
      expect(dom.window.document.querySelectorAll('script, foreignObject, image').length).toBe(0);
      expect(svg).toContain(`data:font/woff2;base64,${font}`);
      expect(svg).not.toMatch(/(?:href|src)="https?:/);
    } finally {
      dom.window.close();
    }
  }
});

test('the static upload contains only public output and the same security policy', () => {
  const output = readdirSync('dist', { recursive: true });
  expect(
    output.some((file) =>
      /(^|\/)(?:[^/]*fixture[^/]*|schema\.sql|wrangler[^/]*|\.?deployment[^/]*|package(?:-lock)?\.json|node_modules|\.env[^/]*|\.vars[^/]*)$/.test(
        file,
      ),
    ),
  ).toBe(false);
  const headers = readFileSync('dist/_headers', 'utf8');
  expect(headers).toContain("script-src 'self';");
  expect(headers).toContain("connect-src 'self';");
  expect(headers).toContain("frame-src 'none';");
  for (const [key, value] of Object.entries(security))
    expect(headers).toContain(`${key}: ${value}`);
});

test('desktop badge headings match the mobile font height and top inset', async () => {
  // The desktop badges previously used larger type positioned above the mobile headings.
  const headings = {};
  const titles = [];
  for (const name of ['testflight', 'google-play', 'macos', 'linux', 'windows']) {
    const image = sharp(`../../resources/vis-docs/assets/install-${name}.png`);
    const { data, info } = await image
      .clone()
      .extract({ left: 150, top: 3, width: 519, height: 81 })
      .removeAlpha()
      .raw()
      .toBuffer({ resolveWithObject: true });
    const rows = [];
    for (let y = 0; y < info.height; y++) {
      for (let x = 0; x < info.width; x++) {
        const offset = (y * info.width + x) * info.channels;
        if (data[offset] > 200 && data[offset + 1] > 200 && data[offset + 2] > 200) {
          rows.push(y + 3);
          break;
        }
      }
    }
    headings[name] = [rows[0], rows.at(-1)];
    if (!['testflight', 'google-play'].includes(name)) {
      // Allow glyph overshoot plus one raster pixel (1/3 CSS px) of antialiasing.
      for (const edge of [0, 1]) {
        const reference = [headings.testflight[edge], headings['google-play'][edge]];
        expect(headings[name][edge], `${name}: heading edge ${edge}`).toBeGreaterThanOrEqual(
          Math.min(...reference) - 1,
        );
        expect(headings[name][edge], `${name}: heading edge ${edge}`).toBeLessThanOrEqual(
          Math.max(...reference) + 1,
        );
      }
      titles.push(
        await image
          .extract({ left: 150, top: 84, width: 519, height: 81 })
          .removeAlpha()
          .raw()
          .toBuffer(),
      );
    }
  }
  expect(titles[1]).toEqual(titles[0]);
  expect(titles[2]).toEqual(titles[0]);
});

test('desktop badges download the current release installers in the documentation', () => {
  const release = `https://github.com/Blockether/vis/${installerPath()}`;
  const installers = {
    windows: `${release}-windows-x64.msi`,
    macos: `${release}-macos-universal.dmg`,
    linux: `${release}-linux-x64.AppImage`,
  };
  for (const file of ['../../resources/vis-docs/quickstart.md']) {
    const source = readFileSync(file, 'utf8');
    const dom = new JSDOM(source);
    try {
      for (const [platform, url] of Object.entries(installers)) {
        const badge = dom.window.document.querySelector(`a.store-${platform}`);
        expect(badge?.getAttribute('href'), `${file}: ${platform}`).toBe(url);
        expect(badge?.querySelector('img'), `${file}: ${platform}`).not.toBeNull();
      }
      expect(source, file).toContain(`](${release}-linux-arm64.AppImage)`);
      expect(source, file).toContain('](https://github.com/Blockether/vis/releases/latest)');
    } finally {
      dom.window.close();
    }
  }
});

test('the static site exports sharp store badges without allowing inline scripts', () => {
  for (const name of ['testflight', 'google-play', 'windows', 'macos', 'linux']) {
    const badge = readFileSync(`dist/assets/install-${name}.png`);
    expect(badge).toEqual(readFileSync(`../../resources/vis-docs/assets/install-${name}.png`));
    expect([badge.readUInt32BE(16), badge.readUInt32BE(20)]).toEqual([672, 168]);
  }
  const policy = security['Content-Security-Policy'];
  expect(policy.match(/img-src([^;]*)/)[1]).toContain("'self'");
  for (const directive of ['script-src', 'style-src']) {
    const sources = policy.match(new RegExp(directive + '([^;]*)'))[1];
    expect(sources).not.toContain('data:');
    expect(sources).not.toContain('unsafe-inline');
  }
});
test('Wrangler serves the home page, HTML paths and assets with production routing and headers', async ({
  onTestFailed,
}) => {
  const site = createTestHarness({ workers: [{ configPath: './wrangler.jsonc' }] });
  onTestFailed(() => site.debug());
  try {
    await site.listen();
    for (const path of [
      '/',
      '/index.html',
      '/quickstart.html',
      '/sdk/',
      '/design/',
      '/manual-start.js',
      '/assets/fonts/faces.css',
      '/assets/article.css',
      '/assets/vis-icon.svg',
      '/assets/search.json',
      '/assets/theme.css',
      '/assets/fonts/jetbrains-mono.woff2',
      '/assets/social-preview.png',
      '/favicon.ico',
      '/vis-cut.ico',
      '/vis-cut-16.png',
      '/vis-cut-32.png',
      '/vis-cut-48.png',
      '/vis-cut-180.png',
      '/vis-icon-192.png',
      '/vis-icon-512.png',
      '/vis.webmanifest',
      '/robots.txt',
      '/sitemap.xml',
      '/sitemap-docs.xml',
      '/sitemap-python-sdk.xml',
      ...readdirSync('dist/python-sdk-api', { recursive: true })
        .filter((name) => /\.(html|css|js)$/.test(name))
        .map((name) => '/python-sdk-api/' + name),
      '/llms.txt',
      '/llms-full.txt',
      '/quickstart.md',
      ...runtimePages.flatMap(({ handle }) => [`/${handle}.html`, `/${handle}.md`]),
      '/oauth/mcp-client.json',
      '/openapi.json',
      '/schema/runtime.json',
    ]) {
      const response = await site.fetch(path, { redirect: 'manual' });
      expect(response.status, path).toBe(200);
      expect(response.headers.get('Content-Security-Policy'), path).toBe(
        security['Content-Security-Policy'],
      );
      // Drain every response: leaving asset streams open can block the harness teardown.
      expect(
        Buffer.from(await response.arrayBuffer()).equals(
          readFileSync('dist' + (path.endsWith('/') ? path + 'index.html' : path)),
        ),
        path,
      ).toBe(true);
      if (path.endsWith('.xml'))
        expect(response.headers.get('content-type')).toMatch(/(?:application|text)\/xml/);
      if (path.endsWith('.txt'))
        expect(response.headers.get('content-type')).toContain('text/plain');
      // An authorization server and a client generator read these documents as JSON.
      if (path.endsWith('.json'))
        expect(response.headers.get('content-type')).toContain('application/json');
    }
    expect(readdirSync('dist/schema', { recursive: true }).filter((name) =>
      /(?:runtime.*manifest|snapshot_manifest)/i.test(name),
    )).toEqual([]);
    const runtimeDefs = Object.keys(JSON.parse(readFileSync('dist/schema/runtime.json', 'utf8')).$defs);
    expect(runtimeDefs).toEqual(expect.arrayContaining(['runtime_descriptor', 'runtime_id']));
    expect(runtimeDefs.filter((name) => /manifest/i.test(name))).toEqual([]);
    const sdkIndex = '/python-sdk-api/blockether/vis.html';
    for (const method of ['GET', 'HEAD']) {
      for (const [path, target] of [
        ['/sdk', '/sdk/'],
        ['/design', '/design/'],
        ['/gateway', '/quickstart.html'],
        ['/gateway.html', '/quickstart.html'],
        ['/gateway.md', '/quickstart.md'],
        ['/queue-and-cancel', '/sessions.html'],
        ['/queue-and-cancel.html', '/sessions.html'],
        ['/queue-and-cancel.md', '/sessions.md'],
        ['/exporting-sessions', '/sessions.html'],
        ['/exporting-sessions.html', '/sessions.html'],
        ['/exporting-sessions.md', '/sessions.md'],
        ['/http-api', '/'],
        ['/http-api.html', '/'],
        ['/http-api.md', '/index.md'],
        ['/motivation', '/rationale.html'],
        ['/motivation.html', '/rationale.html'],
        ['/motivation.md', '/rationale.md'],
        ['/token-optimization', '/context-management.html'],
        ['/token-optimization.html', '/context-management.html'],
        ['/token-optimization.md', '/context-management.md'],
        ['/context-and-prompts', '/project-instructions.html'],
        ['/context-and-prompts.html', '/project-instructions.html'],
        ['/context-and-prompts.md', '/project-instructions.md'],
        ['/python-sdk-api', sdkIndex],
        ['/python-sdk-api/', sdkIndex],
        ['/extension-packages.html', '/plugin-packages.html'],
        ['/extension-api.md', '/plugin-api.md'],
        ['/provider-extensions', '/provider-plugins.html'],
      ]) {
        const moved = await site.fetch(path, { method, redirect: 'manual' });
        await moved.arrayBuffer();
        expect(moved.status, `${method} ${path}`).toBe(301);
        const location = new URL(moved.headers.get('location'), 'https://gateway.example.com');
        expect(location.pathname, path).toBe(target);
        // No replacement fragment: browsers retain bookmarks such as #pair-a-phone.
        expect(location.hash, path).toBe('');
      }
    }
    const head = await site.fetch('/', { method: 'HEAD' });
    expect(head.status).toBe(200);
    expect(await head.text()).toBe('');
    for (const path of ['/missing.html', '/extensions/', '/api/extensions', '/api/submissions']) {
      const missing = await site.fetch(path);
      await missing.arrayBuffer();
      expect(missing.status, path).toBe(404);
    }
    const home = await site.fetch('/');
    expect(home.status).toBe(200);
    expect(await home.text()).toBe(readFileSync('dist/index.html', 'utf8'));
  } finally {
    await site.close();
  }
});

test('the overview and search index omit the retired screenshot carousel', () => {
  const overview = readFileSync('dist/index.html', 'utf8');
  expect(overview.includes('data-screenshot-gallery')).toBe(false);
  const { pages } = JSON.parse(readFileSync('dist/assets/search.json', 'utf8'));
  expect(pages.some(page => page.href === 'index.html#gallery')).toBe(false);
});
