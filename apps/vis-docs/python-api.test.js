import { expect, test } from 'vitest';
import { execFileSync } from 'node:child_process';
import { existsSync, readFileSync, readdirSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { JSDOM, requestInterceptor, VirtualConsole } from 'jsdom';
import { pdocInterpreter, sdkPython } from './python-api.mjs';
import { origin } from './web/discovery.js';

const prefix = '/python-sdk-api/';
const files = readdirSync('dist' + prefix, { recursive: true }).filter((name) =>
  name.endsWith('.html'),
);
const read = (path) => readFileSync('dist' + path, 'utf8');

test('extension publication installs SDK docs dependencies before building', () => {
  const workflow = readFileSync(
    new URL('../../.github/workflows/extension-publish.yml', import.meta.url),
    'utf8',
  );
  const setup = workflow.indexOf('uses: actions/setup-python@');
  const install = workflow.indexOf("run: python -m pip install './packages/vis-agent[docs]'");
  const verify = workflow.indexOf('run: npm test');
  expect(setup).toBeGreaterThanOrEqual(0);
  expect(install).toBeGreaterThan(setup);
  expect(verify).toBeGreaterThan(install);
  expect(workflow.slice(install, verify)).toMatch(/working-directory:\s+\.(?:\r?\n|$)/);
});

test('the reference build uses pdoc from the checkout, or a disposable uv environment', () => {
  expect(pdocInterpreter('python3', true, true)).toEqual(['python3']);
  const fallback = pdocInterpreter('python3', false, true);
  expect(fallback.slice(0, 4)).toEqual(['uv', 'run', '--no-project', '--with']);
  expect(fallback.at(-2)).toMatch(/packages\/vis-agent\[docs\]$/);
  expect(fallback.at(-1)).toBe('python');
  expect(() => pdocInterpreter('python3', false, false)).toThrow(
    "python -m pip install './packages/vis-agent[docs]'",
  );
});

test('pdoc documents public modules, re-exports and typed methods from the SDK checkout', () => {
  expect(files).toContain('index.html');
  expect(files).toContain('blockether/vis/extension.html');
  expect(files).toContain('blockether/vis/activity.html');
  expect(files).toContain('blockether/vis/engine.html');
  expect(files.some((file) => /(^|\/)_[^/]+/.test(file))).toBe(false);
  const [command, ...pythonArgs] = sdkPython();
  const exports = JSON.parse(
    execFileSync(
      command,
      [
        ...pythonArgs,
        '-c',
        'import json; import blockether.vis.engine as engine; print(json.dumps(engine.__all__))',
      ],
      {
        env: {
          ...process.env,
          PYTHONPATH: fileURLToPath(new URL('../../packages/vis-agent/src/', import.meta.url)),
        },
        encoding: 'utf8',
      },
    ),
  );
  const dom = new JSDOM(read(prefix + 'blockether/vis/engine.html'));
  try {
    const document = dom.window.document;
    expect(exports).toContain('Subagent');
    expect(exports).toContain('SubagentRecord');
    expect(exports).toContain('SubagentTask');
    const hidden = ['Subagent', 'SubagentRecord', 'SubagentTask'];
    for (const name of exports.filter((name) => !hidden.includes(name)))
      expect(document.getElementById(name), name).not.toBeNull();
    for (const name of [
      'Agent.run',
      'Agent.send',
      'StdioEngineClient',
      'HttpLocalEngineClient',
      'HttpLocalEngineClient.shutdown',
      'GatewayClient',
      'EngineClient',
    ])
      expect(document.getElementById(name), name).not.toBeNull();
    const agent = document.getElementById('Agent').textContent;
    expect(agent).toContain('client:');
    expect(agent).toContain('EngineClient');
    expect(agent).toContain('extensions: Iterable[');
    expect(document.querySelector('.view-source-button')).toBeNull();
    expect(document.body.textContent).toContain('development API');
    expect(document.querySelector('meta[name="generator"]').content).toMatch(/^pdoc /);
  } finally {
    dom.window.close();
  }
});

test('experimental APIs stay out of generated pages, navigation and search', () => {
  // `prompt_audience="subagent"` is a stable value (#520). Only the class names are experimental.
  const classes = /\bSubagent(?:Record)?\b/;
  const calls =
    /council\.spawn|subagents|council_wake|Council\.(?:spawn|run|wait|cancel|resume|extend|deny|answer|grant|route|wake|timeline)/i;
  const experimental = { test: (text) => classes.test(text) || calls.test(text) };
  for (const name of files) expect(experimental.test(read(prefix + name)), name).toBe(false);
  expect(experimental.test(read(prefix + 'search.js')), 'search index').toBe(false);
  const dom = new JSDOM(read(prefix + 'blockether/vis/extension.html'));
  try {
    expect(dom.window.document.getElementById('council')).toBeNull();
  } finally {
    dom.window.close();
  }
});

test('API headings have unique anchors without duplicating member definitions', () => {
  for (const name of files.filter((name) => name !== 'index.html')) {
    const dom = new JSDOM(read(prefix + name));
    try {
      const ids = [...dom.window.document.querySelectorAll('[id]')].map((node) => node.id);
      expect(ids.length, name).toBe(new Set(ids).size);
    } finally {
      dom.window.close();
    }
  }
});

test('generated API pages have discovery metadata and no inline executable content', () => {
  const sitemap = read('/sitemap-python-sdk.xml');
  const docs = new JSDOM(read('/index.html'));
  const favicons = [...docs.window.document.querySelectorAll('link[rel="icon"]')].map(
    (node) => node.outerHTML,
  );
  docs.window.close();
  for (const name of files.filter((name) => name !== 'index.html')) {
    const path = prefix + name;
    const dom = new JSDOM(read(path));
    try {
      const document = dom.window.document;
      expect(document.querySelectorAll('title')).toHaveLength(1);
      expect(document.title).toMatch(/ · Python SDK API · Vis · Blockether$/);
      expect(document.querySelector('link[rel="canonical"]').href).toBe(origin + path);
      expect(
        [...document.querySelectorAll('link[rel="icon"]')].map((node) => node.outerHTML),
      ).toEqual(favicons);
      expect(document.querySelector('meta[name="description"]').content).toContain(
        'development source',
      );
      expect(sitemap).toContain(`<loc>${origin}${path}</loc>`);
      expect(read('/llms.txt')).toContain(origin + path);
      expect(document.querySelectorAll('style, [style]')).toHaveLength(0);
      expect(
        document.querySelectorAll('script:not([src]):not([type="application/ld+json"])'),
      ).toHaveLength(0);
      expect(document.querySelectorAll('link[rel="stylesheet"]')).not.toHaveLength(0);
      for (const node of document.querySelectorAll('*')) {
        for (const attribute of node.attributes) {
          expect(attribute.name, path).not.toMatch(/^on/i);
          expect(attribute.value.trim(), path).not.toMatch(/^javascript:/i);
        }
      }
    } finally {
      dom.window.close();
    }
  }
  expect(sitemap).not.toContain('index.html');
  expect(readFileSync('../../packages/vis-agent/README.md', 'utf8')).toContain(origin + prefix);
  expect(read('/python-sdk.html')).toContain(origin + prefix);
});

test('every local API link, anchor and asset resolves, including the landing redirect', () => {
  const documents = new Map();
  const getDocument = (path) => {
    if (!documents.has(path)) documents.set(path, new JSDOM(read(path), { url: origin + path }));
    return documents.get(path).window.document;
  };
  try {
    for (const name of files) {
      const path = prefix + name;
      const document = getDocument(path);
      const links = [...document.querySelectorAll('[href], [src]')].map(
        (node) => node.getAttribute('href') ?? node.getAttribute('src'),
      );
      const redirect = document.querySelector('meta[http-equiv="refresh"]');
      if (redirect) links.push(redirect.content.split('url=')[1]);
      for (const link of links) {
        const url = new URL(link, origin + path);
        if (url.origin !== origin) continue;
        const target = url.pathname.endsWith('/') ? url.pathname + 'index.html' : url.pathname;
        expect(existsSync('dist' + target), `${path} → ${link}`).toBe(true);
        if (url.hash && target.endsWith('.html'))
          expect(
            getDocument(target).getElementById(decodeURIComponent(url.hash.slice(1))),
            `${path} → ${link}`,
          ).not.toBeNull();
      }
    }
  } finally {
    for (const dom of documents.values()) dom.window.close();
  }
});

test.each(['blockether/vis.html', 'blockether/vis/engine.html'])(
  'externalized pdoc search works from %s without a remote dependency',
  async (name) => {
    const requested = [];
    const errors = [];
    const virtualConsole = new VirtualConsole();
    virtualConsole.on('jsdomError', (error) => errors.push(error.message));
    const dom = new JSDOM(read(prefix + name), {
      url: origin + prefix + name,
      runScripts: 'dangerously',
      resources: {
        interceptors: [
          requestInterceptor((request) => {
            const asset = new URL(request.url);
            expect(asset.origin).toBe(origin);
            requested.push(asset.pathname);
            return new Response(readFileSync('dist' + asset.pathname), {
              headers: {
                'Content-Type': asset.pathname.endsWith('.css')
                  ? 'text/css'
                  : 'application/javascript',
              },
            });
          }),
        ],
      },
      virtualConsole,
      beforeParse(window) {
        window.scrollTo = () => {};
      },
    });
    try {
      await new Promise((resolve) => dom.window.addEventListener('load', resolve, { once: true }));
      const document = dom.window.document;
      const input = document.querySelector('input[type="search"]');
      input.focus();
      input.value = 'StdioEngineClient';
      input.dispatchEvent(new dom.window.Event('input'));
      await expect
        .poll(() => document.querySelectorAll('.search-result').length)
        .toBeGreaterThan(0);
      expect(
        [...document.querySelectorAll('.search-result a')].some((link) =>
          link.href.endsWith('engine.html#StdioEngineClient'),
        ),
      ).toBe(true);
      expect(requested).toContain(prefix + 'search.js');
      input.value = 'zzzzzzzzzzzzzzq';
      input.dispatchEvent(new dom.window.Event('input'));
      expect(document.querySelector('main').textContent).toContain('No search results');
      input.value = '';
      input.dispatchEvent(new dom.window.Event('input'));
      expect(document.querySelector('.search-result')).toBeNull();
      expect(document.querySelector('main').textContent).toContain('blockether.vis');
      expect(errors).toEqual([]);
    } finally {
      dom.window.close();
    }
  },
);
