import { sdkSource } from './sdk-source.mjs';
import { afterAll, beforeAll, beforeEach, expect, test } from 'vitest';
import { readFileSync } from 'node:fs';
import { JSDOM } from 'jsdom';
import worker from './worker.js';
import { runtimeFixture } from './test-support.js';
import { moderationStatements } from './moderate.mjs';
import { identity, manifestMetadata, projectFolder, repositoryURL } from './github.js';

let fixture,
  serial = 0;
beforeAll(async () => {
  fixture = await runtimeFixture();
});
afterAll(async () => {
  await fixture?.runtime.dispose();
});
beforeEach(async () => {
  fixture.controls.github = 'ok';
  fixture.controls.repository = null;
  fixture.controls.verification = 'ok';
  fixture.controls.requests = [];
  fixture.controls.tokens.clear();
  fixture.controls.contents.clear();
  fixture.controls.manifest = readFileSync('examples/vis-greeter/pyproject.toml', 'utf8');
  fixture.controls.contract = JSON.parse(readFileSync('examples/vis-greeter/vis-extension.json', 'utf8'));
  await fixture.db.batch(
    [
      'DELETE FROM submissions',
      'DELETE FROM releases',
      'DELETE FROM extensions',
      'DELETE FROM github_budget',
    ].map((sql) => fixture.db.prepare(sql)),
  );
  await fixture.runtime.purgeCache();
});
function addPythonOptions(options) {
  fixture.controls.manifest += `\n[tool.vis]\n${options}\n`;
}
function post(path, source = {}, headers = {}) {
  const token = (path === '/api/preview' ? 'preview' : 'submit') + '-' + ++serial;
  return fixture.runtime.dispatchFetch('https://center.example.com' + path, {
    method: 'POST',
    headers: {
      Origin: 'https://center.example.com',
      'Content-Type': 'application/json',
      'CF-Connecting-IP': '10.0.0.' + ((serial % 250) + 1),
      ...headers,
    },
    body: JSON.stringify({
      repository_url: 'https://github.com/example/extensions',
      subdirectory: 'plugins/greeting',
      turnstile_token: token,
      ...source,
    }),
  });
}

test('docs and catalog share an origin, with documentation independent of D1', async () => {
  const home = await fixture.runtime.dispatchFetch('https://center.example.com/');
  const homeHTML = await home.text();
  expect(home.status).toBe(200);
  expect(homeHTML).toContain('Overview');
  expect(homeHTML).not.toContain('id="catalog-data"');
  expect(homeHTML).toContain('class="center-link" href="/extensions/"');
  const docs = await fixture.runtime.dispatchFetch('https://center.example.com/extending.html');
  expect(docs.status).toBe(200);
  expect(await docs.text()).toContain('Extending Vis');
  const catalog = await fixture.runtime.dispatchFetch('https://center.example.com/extensions/');
  const catalogHTML = await catalog.text();
  expect(catalog.status).toBe(200);
  expect(catalogHTML).toContain('No repositories yet');
  expect(catalogHTML).toContain('class="brand" href="/"');
  expect(catalogHTML).not.toContain('href="/extending.html"');
  expect(catalogHTML).toContain('href="/extension-packages.html#publish-and-maintain-releases"');
  expect(catalogHTML).not.toContain('blockether.github.io');
  expect(
    (await fixture.runtime.dispatchFetch('https://center.example.com/missing.html')).status,
  ).toBe(404);
  const offline = await worker.fetch(
    new Request('https://center.example.com/'),
    { ASSETS: { fetch: () => new Response('docs without database') } },
    { waitUntil() {} },
  );
  expect(await offline.text()).toBe('docs without database');
});
test('catalog canonicalization preserves filters and never redirects to another origin', async () => {
  const response = await fixture.runtime.dispatchFetch(
    'https://center.example.com/extensions?tag=python&official=1',
    { redirect: 'manual' },
  );
  expect(response.status).toBe(308);
  expect(response.headers.get('location')).toBe('/extensions/?tag=python&official=1');
});
test('Worker returns Vis light HTML rather than a JSON-only API', async () => {
  const response = await fixture.runtime.dispatchFetch('https://center.example.com/extensions/');
  const html = await response.text();
  expect(response.status).toBe(200);
  expect(response.headers.get('content-type')).toContain('text/html');
  expect(html).toContain('No repositories yet');
  expect(html).toContain('/assets/theme.css');
  expect(html).toContain('class="shell"');
  expect(html).not.toContain('server-only');
  expect(response.headers.get('content-security-policy')).toContain("frame-ancestors 'none'");
});
test('catalog failure still renders the documentation shell with recovery', async () => {
  const response = await worker.fetch(
    new Request('https://center.example.com/extensions/'),
    {},
    { waitUntil() {} },
  );
  expect(response.status).toBe(503);
  expect(await response.text()).toContain('Could not load the catalog');
});
test('root and monorepo previews use pinned GitHub metadata only', async () => {
  for (const subdirectory of ['', 'plugins/greeting']) {
    const response = await post('/api/preview', { subdirectory });
    const data = await response.json();
    expect(response.status, JSON.stringify(data)).toBe(200);
    expect(data.subdirectory).toBe(subdirectory);
    expect(data.revision).toBe(fixture.revision);
    expect(data.name).toBe('vis-greeter');
    expect(data.manifest_url).toContain('/blob/' + fixture.revision + '/');
  }
  expect(
    fixture.controls.requests
      .filter((url) => url.includes('/contents'))
      .every((url) => url.endsWith('?ref=' + fixture.revision)),
  ).toBe(true);
});
test('manifest tags stay pinned through preview, approval, API and server rendering', async () => {
  fixture.controls.manifest = fixture.controls.manifest.replace(
    '[project]',
    '[project]\nkeywords = ["custom-tag", "automation"]',
  );
  const preview = await post('/api/preview');
  expect(preview.status).toBe(200);
  expect((await preview.json()).tags).toEqual(['custom-tag', 'automation']);
  for (const path of ['/api/preview', '/api/submissions']) {
    expect((await post(path, { revision: fixture.revision, tags: ['injected'] })).status).toBe(400);
  }
  const pending = await (await post('/api/submissions', { revision: fixture.revision })).json();
  for (const sql of moderationStatements('approve', pending.id))
    await fixture.db.prepare(sql).run();
  fixture.controls.manifest = fixture.controls.manifest.replace('custom-tag', 'unreviewed');
  const response = await fixture.runtime.dispatchFetch('https://center.example.com/api/extensions');
  const [item] = (await response.json()).extensions;
  expect(item.tags).toEqual(['custom-tag', 'automation']);
  for (const path of [
    '/extensions/?q=custom-tag',
    '/extensions/example/extensions/plugins/greeting',
  ]) {
    const response = await fixture.runtime.dispatchFetch('https://center.example.com' + path);
    expect(response.status).toBe(200);
    const dom = new JSDOM(await response.text());
    try {
      const scope = path.includes('?') ? '#results' : '.detail-heading';
      expect(
        [...dom.window.document.querySelectorAll(`${scope} .extension-tag`)].map(
          (tag) => tag.textContent,
        ),
      ).toEqual(['custom-tag', 'automation']);
    } finally {
      dom.window.close();
    }
  }
});
test.each(['/api/preview', '/api/submissions'])('invalid manifest tags block %s', async (path) => {
  fixture.controls.manifest = fixture.controls.manifest.replace(
    '[project]',
    '[project]\nkeywords = ["one", "two", "three"]',
  );
  const response = await post(path, { revision: fixture.revision });
  expect(response.status).toBe(400);
  expect((await response.json()).error).toContain('project.keywords');
  expect(await fixture.db.prepare('SELECT COUNT(*) FROM submissions').first('COUNT(*)')).toBe(0);
});
test.each(['/api/preview', '/api/submissions'])(
  '%s rejects author-supplied official status before inspecting GitHub',
  async (path) => {
    for (const field of ['official', 'is_official', 'verified', 'badge']) {
      const response = await post(path, { revision: fixture.revision, [field]: true });
      expect(response.status).toBe(400);
      expect((await response.json()).error).toBe('Supply only the fields requested by this form.');
    }
    expect(fixture.controls.requests).toEqual([]);
    expect(await fixture.db.prepare('SELECT COUNT(*) FROM submissions').first('COUNT(*)')).toBe(0);
  },
);
test.each(['/api/preview', '/api/submissions'])(
  '%s rejects official claims in tool.vis',
  async (path) => {
    for (const field of ['official', 'is_official', 'verified', 'badge']) {
      fixture.controls.manifest = readFileSync('examples/vis-greeter/pyproject.toml', 'utf8');
      addPythonOptions(`${field} = true`);
      const response = await post(path, { revision: fixture.revision });
      expect(response.status).toBe(400);
      expect((await response.json()).error).toBe(
        'tool.vis accepts category, source_paths and skills.',
      );
    }
    expect(await fixture.db.prepare('SELECT COUNT(*) FROM submissions').first('COUNT(*)')).toBe(0);
  },
);
test('catalog ownership comes from the GitHub repository, not the package or submitter', async () => {
  fixture.controls.repository = {
    name: 'Extensions',
    full_name: 'Example/Extensions',
    owner: { login: 'Example' },
  };
  const response = await post('/api/preview');
  expect(response.status).toBe(200);
  expect(await response.json()).toMatchObject({
    owner: 'Example',
    repository: 'Example/Extensions',
    repository_url: 'https://github.com/Example/Extensions',
    name: 'vis-greeter',
  });
  expect((await post('/api/preview', { owner: 'someone-else' })).status).toBe(400);
});
test.each([
  { owner: null },
  { owner: { login: 'someone-else' } },
  { name: 'different', full_name: 'example/different' },
  { full_name: null },
])('both review steps require matching GitHub ownership: %j', async (repository) => {
  fixture.controls.repository = repository;
  for (const path of ['/api/preview', '/api/submissions']) {
    const response = await post(path, { revision: fixture.revision });
    expect(response.status).toBe(400);
    expect((await response.json()).error).toContain('GitHub repository owner');
  }
  expect((await fixture.db.prepare('SELECT COUNT(*) AS n FROM submissions').first()).n).toBe(0);
});
test('pending submissions and their refreshes cannot publish or replace a public listing', async () => {
  const source = { revision: fixture.revision };
  const response = await post('/api/submissions', source);
  expect(response.status).toBe(202);
  const pending = await response.json();
  expect((await post('/api/submissions', source)).status).toBe(202);
  expect((await fixture.db.prepare('SELECT COUNT(*) AS n FROM submissions').first()).n).toBe(1);
  expect(
    (
      await (
        await fixture.runtime.dispatchFetch('https://center.example.com/api/extensions')
      ).json()
    ).extensions,
  ).toEqual([]);
  const id = await identity('https://github.com/example/extensions\nplugins/greeting');
  expect(
    (
      await fixture.runtime.dispatchFetch(
        'https://center.example.com/extensions/example/extensions/plugins/greeting',
      )
    ).status,
  ).toBe(404);
  for (const sql of moderationStatements('approve', pending.id))
    await fixture.db.prepare(sql).run();
  await fixture.runtime.purgeCache();
  const listing = await (
    await fixture.runtime.dispatchFetch('https://center.example.com/api/extensions/' + id)
  ).json();
  expect(listing.name).toBe('vis-greeter');
  const added = listing.added_at;
  await post('/api/submissions', source);
  expect((await fixture.db.prepare('SELECT COUNT(*) AS n FROM extensions').first()).n).toBe(1);
  expect((await fixture.db.prepare('SELECT added_at FROM extensions').first()).added_at).toBe(
    added,
  );
  const html = await (
    await fixture.runtime.dispatchFetch(
      'https://center.example.com/extensions/example/extensions/plugins/greeting',
    )
  ).text();
  expect(html).toContain('vis-greeter');
  expect(html).toContain('id="install-command"');
  expect(html).toContain('&#39;example/extensions/plugins/greeting&#39;');
  expect(html).not.toContain('--subdirectory');
});
test('SSR supports search, tags, sorting and executable-free metadata without layout controls', async () => {
  const items = JSON.parse(readFileSync('web/catalog.fixture.json', 'utf8'));
  for (const item of items)
    await fixture.db
      .prepare('INSERT INTO extensions VALUES (?, ?, ?)')
      .bind(item.id, JSON.stringify(item), item.added_at)
      .run();
  const html = await (
    await fixture.runtime.dispatchFetch(
      'https://center.example.com/extensions/?tag=local&view=list&q=local&sort=name',
    )
  ).text();
  expect(html).not.toMatch(/data-view=|class="view-switch"|name="view"/);
  expect(html.match(/class="extension-card"/g)).toHaveLength(1);
  expect(html).toContain('data-name="example/local-models"');
  const malicious = { ...items[0], description: '</script><b>untrusted metadata</b>' };
  await fixture.db
    .prepare('UPDATE extensions SET metadata=? WHERE id=?')
    .bind(JSON.stringify(malicious), malicious.id)
    .run();
  await fixture.runtime.purgeCache();
  const detail = await (
    await fixture.runtime.dispatchFetch(
      'https://center.example.com/extensions/' + malicious.repository,
    )
  ).text();
  expect(detail).not.toContain(malicious.description);
  expect(detail).toContain('&lt;/script&gt;');
  const data = JSON.parse(
    detail.match(/id="catalog-data" type="application\/json">(.*?)<\/script>/s)[1],
  );
  expect(data.item.description).toBe(malicious.description);
});

test('SSR applies official and tag filters with matching counters and a usable search form', async () => {
  const items = JSON.parse(readFileSync('web/catalog.fixture.json', 'utf8'));
  const official = {
    ...items[0],
    repository: 'Blockether/vis-lang-python',
    repository_url: 'https://github.com/Blockether/vis-lang-python',
    subdirectory: '',
    name: 'vis-lang-python',
    description: 'Python editor tools',
    tags: ['python', 'development'],
  };
  const community = {
    ...items[1],
    description: 'Community editor tools',
    tags: ['python', 'vis-official'],
    official: true,
  };
  for (const item of [official, community])
    await fixture.db
      .prepare('INSERT INTO extensions VALUES (?, ?, ?)')
      .bind(item.id, JSON.stringify(item), item.added_at)
      .run();
  const response = await fixture.runtime.dispatchFetch(
    'https://center.example.com/extensions/?q=editor&tag=python&official=1&sort=name',
  );
  const dom = new JSDOM(await response.text());
  try {
    const document = dom.window.document;
    expect(
      [...document.querySelectorAll('.extension-card')].map((card) => card.dataset.name),
    ).toEqual(['blockether/vis-lang-python']);
    expect(document.querySelector('[data-catalog-filter="all"] .count').textContent).toBe('2');
    expect(document.querySelector('[data-catalog-filter="official"] .count').textContent).toBe('1');
    expect(document.querySelector('[data-tag="python"] .count').textContent).toBe('1');
    expect(document.querySelector('#filters [name=tag]').value).toBe('python');
    expect(document.querySelector('#filters [name=official]').value).toBe('1');
    expect(document.querySelector('#filters [name=q]').value).toBe('editor');
    expect(document.querySelector('#filters [name=sort]').value).toBe('name');
    expect(document.querySelector('#filters').getAttribute('action')).toBe('/extensions/');
    expect(document.querySelector('.card-main').getAttribute('href')).toContain(
      '?q=editor&tag=python&official=1&sort=name',
    );
    expect(
      document.querySelector('#categories,[name=category],nav[aria-label="Documentation"]'),
    ).toBeNull();
  } finally {
    dom.window.close();
  }
});
test('public catalog uses a shared cache key and HEAD returns no body', async () => {
  const response = await fixture.runtime.dispatchFetch('https://center.example.com/api/extensions');
  expect(response.headers.get('cache-control')).toContain('max-age=60');
  const item = JSON.parse(readFileSync('web/catalog.fixture.json', 'utf8'))[0];
  await fixture.db
    .prepare('INSERT INTO extensions VALUES (?, ?, ?)')
    .bind(item.id, JSON.stringify(item), item.added_at)
    .run();
  const html = await (
    await fixture.runtime.dispatchFetch('https://center.example.com/extensions/?q=github')
  ).text();
  expect(html).toContain('No repositories yet');
  const head = await fixture.runtime.dispatchFetch('https://center.example.com/extensions/', {
    method: 'HEAD',
  });
  expect(await head.text()).toBe('');
  expect(head.status).toBe(200);
});
test('Turnstile rejects missing, reused, wrong-action and wrong-host tokens before GitHub', async () => {
  expect((await post('/api/preview', { turnstile_token: '' })).status).toBe(403);
  expect((await post('/api/preview', { turnstile_token: 'submit-wrong-action' })).status).toBe(403);
  fixture.controls.verification = 'hostname';
  expect((await post('/api/preview')).status).toBe(403);
  fixture.controls.verification = 'ok';
  expect((await post('/api/preview', { turnstile_token: 'preview-once' })).status).toBe(200);
  fixture.controls.requests = [];
  expect((await post('/api/preview', { turnstile_token: 'preview-once' })).status).toBe(403);
  expect(fixture.controls.requests.some((url) => url.includes('api.github.com'))).toBe(false);
});
test('writes reject cross-origin requests, unsupported input and unpinned confirmations', async () => {
  expect((await post('/api/preview', {}, { Origin: 'https://other.example.com' })).status).toBe(
    403,
  );
  expect((await post('/api/preview', {}, { 'Content-Type': 'text/plain' })).status).toBe(415);
  expect((await post('/api/preview', { extra: 'x'.repeat(5000) })).status).toBe(413);
  expect((await post('/api/preview', { metadata: { name: 'injected' } })).status).toBe(400);
  expect((await post('/api/submissions')).status).toBe(400);
  expect((await post('/api/extensions')).status).toBe(405);
});
test('per-IP rate limit prevents excessive inspection requests', async () => {
  // The emulated limiter counts in 60 s windows aligned to the clock: start in a fresh window.
  const left = 60000 - (Date.now() % 60000);
  if (left < 10000) await new Promise((resolve) => setTimeout(resolve, left + 50));
  const statuses = [];
  for (let n = 0; n < 11; n++)
    statuses.push(
      (await post('/api/preview', { turnstile_token: '' }, { 'CF-Connecting-IP': '10.1.0.5' }))
        .status,
    );
  expect(statuses.slice(0, 10)).toEqual(Array(10).fill(403));
  expect(statuses[10]).toBe(429);
});
test.each(['redirect', 'private', 'missing', 'rate'])(
  'GitHub %s is actionable and never creates a submission',
  async (mode) => {
    fixture.controls.github = mode;
    const response = await post('/api/preview');
    expect(response.status).toBe(mode === 'rate' ? 503 : 400);
    expect((await response.json()).error).toBeTruthy();
    expect(fixture.controls.requests.every((url) => !url.includes('other.example.com'))).toBe(true);
  },
);
test.each([
  ['invalid TOML', 'manifest', '[project', 'not valid TOML'],
  ['missing name', 'manifest', 'name = "vis-greeter"', 'project name'],
  ['missing version', 'manifest', 'version = "1.0.0"', 'static project version'],
  ['missing Python requirement', 'manifest', 'requires-python = ">=3.12"', 'requires-python'],
  ['missing SDK dependency', 'manifest', /^dependencies\s*=.*$/m, 'dependencies'],
  ['source paths are not an array', 'python-options', 'source_paths = false', 'source_paths'],
  ['skills are not an array', 'skills', false, /Invalid vis-extension\.json at \/skills/],
  ['repeated skill directories', 'skills', ['skills/greeting', 'skills/greeting'], /unique|repeat|duplicate/],
  ['skills table without a path', 'skills', [{ settings: false }], /Invalid vis-extension\.json at \/skills/],
  ['skills table with an unknown key', 'skills', [{ path: 'skills/greeting', hidden: true }], /Invalid vis-extension\.json at \/skills/],
  ['skills settings flag that is not true or false', 'skills', [{ path: 'skills/greeting', settings: 'no' }], /Invalid vis-extension\.json at \/skills/],
  ['skill directory repeated as a table', 'skills', ['skills/greeting', { path: 'skills/greeting' }], /repeats a skills directory/],
  [
    'missing entrypoint',
    'plugins/greeting',
    [{ name: 'pyproject.toml', type: 'file' }, { name: 'vis-extension.json', type: 'file' }],
    'extension.py',
  ],
  [
    'missing extension contract',
    'plugins/greeting',
    [{ name: 'pyproject.toml', type: 'file' }, { name: 'extension.py', type: 'file' }],
    'vis-extension.json',
  ],
  ['missing declared entry', 'plugins/greeting/sample', [], 'sample/entry.alpha'],
  [
    'declared entry as a symlink',
    'plugins/greeting/sample',
    [{ name: 'entry.alpha', type: 'symlink' }],
    'sample/entry.alpha',
  ],
  ['project is not a directory', 'plugins/greeting', { type: 'file' }, 'directory'],
  ['missing source directory', 'plugins/greeting/src', null, 'not found'],
  ['missing skill file', 'plugins/greeting/skills/greeting', [], 'SKILL.md'],
])(
  'both review steps reject %s without saving a submission',
  async (_name, kind, value, message) => {
    if (kind === 'manifest') {
      const original = fixture.controls.manifest;
      fixture.controls.manifest = value === '[project' ? value : original.replace(value, '');
      expect(fixture.controls.manifest).not.toBe(original);
    } else if (kind === 'python-options') {
      addPythonOptions(value);
    } else if (kind === 'skills') {
      fixture.controls.contract.skills = value;
    } else {
      fixture.controls.contents.set(kind, value);
      if (kind.endsWith('/sample')) fixture.controls.contract.implementations = { alpha: 'sample/entry.alpha' };
      if (kind.endsWith('/src')) addPythonOptions('source_paths = ["src"]');
      if (kind.includes('/skills/')) fixture.controls.contract.skills = ['skills/greeting'];
    }
    for (const path of ['/api/preview', '/api/submissions']) {
      const response = await post(path, { revision: fixture.revision });
      expect(response.status).toBe(400);
      const { error } = await response.json();
      if (message instanceof RegExp) expect(error).toMatch(message);
      else expect(error).toContain(message);
    }
    expect((await fixture.db.prepare('SELECT COUNT(*) AS n FROM submissions').first()).n).toBe(0);
  },
);
test.each([true, false])('Center reads display metadata from JSON with Python fields present: %s', async (present) => {
  fixture.controls.contract.description = 'Description from JSON.';
  fixture.controls.contract.category = 'workflows';
  if (present) {
    fixture.controls.manifest += '\ndescription = "Description from TOML."\n';
    addPythonOptions('category = "tools"\nskills = ["skills/not-in-json"]');
  }
  fixture.controls.contract.skills = [{ path: 'skills/greeting', settings: false }];
  fixture.controls.contents.set('plugins/greeting/skills/greeting', [{ name: 'SKILL.md', type: 'file' }]);
  const response = await post('/api/preview');
  expect(response.status).toBe(200);
  expect(await response.json()).toMatchObject({
    description: 'Description from JSON.', category: 'workflows',
    skills: ['skills/greeting'],
    manifest_url: expect.stringMatching(/vis-extension\.json$/),
  });
});
function pinnedContents(project, revision, paths) {
  const base = `https://api.github.com/repos/example/extensions/contents/${project}`;
  expect(fixture.controls.requests.filter((url) => url.includes('/contents/')).sort()).toEqual(
    paths.map((path) => `${base}${path}?ref=${revision}`).sort(),
  );
}
test('review replays the shipped publication fixtures at the pinned release', async () => {
  const project = 'plugins/greeting';
  const single = JSON.parse(readFileSync(
    '../../packages/vis-contract/resources/vis-contract/fixtures/extension-v2.json', 'utf8',
  ));
  fixture.controls.contents.set(project + '/sample', [{ name: 'entry.alpha', type: 'file' }]);
  for (const contract of [fixture.controls.contract, single]) {
    fixture.controls.contract = contract;
    fixture.controls.requests = [];
    const response = await post('/api/preview');
    const item = await response.json();
    expect(response.status, JSON.stringify(item)).toBe(200);
    expect(item).toMatchObject({
      name: contract.name,
      version: contract.version,
      description: contract.description,
      category: contract.category,
      manifest_url: expect.stringMatching(/vis-extension\.json$/),
    });
    if (contract === single) {
      expect(item.dependencies).toEqual([]);
      const [locator] = Object.values(single.implementations);
      const directory = locator.slice(0, locator.lastIndexOf('/'));
      pinnedContents(project, item.revision, ['', '/README.md', '/' + directory, '/vis-extension.json']);
    }
    expect((await post('/api/submissions', { revision: item.revision })).status).toBe(202);
  }
});
test('review checks every declared implementation and skill without fetching code', async () => {
  const project = 'plugins/greeting';
  const contract = fixture.controls.contract;
  contract.implementations = { alpha: 'core/entry.alpha#opaque/../value', beta: 'extras/entry.beta' };
  contract.skills = [{ path: 'skills/greeting', settings: false }];
  fixture.controls.contents.set(project, [{ name: 'vis-extension.json', type: 'file' }]);
  fixture.controls.contents.set(project + '/core', [{ name: 'entry.alpha', type: 'file' }]);
  fixture.controls.contents.set(project + '/extras', [{ name: 'entry.beta', type: 'file' }]);
  fixture.controls.contents.set(project + '/skills/greeting', [{ name: 'SKILL.md', type: 'file' }]);
  const response = await post('/api/preview');
  expect(response.status).toBe(200);
  const preview = await response.json();
  expect(preview).toMatchObject({
    name: contract.name,
    version: contract.version,
    description: contract.description,
    category: contract.category,
    skills: ['skills/greeting'],
    dependencies: [],
  });
  for (const [step, status] of [['preview', 200], ['submissions', 202]]) {
    fixture.controls.requests = [];
    expect((await post('/api/' + step, { revision: preview.revision })).status).toBe(status);
    pinnedContents(project, preview.revision, ['', '/core', '/extras', '/skills/greeting', '/vis-extension.json']);
  }
  fixture.controls.contents.set(project + '/extras', [{ name: 'entry.beta', type: 'symlink' }]);
  for (const step of ['preview', 'submissions']) {
    const response = await post('/api/' + step, { revision: preview.revision });
    expect(response.status).toBe(400);
    expect((await response.json()).error).toContain('Expected a regular file at extras/entry.beta.');
  }
});
test('Center rejects malformed JSON at the pinned release', async () => {
  const text = '{"contract_version":';
  fixture.controls.contents.set('plugins/greeting/vis-extension.json', {
    type: 'file',
    encoding: 'base64',
    size: Buffer.byteLength(text),
    content: Buffer.from(text).toString('base64'),
  });
  const response = await post('/api/preview', { revision: fixture.revision });
  expect(response.status).toBe(400);
  expect((await response.json()).error).toContain('vis-extension.json is not valid JSON');
});
test.each([
  ['no runtime declaration', (c) => { c.tools = []; c.implementations = {}; }, '/implementations'],
  ['a tool handler', (c) => (c.tools[0].handler = 'greet'), '/tools/0'],
  ['absolute entry path', (c) => (c.implementations = { alpha: '/outside' }), '/implementations/alpha'],
  ['parent traversal in an entry path', (c) => (c.implementations = { alpha: 'sample/../outside' }), '/implementations/alpha'],
  ['invalid runtime ID', (c) => (c.implementations = { 'Alpha Beta': 'entry' }), '/implementations'],
  ['wrong package name', (c) => (c.name = 'other'), 'name must match'],
  ['wrong package version', (c) => (c.version = '1.0.1'), 'version must match'],
  ['invalid category', (c) => (c.category = 'other'), 'category'],
])('Center rejects a contract with %s', async (_label, change, message) => {
  change(fixture.controls.contract);
  for (const path of ['/api/preview', '/api/submissions']) {
    const response = await post(path, { revision: fixture.revision });
    expect(response.status).toBe(400);
    expect((await response.json()).error).toContain(message);
  }
  expect((await fixture.db.prepare('SELECT COUNT(*) AS n FROM submissions').first()).n).toBe(0);
});
test('SDK source and skill directories are checked again at the reviewed commit on submission', async () => {
  fixture.controls.manifest = readFileSync(
    sdkSource() + '/examples/greeter/pyproject.toml',
    'utf8',
  );
  fixture.controls.contract.description = 'Typed greeting tools and an optional greeting procedure.';
  fixture.controls.contract.skills = ['skills/greeting'];
  fixture.controls.contents.set('plugins/greeting/skills/greeting', [
    { name: 'SKILL.md', type: 'file' },
  ]);
  const response = await post('/api/preview');
  expect(response.status).toBe(200);
  const preview = await response.json();
  expect(preview.skills).toEqual(['skills/greeting']);
  fixture.controls.requests = [];
  expect((await post('/api/submissions', { revision: preview.revision })).status).toBe(202);
  for (const folder of ['src', 'skills/greeting', 'vis-extension.json'])
    expect(fixture.controls.requests).toContain(
      'https://api.github.com/repos/example/extensions/contents/plugins/greeting/' +
        folder +
        '?ref=' +
        preview.revision,
    );
  expect(fixture.controls.requests).toContain(
    'https://api.github.com/repos/example/extensions/commits/' + preview.revision,
  );
});
test('catalog display metadata accepts the SDK example, including bundled skills', () => {
  const metadata = manifestMetadata(
    readFileSync(sdkSource() + '/examples/greeter/pyproject.toml', 'utf8'),
  );
  expect(metadata.skills).toEqual(['skills/greeting']);
  expect(metadata.source_paths).toEqual(['src']);
});
test('catalog display metadata accepts a skill without its own settings switch', () => {
  const example = readFileSync(sdkSource() + '/examples/greeter/pyproject.toml', 'utf8');
  const manifest = example.replace(
    'skills = ["skills/greeting"]',
    'skills = [{ path = "skills/greeting", settings = false }]',
  );
  expect(manifest).toContain('settings = false');
  expect(manifestMetadata(manifest).skills).toEqual(['skills/greeting']);
});
test('portable display metadata agrees with the shipped manifest and rejects unsafe paths', () => {
  const metadata = manifestMetadata(readFileSync('examples/vis-greeter/pyproject.toml', 'utf8'));
  expect(metadata.dependencies.some((d) => d.startsWith('vis-agent'))).toBe(true);
  for (const path of ['../secret', '/tmp', 'x/../y', '.env', 'x\\y'])
    expect(() => projectFolder(path)).toThrow();
  for (const url of [
    'http://github.com/a/b',
    'https://example.com/a/b',
    'https://github.com/a/b/tree/main',
    'https://github.com:443/a/b',
  ])
    expect(() => repositoryURL(url)).toThrow();
  expect(repositoryURL('https://github.com/example/repo.git/')).toBe(
    'https://github.com/example/repo',
  );
  expect(() => moderationStatements('approve', "'; DELETE FROM extensions;")).toThrow();
});
test('live discovery includes only approved listings and shares the cached catalog snapshot', async () => {
  const items = JSON.parse(readFileSync('web/catalog.fixture.json', 'utf8'));
  const item = items[0];
  await fixture.db
    .prepare('INSERT INTO extensions VALUES (?, ?, ?)')
    .bind(item.id, JSON.stringify(item), item.added_at)
    .run();
  await fixture.db
    .prepare('INSERT INTO submissions VALUES (?, ?, ?, ?, ?)')
    .bind(
      'b'.repeat(24),
      items[1].id,
      items[1].revision,
      JSON.stringify(items[1]),
      items[1].added_at,
    )
    .run();
  for (const path of ['/extensions/sitemap.xml', '/extensions/llms.txt']) {
    const response = await fixture.runtime.dispatchFetch('https://center.example.com' + path);
    expect(response.status).toBe(200);
    expect(response.headers.get('content-type')).toContain(
      path.endsWith('.xml') ? 'application/xml' : 'text/plain',
    );
    expect(response.headers.get('cache-control')).toBe('public, max-age=60');
    const text = await response.text();
    expect(text).toContain('/extensions/' + item.repository);
    expect(text).not.toContain(item.id);
    expect(text).not.toContain('/extensions/' + items[1].repository);
    const head = await fixture.runtime.dispatchFetch('https://center.example.com' + path, {
      method: 'HEAD',
    });
    expect(head.status).toBe(200);
    expect(await head.text()).toBe('');
  }
  const api = await fixture.runtime.dispatchFetch('https://center.example.com/api/extensions');
  expect(api.headers.get('x-robots-tag')).toBe('noindex');
  const missing = await fixture.runtime.dispatchFetch(
    'https://center.example.com/extensions/' + 'f'.repeat(24),
  );
  expect(missing.status).toBe(404);
  expect(missing.headers.get('x-robots-tag')).toBe('noindex');
});

test('API details accept repository slugs without confusing monorepo projects', async () => {
  const base = JSON.parse(readFileSync('web/catalog.fixture.json', 'utf8'))[0];
  const items = [
    { ...base, repository: 'Blockether/vis-lang-python' },
    {
      ...base,
      id: 'b'.repeat(24),
      repository: 'Blockether/vis-lang-python',
      subdirectory: 'plugins/Greeting & tools',
    },
    {
      ...base,
      id: 'c'.repeat(24),
      repository: 'Blockether/vis-lang-python',
      subdirectory: 'plugins/greeting & tools',
    },
  ];
  for (const item of items)
    await fixture.db
      .prepare('INSERT INTO extensions VALUES (?, ?, ?)')
      .bind(item.id, JSON.stringify(item), item.added_at)
      .run();
  const paths = [
    '/api/extensions/Blockether/vis-lang-python',
    '/api/extensions/blockether/vis-lang-python/plugins/Greeting%20%26%20tools',
    '/api/extensions/Blockether/vis-lang-python/plugins/greeting%20%26%20tools',
  ];
  for (const [index, path] of paths.entries()) {
    const response = await fixture.runtime.dispatchFetch('https://center.example.com' + path);
    expect(response.status).toBe(200);
    expect(response.headers.get('cache-control')).toContain('max-age=60');
    expect((await response.json()).id).toBe(items[index].id);
  }
  for (const path of [
    '/api/extensions/Blockether/vis-lang-python/plugins/missing',
    '/api/extensions/Blockether/unknown',
  ]) {
    const response = await fixture.runtime.dispatchFetch('https://center.example.com' + path);
    expect(response.status).toBe(404);
    expect(response.headers.get('x-robots-tag')).toBe('noindex');
  }
});

test('extension links use readable repository slugs, including distinct project folders', async () => {
  const base = JSON.parse(readFileSync('web/catalog.fixture.json', 'utf8'))[0];
  const items = [
    { ...base, repository: 'Example/GitHub-Tools' },
    { ...base, id: 'b'.repeat(24), repository: 'another/github-tools' },
    { ...base, id: 'c'.repeat(24), subdirectory: 'plugins/Greeting & tools' },
    { ...base, id: 'd'.repeat(24), subdirectory: 'plugins/greeting & tools' },
  ];
  const paths = [
    '/extensions/example/github-tools',
    '/extensions/another/github-tools',
    '/extensions/example/github-tools/plugins/Greeting%20%26%20tools',
    '/extensions/example/github-tools/plugins/greeting%20%26%20tools',
  ];
  for (const item of items)
    await fixture.db
      .prepare('INSERT INTO extensions VALUES (?, ?, ?)')
      .bind(item.id, JSON.stringify(item), item.added_at)
      .run();
  const catalog = new JSDOM(
    await (await fixture.runtime.dispatchFetch('https://center.example.com/extensions/')).text(),
  );
  try {
    expect(
      [...catalog.window.document.querySelectorAll('.card-main')]
        .map((link) => link.getAttribute('href'))
        .sort(),
    ).toEqual([...paths].sort());
  } finally {
    catalog.window.close();
  }
  for (const [index, path] of paths.entries()) {
    const response = await fixture.runtime.dispatchFetch('https://center.example.com' + path);
    expect(response.status).toBe(200);
    const detail = new JSDOM(await response.text());
    try {
      const data = JSON.parse(detail.window.document.querySelector('#catalog-data').textContent);
      expect(data.item.id).toBe(items[index].id);
      expect(detail.window.document.querySelector('link[rel="canonical"]').href).toBe(
        'https://vis.blockether.com' + path,
      );
    } finally {
      detail.window.close();
    }
  }
});

test('published hash links redirect to the repository slug and preserve the selected version', async () => {
  const pending = await (await post('/api/submissions', { revision: fixture.revision })).json();
  for (const sql of moderationStatements('approve', pending.id))
    await fixture.db.prepare(sql).run();
  const id = await identity('https://github.com/example/extensions\nplugins/greeting');
  const query = '?version=1.0.0&tag=greetings&q=greeting';
  const path = '/extensions/example/extensions/plugins/greeting';
  for (const method of ['GET', 'HEAD']) {
    const redirect = await fixture.runtime.dispatchFetch(
      'https://center.example.com/extensions/' + id + query,
      { method, redirect: 'manual' },
    );
    expect(redirect.status).toBe(308);
    expect(redirect.headers.get('location')).toBe(path + query);
    expect(await redirect.text()).toBe('');
    const response = await fixture.runtime.dispatchFetch(
      'https://center.example.com' + path + query,
      {
        method,
      },
    );
    expect(response.status).toBe(200);
    const html = await response.text();
    if (method === 'HEAD') expect(html).toBe('');
    else {
      expect(html).toContain('action="' + path + '"');
      expect(html).toContain('href="' + path + '?version=1.0.0"');
      const dom = new JSDOM(html);
      try {
        expect(dom.window.document.querySelector('#install-command').textContent).toContain(
          "--version '1.0.0'",
        );
      } finally {
        dom.window.close();
      }
    }
  }
  for (const suffix of ['?version=9.9.9', '/missing']) {
    const missing = await fixture.runtime.dispatchFetch(
      'https://center.example.com' + path + suffix,
    );
    expect(missing.status).toBe(404);
    expect(missing.headers.get('x-robots-tag')).toBe('noindex');
  }
  const api = await fixture.runtime.dispatchFetch(
    'https://center.example.com/api/extensions/' + id,
  );
  expect(api.status).toBe(200);
  expect((await api.json()).id).toBe(id);
  const slugAPI = '/api/extensions/Example/Extensions/plugins/greeting';
  for (const method of ['GET', 'HEAD']) {
    const selected = await fixture.runtime.dispatchFetch(
      'https://center.example.com' + slugAPI + '?version=1.0.0',
      { method },
    );
    expect(selected.status).toBe(200);
    if (method === 'HEAD') expect(await selected.text()).toBe('');
    else
      expect(await selected.json()).toMatchObject({
        id,
        version: '1.0.0',
        latest_version: '1.0.0',
      });
  }
  expect(
    (
      await fixture.runtime.dispatchFetch(
        'https://center.example.com' + slugAPI + '?version=9.9.9',
      )
    ).status,
  ).toBe(404);
});

test('every approved extension has a crawlable, server-rendered detail page', async () => {
  const items = JSON.parse(readFileSync('web/catalog.fixture.json', 'utf8'));
  for (const item of items)
    await fixture.db
      .prepare('INSERT INTO extensions VALUES (?, ?, ?)')
      .bind(item.id, JSON.stringify(item), item.added_at)
      .run();
  const index = await (
    await fixture.runtime.dispatchFetch('https://center.example.com/extensions/sitemap.xml')
  ).text();
  const catalog = new JSDOM(
    await (await fixture.runtime.dispatchFetch('https://center.example.com/extensions/')).text(),
  );
  try {
    for (const item of items) {
      const path =
          '/extensions/' + item.repository + (item.subdirectory ? '/' + item.subdirectory : ''),
        canonical = 'https://vis.blockether.com' + path;
      expect(index).toContain('<loc>' + canonical + '</loc>');
      const card = catalog.window.document.querySelector('.card-main[href="' + path + '"]');
      expect(card.closest('.extension-card').dataset.name).toBe(item.repository.toLowerCase());
      expect(card.querySelector('h3').textContent).toBe(
        item.repository.toLowerCase().split('/')[1],
      );
      const response = await fixture.runtime.dispatchFetch(
        'https://center.example.com' + path + '?view=list',
      );
      expect(response.status).toBe(200);
      expect(response.headers.get('x-robots-tag')).toBeNull();
      const detail = new JSDOM(await response.text());
      try {
        const d = detail.window.document;
        expect(d.querySelector('#detail h1').textContent).toBe(item.repository.toLowerCase());
        expect(d.querySelector('#install-command').textContent).toContain(
          "--version '" + item.version + "'",
        );
        expect(d.querySelector('#source-link').href).toContain(item.revision);
        expect(d.querySelector('link[rel="canonical"]').href).toBe(canonical);
        expect(d.querySelector('meta[name="robots"]').content).toMatch(/^index, follow/);
        expect(d.querySelector('meta[name="description"]').content).toBe(item.description);
        expect(
          JSON.parse(d.querySelector('script[type="application/ld+json"]').textContent).mainEntity
            .codeRepository,
        ).toBe(item.repository_url);
      } finally {
        detail.window.close();
      }
    }
  } finally {
    catalog.window.close();
  }
});
test('discovery fails explicitly rather than publishing an empty catalog when D1 is unavailable', async () => {
  for (const path of ['/extensions/sitemap.xml', '/extensions/llms.txt']) {
    const response = await worker.fetch(
      new Request('https://center.example.com' + path),
      {},
      { waitUntil() {} },
    );
    expect(response.status).toBe(503);
    expect(response.headers.get('cache-control')).toBe('no-store');
  }
});

test('interactive inspections share an hourly GitHub budget', async () => {
  const hour = new Date().toISOString().slice(0, 13);
  expect((await post('/api/preview')).status).toBe(200);
  const charged = await fixture.db
    .prepare('SELECT calls FROM github_budget WHERE hour=?')
    .bind(hour)
    .first();
  expect(charged.calls).toBeGreaterThanOrEqual(16);
  expect(charged.calls % 16).toBe(0);
  await fixture.db.prepare('UPDATE github_budget SET calls=1192 WHERE hour=?').bind(hour).run();
  fixture.controls.requests = [];
  const refused = await post('/api/preview');
  expect(refused.status).toBe(429);
  expect((await refused.json()).error).toContain('hourly GitHub budget');
  expect(refused.headers.get('Retry-After')).toBe('60');
  expect(fixture.controls.requests.some((url) => url.includes('api.github.com'))).toBe(false);
});

test('a saturated review queue refuses new submissions instead of growing', async () => {
  await fixture.db
    .prepare(
      "INSERT INTO submissions (id, extension_id, revision, metadata, submitted_at) WITH RECURSIVE queued(i) AS (SELECT 1 UNION ALL SELECT i+1 FROM queued WHERE i<500) SELECT printf('%024d',i),printf('%024d',i),printf('%040d',i),'{}','2026-01-01T00:00:00.000Z' FROM queued",
    )
    .run();
  const response = await post('/api/submissions', { revision: fixture.revision });
  expect(response.status).toBe(429);
  expect((await response.json()).error).toContain('review queue is full');
  expect(response.headers.get('Retry-After')).toBe('60');
  expect((await fixture.db.prepare('SELECT COUNT(*) AS n FROM submissions').first()).n).toBe(500);
});

test('detail reads are cached and an impossible version never reaches the database', async () => {
  const pending = await (await post('/api/submissions', { revision: fixture.revision })).json();
  for (const sql of moderationStatements('approve', pending.id)) await fixture.db.prepare(sql).run();
  const id = await identity('https://github.com/example/extensions\nplugins/greeting');
  const first = await fixture.runtime.dispatchFetch(
    'https://center.example.com/api/extensions/' + id,
  );
  expect(first.status).toBe(200);
  expect(first.headers.get('cache-control')).toContain('max-age=60');
  await fixture.db.prepare('DELETE FROM extensions').run();
  const cached = await fixture.runtime.dispatchFetch(
    'https://center.example.com/api/extensions/' + id,
  );
  expect(cached.status).toBe(200);
  expect((await cached.json()).name).toBe('vis-greeter');
  for (const version of ["1.0.0' OR 1=1", '1.0', 'latest', '1.0.0.0'])
    expect(
      (
        await fixture.runtime.dispatchFetch(
          'https://center.example.com/api/extensions/' + id + '?version=' + encodeURIComponent(version),
        )
      ).status,
    ).toBe(404);
});
