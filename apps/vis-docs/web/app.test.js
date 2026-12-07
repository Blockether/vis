// @vitest-environment jsdom
import { afterEach, expect, test, vi } from 'vitest';
import { mount, installCommand } from './app.js';
import fixtures from './catalog.fixture.json';
import {
  detailHTML,
  filters,
  filterURL,
  installCommandHTML,
  previewHTML,
  shellHTML,
} from './render.js';
import { readFileSync } from 'node:fs';
const item = fixtures.at(-1);
const tick = async () => {
  for (let i = 0; i < 20; i++) await Promise.resolve();
};
const $ = (selector) => document.querySelector(selector);
let dispose;
afterEach(() => {
  dispose?.();
  document.body.replaceChildren();
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
  window.history.replaceState(null, '', '/');
});
function setup(
  request = vi.fn(async (path) => ({
    ok: true,
    json: async () => (path === '/api/extensions' ? { extensions: fixtures } : item),
  })),
  touch = false,
) {
  document.body.innerHTML = '<div id="app"></div>';
  vi.spyOn(window, 'scrollTo').mockImplementation(() => {});
  const media = { matches: touch, addEventListener: vi.fn(), removeEventListener: vi.fn() };
  vi.stubGlobal('matchMedia', () => media);
  window.HTMLElement.prototype.scrollIntoView = vi.fn();
  window.HTMLDialogElement.prototype.showModal = function () {
    this.open = true;
  };
  window.HTMLDialogElement.prototype.close = function () {
    this.open = false;
    this.dispatchEvent(new window.Event('close'));
  };
  window.turnstile = {
    render: vi.fn((node, options) => {
      options.callback('fixture-' + options.action);
      return 'widget';
    }),
    remove: vi.fn(),
  };
  dispose = mount($('#app'), request);
  $('#turnstile-widget').dataset.sitekey = 'test-site-key';
  return request;
}
function change(selector, value, type = 'input') {
  $(selector).value = value;
  $(selector).dispatchEvent(new window.Event(type, { bubbles: true }));
}
function choose(selector, value) {
  const select = $(selector);
  const trigger = select.closest('.vis-select')?.querySelector('[role="combobox"]');
  expect(trigger).not.toBeNull();
  expect(trigger).toBeDefined();
  expect(select.hidden).toBe(true);
  trigger.click();
  const label = [...select.options].find((option) => option.value === value).label;
  const list = document.getElementById(trigger.getAttribute('aria-controls'));
  const option = [...list.querySelectorAll('[role="option"]')].find(
    (node) => node.textContent.trim() === label,
  );
  expect(option).toBeDefined();
  option.click();
  expect(trigger.textContent).toContain(label);
}
function names() {
  return [...document.querySelectorAll('[data-name]')].map((e) => e.dataset.name);
}

test('catalog opens as responsive results and filters by author-defined tags and author', async () => {
  setup();
  await tick();
  expect($('#detail-page').hidden).toBe(true);
  expect($('#results').hasAttribute('data-view')).toBe(false);
  expect(names()).toHaveLength(6);
  $('[data-tag="local"]').click();
  expect(names()).toEqual(['example/local-models']);
  $('[data-catalog-filter="all"]').click();
  change('#search', 'example');
  expect(names()).toHaveLength(6);
  change('#search', 'vis-agent');
  expect(names()).toHaveLength(6);
  change('#search', 'absent');
  expect(names()).toHaveLength(0);
  expect($('#results').textContent).toContain('No matching extensions');
  $('#clear-filters').click();
  expect(names()).toHaveLength(6);
});
test('every extension uses its GitHub owner/repository as its catalog name', async () => {
  setup();
  await tick();
  for (const entry of fixtures) {
    const [owner, repository] = entry.repository.toLowerCase().split('/');
    const card = $(`[data-name="${owner}/${repository}"]`);
    expect(card.querySelector('.card-main h3').textContent).toBe(repository);
    expect(card.querySelector('.card-publisher').textContent).toBe(`${owner} · v${entry.version}`);
  }
  expect($('#results .repository-link')).toBeNull();
  expect($('#results .tag')).toBeNull();
  $(`[data-name="${item.repository.toLowerCase()}"] .card-main`).click();
  await tick();
  expect($('#detail h1').textContent).toBe(item.repository.toLowerCase());
  expect($('#github-owner').textContent).toBe(item.owner);
  expect($('#github-owner').href).toBe('https://github.com/' + item.owner);
  expect($('.project-details .facts').textContent).not.toContain('Python package');
  for (const command of ['versions', 'update', 'rollback']) {
    expect($('#detail').textContent).toContain(
      `vis-agent extension ${command} '${item.repository.toLowerCase()}/${item.subdirectory}'`,
    );
    expect($('#detail').textContent).not.toContain(`vis-agent extension ${command} '${item.name}'`);
  }
});

test('project details and submission previews identify extensions by repository slug', () => {
  for (const entry of fixtures) {
    for (const render of [detailHTML, previewHTML]) {
      document.body.innerHTML = render(entry);
      const facts = Object.fromEntries(
        [...document.querySelectorAll('.facts dt')].map((term) => [
          term.textContent,
          term.nextElementSibling.textContent,
        ]),
      );
      expect(facts.Extension).toBe(entry.repository.toLowerCase());
      expect(facts).not.toHaveProperty('Python package');
    }
  }
});

test('sort controls affect real results and persist when the search form is submitted', async () => {
  setup();
  await tick();
  expect(names()[0]).toBe('example/github-tools');
  for (const [sort, expected] of [
    ['downloads', 'example/web-search'],
    ['updated', 'example/extension-examples'],
    ['newest', 'example/extension-examples'],
    ['name', 'example/browser-tools'],
  ]) {
    choose('#sort', sort);
    expect(names()[0]).toBe(expected);
  }
  const submit = new window.Event('submit', { bubbles: true, cancelable: true });
  $('#filters').dispatchEvent(submit);
  expect(submit.defaultPrevented).toBe(true);
  expect(window.location.search).toBe('?sort=name');
  expect(names()[0]).toBe('example/browser-tools');
});

test('dropdown keys stay in the control and browser navigation refreshes its visible value', async () => {
  setup();
  await tick();
  const select = $('#sort');
  const trigger = select.closest('.vis-select').querySelector('[role="combobox"]');
  const key = (value) =>
    trigger.dispatchEvent(
      new window.KeyboardEvent('keydown', { key: value, bubbles: true, cancelable: true }),
    );
  const original = select.value;
  trigger.focus();
  key('/');
  expect(document.activeElement).toBe(trigger);
  key('ArrowDown');
  expect(trigger.getAttribute('aria-expanded')).toBe('true');
  expect(document.activeElement).toBe(trigger);
  key('End');
  expect(select.value).toBe(original);
  key('Escape');
  expect(select.value).toBe(original);
  expect(trigger.getAttribute('aria-expanded')).toBe('false');
  expect(document.activeElement).toBe(trigger);
  key('End');
  key('Enter');
  expect(select.value).toBe([...select.options].at(-1).value);
  expect(trigger.textContent).toContain(select.selectedOptions[0].label);

  window.history.replaceState(null, '', '/extensions/?sort=updated');
  window.dispatchEvent(new window.PopStateEvent('popstate'));
  await tick();
  expect(select.value).toBe('updated');
  expect(trigger.textContent).toContain(select.selectedOptions[0].label);
  expect(names()[0]).toBe('example/extension-examples');
});

test.each(['grid', 'list'])(
  'the catalog has no manual layout controls or state, including with view=%s in the URL',
  async (view) => {
    const search = '?sort=name&view=' + view;
    const state = filters(search);
    expect(state).toEqual({ q: '', tag: '', official: false, sort: 'name' });
    expect(filterURL(state)).toBe('/extensions/?sort=name');
    const server = document.createElement('div');
    server.innerHTML = shellHTML({ items: fixtures, search });
    expect(server.querySelector('.view-switch,[name=view],[data-view]')).toBeNull();
    expect(server.querySelectorAll('.extension-card')).toHaveLength(6);
    expect(
      [...server.querySelectorAll('[data-catalog-filter]')].every(
        (link) => !new URL(link.href).searchParams.has('view'),
      ),
    ).toBe(true);
    window.history.replaceState(null, '', '/extensions/' + search);
    setup();
    await tick();
    expect($('.view-switch,[name=view],[data-view]')).toBeNull();
    expect(names()[0]).toBe('example/browser-tools');
    change('#sort', 'updated', 'change');
    expect(window.location.search).toBe('?sort=updated');
    expect($('.view-switch,[name=view],[data-view]')).toBeNull();
  },
);

test('catalog CSS uses a two-column grid on wide screens and border-separated rows below it', () => {
  const style = document.createElement('style');
  style.textContent = readFileSync('web/style.css', 'utf8');
  document.body.append(style);
  const rules = [...style.sheet.cssRules];
  expect(
    rules
      .find((rule) => rule.selectorText === '#results')
      .style.getPropertyValue('grid-template-columns'),
  ).toBe('repeat(2, minmax(0, 1fr))');
  const compact = rules.find((rule) => rule.conditionText === '(max-width: 1200px)');
  expect(compact).toBeDefined();
  const compactStyle = (selector) =>
    [...compact.cssRules].find((rule) => rule.selectorText === selector).style;
  expect(compactStyle('#results').getPropertyValue('grid-template-columns')).toBe('1fr');
  expect(compactStyle('#results').getPropertyValue('gap')).toBe('0px');
  expect(
    ['top', 'right', 'bottom', 'left'].map((side) =>
      compactStyle('.extension-card').getPropertyValue('border-' + side + '-width'),
    ),
  ).toEqual(['0px', '0px', '1px', '0px']);
  expect(compactStyle('.extension-card:first-child').getPropertyValue('border-top-width')).toBe(
    '1px',
  );
  expect(style.textContent).not.toMatch(/data-view|view-switch/);
});

test('every native select carries the same chevron as a mounted dropdown trigger', () => {
  const style = document.createElement('style');
  style.textContent = readFileSync('web/style.css', 'utf8');
  document.body.append(style);
  const field = [...style.sheet.cssRules].find((rule) => rule.selectorText === 'select').style,
    chevron = readFileSync('../../resources/vis-docs/assets/select.js', 'utf8').match(
      /icon\('([^']+)'\)/,
    )[1];
  for (const property of ['-webkit-appearance', 'appearance'])
    expect(field.getPropertyValue(property)).toBe('none');
  expect(field.getPropertyValue('background-image')).toContain("d='" + chevron + "'");
  expect(field.getPropertyValue('background-position')).toBe('calc(100% - 0.75rem) center');
  expect(field.getPropertyValue('background-size')).toBe('0.875rem');
  expect(field.getPropertyValue('padding-right')).toBe('2rem');
});

test('the search field and the sort control share one toolbar line at every width', () => {
  const style = document.createElement('style');
  style.textContent = readFileSync('web/style.css', 'utf8');
  document.body.append(style);
  const rules = [...style.sheet.cssRules],
    declaration = (selector) => rules.find((rule) => rule.selectorText === selector).style;
  expect(declaration('.toolbar').getPropertyValue('grid-template-columns')).toBe(
    'minmax(0, 1fr) auto',
  );
  // Collapsing the toolbar to a single column on narrow screens dropped the sort control onto a
  // second line under the search field, so the narrow query only tightens the gap.
  const narrow = [...rules.find((rule) => rule.conditionText === '(max-width: 820px)').cssRules],
    narrowToolbar = narrow.find((rule) => rule.selectorText === '.toolbar').style;
  expect(narrowToolbar.getPropertyValue('grid-template-columns')).toBe('');
  expect(narrowToolbar.getPropertyValue('gap')).toBe('0.5rem');
  expect(narrow.some((rule) => rule.selectorText.includes('.sort-field'))).toBe(false);
});

test('release controls retain pointer and touch targets, including native no-JS fallbacks', () => {
  const style = document.createElement('style');
  style.textContent = readFileSync('web/style.css', 'utf8');
  document.body.append(style);
  const rules = [...style.sheet.cssRules],
    touch = [...rules.find((rule) => rule.conditionText === '(pointer: coarse)').cssRules];
  for (const [selector, property, value] of [
    ['.version-picker select', 'height', 'var(--field-height)'],
    ['.release-history a', 'min-height', '1.75rem'],
    ['.install-section summary', 'min-height', '1.75rem'],
  ])
    expect(
      rules.find((rule) => rule.selectorText === selector).style.getPropertyValue(property),
    ).toBe(value);
  for (const selector of ['.release-history a', '.install-section summary'])
    expect(
      touch.find((rule) => rule.selectorText === selector).style.getPropertyValue('min-height'),
    ).toBe('2.75rem');  // Dropdowns are short on desktop, but a touch screen keeps the 44 px target.
  const theme = document.createElement('style');
  theme.textContent = readFileSync('../../resources/vis-docs/assets/theme.css', 'utf8');
  document.body.append(theme);
  const themeRules = [...theme.sheet.cssRules],
    height = (list) =>
      list.find((rule) => rule.selectorText === ':root').style.getPropertyValue('--field-height');
  expect(height(themeRules)).toBe('2.375rem');
  expect(
    height([...themeRules.find((rule) => rule.conditionText === '(pointer: coarse)').cssRules]),
  ).toBe('2.75rem');
});
test('extension detail spacing overrides prose margins without changing README typography', () => {
  document.body.innerHTML = shellHTML({
    item: { ...item, releases: [item], latest_version: item.version },
  });
  const style = document.createElement('style');
  style.textContent =
    readFileSync('../../resources/vis-docs/assets/theme.css', 'utf8') +
    '\n' +
    readFileSync('web/style.css', 'utf8');
  document.body.append(style);
  const css = (selector) => window.getComputedStyle($(selector));
  expect(css('.back-button').display).toBe('inline-flex');
  expect(css('.detail-heading .extension-title').display).toBe('flex');
  expect(css('.detail-heading .extension-title').marginBottom).toBe('1rem');
  expect(css('.detail-heading h1').marginBottom).toBe('0px');
  expect(css('.install-section').gap).toBe('1rem');
  expect(css('.install-section > h2').marginTop).toBe('0px');
  expect(css('#version-help').marginTop).toBe('0px');
  expect(css('#install-command').marginTop).toBe('0px');
  expect(css('.detail-heading p').textAlign).toBe('start');
  expect(css('#version-help').textAlign).toBe('start');
  expect(css('.release-history ol').marginTop).toBe('0.5rem');
  expect(css('.package-readme p').textAlign).toBe('justify');
  // Source and owner links remain available in project details.
  expect(css('#github-owner').display).toBe('inline');
  expect(css('#github-owner').minHeight).toBe(
    css('.project-details .facts dd a:not(#github-owner)').minHeight,
  );
  expect($('.detail-heading .repository-link')).toBeNull();
  expect($('.detail-heading .tag')).toBeNull();
  expect($('#source-link').href).toBe(item.source_url);
});
test('the Tags heading keeps the section gap below the Extensions filters', () => {
  document.body.innerHTML = shellHTML({ items: fixtures });
  const style = document.createElement('style');
  style.textContent =
    readFileSync('../../resources/vis-docs/assets/theme.css', 'utf8') +
    '\n' +
    readFileSync('web/style.css', 'utf8');
  document.body.append(style);
  const headings = document.querySelectorAll('#catalog-filters .nav-sec');
  expect([...headings].map((node) => node.textContent)).toEqual(['Extensions', 'Tags']);
  expect(window.getComputedStyle(headings[0]).marginTop).toBe('0px');
  expect(window.getComputedStyle(headings[1]).marginTop).toBe('1.6rem');
});
test('repository anti-spam check is separated from the review button', () => {
  const style = document.createElement('style');
  style.textContent = readFileSync('web/style.css', 'utf8');
  document.body.append(style);
  const rule = [...style.sheet.cssRules].find((rule) => rule.selectorText === '#turnstile-widget');
  expect(rule?.style.getPropertyValue('margin-top')).toBe('1.5rem');
});

test('detail page has GitHub source, a pinned subdirectory command and working back navigation', async () => {
  setup();
  await tick();
  $(`[data-name="${item.repository.toLowerCase()}"] .card-main`).click();
  await tick();
  expect($('#catalog-page').hidden).toBe(true);
  expect($('#detail-page').hidden).toBe(false);
  expect(window.location.pathname).toBe(
    '/extensions/example/extension-examples/extensions/greeting',
  );
  expect($('link[rel="canonical"]').href).toBe(
    'https://vis.blockether.com/extensions/example/extension-examples/extensions/greeting',
  );
  expect($('meta[property="og:title"]').content).toBe(
    item.repository.toLowerCase() + ' · Vis · Blockether',
  );
  expect($('meta[name="description"]').content).toBe(item.description);
  expect($('#install-command').textContent).toBe(installCommand(item));
  expect(installCommand(item)).toBe(
    [
      'vis-agent extension install',
      "'example/extension-examples/extensions/greeting'",
      "--version '1.0.0'",
      '--project',
      '--trust',
    ].join(' \\\n  '),
  );
  expect(installCommand(item)).toContain("--version '1.0.0'");
  expect(installCommand(item)).not.toMatch(/registry|zip/i);
  expect(installCommand({ ...item, subdirectory: "tools/O'Reilly" })).toContain(
    "'example/extension-examples/tools/O'\\''Reilly'",
  );
  expect($('#source-link').href).toBe(item.source_url);
  const writeText = vi.fn().mockResolvedValue();
  Object.defineProperty(navigator, 'clipboard', { value: { writeText }, configurable: true });
  $('#copy-command').click();
  await tick();
  expect(writeText).toHaveBeenCalledWith(installCommand(item));
  $('#back-to-catalog').click();
  await tick();
  expect($('#catalog-page').hidden).toBe(false);
  expect($('link[rel="canonical"]').href).toBe('https://vis.blockether.com/extensions/');
  expect(document.querySelectorAll('link[rel="canonical"]')).toHaveLength(1);
  expect($('meta[property="og:title"]').content).toBe('Extension Center · Vis · Blockether');
  expect(names()).toHaveLength(6);
});

test('README code blocks are highlighted, including TOML and YAML', async () => {
  (0, eval)(readFileSync('../../resources/vis-docs/assets/prism.min.js', 'utf8'));
  const readme = [
    '```toml\n[project]\nname = "greeting"\n```',
    '```yaml\nextensions:\n  - greeting\n```',
    '```bash\nvis-agent extension list --global\n```',
  ].join('\n\n');
  setup(
    vi.fn(async (path) => ({
      ok: true,
      json: async () =>
        path === '/api/extensions'
          ? { extensions: fixtures }
          : { ...item, readme, readme_format: 'md' },
    })),
  );
  try {
    await tick();
    $(`[data-name="${item.repository.toLowerCase()}"] .card-main`).click();
    await tick();
    for (const language of ['toml', 'yaml', 'bash'])
      expect($(`.package-readme code.language-${language} .token`)).not.toBeNull();
  } finally {
    delete window.Prism;
  }
});
test('a server-rendered detail page keeps the install command tokens when Prism runs', () => {
  (0, eval)(readFileSync('../../resources/vis-docs/assets/prism.min.js', 'utf8'));
  const detail = { ...item, readme: '```bash\necho "hello"\n```', readme_format: 'md' };
  document.body.innerHTML = `<div id="app">${shellHTML({ item: detail, items: fixtures })}</div>`;
  vi.stubGlobal('matchMedia', () => ({
    matches: false,
    addEventListener: vi.fn(),
    removeEventListener: vi.fn(),
  }));
  const own = document.createElement('code');
  own.innerHTML = installCommandHTML(detail);
  try {
    dispose = mount($('#app'), vi.fn(async () => ({ ok: true, json: async () => ({}) })), {
      item: detail,
      items: fixtures,
    });
    expect($('.package-readme code.language-bash .token')).not.toBeNull();
    expect($('#install-command code').innerHTML).toBe(own.innerHTML);
  } finally {
    delete window.Prism;
  }
});
test('install choices render highlighted multiline shell commands and reset copy feedback', async () => {
  setup();
  await tick();
  $('.card-main').click();
  await tick();
  expect($('#install-scope').value).toBe('project');
  expect($('#install-command .token.function').textContent).toBe('vis-agent extension install');
  expect($('#install-command .token.keyword').textContent).toBe('--version');
  expect($('#install-command .token.string').textContent).toBe(
    "'example/extension-examples/extensions/greeting'",
  );
  expect($('#install-command').textContent.split('\n')).toHaveLength(5);
  const writeText = vi.fn().mockResolvedValue();
  Object.defineProperty(navigator, 'clipboard', { value: { writeText }, configurable: true });
  $('#copy-command').click();
  await tick();
  expect($('#copy-command').textContent).toBe('Copied');
  choose('#install-scope', 'global');
  expect($('#install-command').textContent).toBe(installCommand(item, 'global'));
  expect($('#install-command').textContent).toContain('--global');
  expect($('#install-command').textContent).not.toContain('--project');
  expect($('#install-scope-help').textContent).toContain('~/.vis/extensions');
  expect($('#install-scope-help').textContent).toContain('record it in vis.yml');
  expect($('#install-scope-help code').textContent).toBe('--save');
  expect($('#install-scope-help a').getAttribute('href')).toBe(
    '/extension-packages.html#save-an-installation-in-configuration',
  );
  expect($('#copy-command').textContent).toBe('Copy install command');
  expect($('#copy-status').textContent).toBe('');
  $('#copy-command').click();
  await tick();
  expect(writeText).toHaveBeenLastCalledWith(installCommand(item, 'global'));
  choose('#install-scope', 'project');
  expect($('#install-command').textContent).toBe(installCommand(item));
});

test('a pending clipboard result cannot report success for a changed scope', async () => {
  setup();
  await tick();
  $('.card-main').click();
  await tick();
  let complete;
  const writeText = vi.fn(
    () =>
      new Promise((resolve) => {
        complete = resolve;
      }),
  );
  Object.defineProperty(navigator, 'clipboard', { value: { writeText }, configurable: true });
  $('#copy-command').click();
  expect($('#copy-command').disabled).toBe(true);
  expect($('#copy-status').textContent).toBe('Copying…');
  change('#install-scope', 'global', 'change');
  complete();
  await tick();
  expect($('#copy-command').disabled).toBe(false);
  expect($('#copy-command').textContent).toBe('Copy install command');
  expect($('#copy-status').textContent).toBe('');
});

test.each(['unavailable', 'denied'])('copy works when Clipboard API is %s', async (failure) => {
  setup();
  await tick();
  $('.card-main').click();
  await tick();
  Object.defineProperty(navigator, 'clipboard', {
    value:
      failure === 'unavailable'
        ? undefined
        : { writeText: vi.fn().mockRejectedValue(new Error('Denied')) },
    configurable: true,
  });
  const execCommand = vi.fn(() => {
    expect(window.getSelection().toString()).toBe(installCommand(item));
    return true;
  });
  Object.defineProperty(document, 'execCommand', { value: execCommand, configurable: true });
  $('#copy-command').click();
  await tick();
  expect(execCommand).toHaveBeenCalledWith('copy');
  expect($('#copy-command').textContent).toBe('Copied');
});

test('copy failure selects the command for manual copying without claiming success', async () => {
  setup();
  await tick();
  $('.card-main').click();
  await tick();
  Object.defineProperty(navigator, 'clipboard', { value: undefined, configurable: true });
  Object.defineProperty(document, 'execCommand', { value: vi.fn(() => false), configurable: true });
  $('#copy-command').click();
  await tick();
  expect(window.getSelection().toString()).toBe($('#install-command').textContent);
  expect($('#copy-status').textContent).toContain('Copy the selected command');
  expect($('#copy-command').textContent).toBe('Copy install command');
});

test('untrusted metadata remains text and unsafe links are not rendered', async () => {
  const malicious = {
    ...item,
    description: '<img src=x onerror=alert(1)>',
    readme_url: 'javascript:alert(1)',
  };
  setup(async (path) => ({
    ok: true,
    json: async () => (path === '/api/extensions' ? { extensions: [malicious] } : malicious),
  }));
  await tick();
  $('.card-main').click();
  await tick();
  expect($('#detail-page').textContent).toContain(malicious.description);
  expect($('#detail-page img')).toBeNull();
  expect(document.querySelector('a[href^="javascript:"]')).toBeNull();
});

test('loading, failure, retry and empty catalog have recovery actions', async () => {
  let fail = true;
  setup(async () => {
    if (fail) throw new Error('offline');
    return { ok: true, json: async () => ({ extensions: [] }) };
  });
  expect(document.body.textContent).toContain('Loading extensions');
  await tick();
  expect(document.body.textContent).toContain('Could not load');
  fail = false;
  $('#retry').click();
  await tick();
  expect($('#results').textContent).toContain('No repositories yet');
  expect($('#empty-add')).toBeNull();
  expect(
    [...document.querySelectorAll('#catalog-page button')].filter(
      (button) => button.textContent === 'Add a repository',
    ),
  ).toHaveLength(1);
  $('#submit-open').click();
  expect($('#submit-dialog').open).toBe(true);
});

test('the repository dialog has an accessible X, locks background scrolling and restores focus', async () => {
  setup(undefined, true);
  await tick();
  $('#submit-open').click();
  const close = $('#submit-close');
  expect(close.getAttribute('aria-label')).toBe('Close repository dialog');
  expect(close.querySelector('svg[aria-hidden="true"]')).not.toBeNull();
  expect(document.body.style.overflow).toBe('hidden');
  expect(document.activeElement).toBe(close);
  $('.dialog-body').scrollTop = 200;
  close.click();
  expect($('.dialog-body').scrollTop).toBe(0);
  expect($('#submit-dialog').open).toBe(false);
  expect(document.body.style.overflow).toBe('');
  expect(document.activeElement).toBe($('#submit-open'));
});

test('submission previews a GitHub link and pins the reviewed revision when adding', async () => {
  const request = setup();
  await tick();
  $('#submit-open').click();
  const form = $('#repository-form');
  expect(form.querySelector('input[type=file],input[type=password]')).toBeNull();
  change('[name=repository_url]', item.repository_url);
  change('[name=subdirectory]', item.subdirectory);
  form.dispatchEvent(new window.Event('submit', { cancelable: true }));
  await tick();
  const [path, options] = request.mock.calls.at(-1);
  expect(path).toBe('/api/preview');
  expect(JSON.parse(options.body)).toEqual({
    repository_url: item.repository_url,
    subdirectory: item.subdirectory,
    turnstile_token: 'fixture-extension-preview',
  });
  expect($('#submit-confirm').hidden).toBe(false);
  expect($('#preview').textContent).toContain('Repository checks passed');
  expect($('#preview').textContent).toContain('Public GitHub repository');
  expect($('#preview').textContent).toContain('Files for each declared runtime are present.');
  expect($('#preview').textContent).toContain('vis-agent');
  expect($('#preview a[href="' + item.manifest_url + '"]').textContent).toBe('vis-extension.json');
  expect($('#preview').textContent).toContain('not a code audit');
  expect(document.activeElement).toBe($('#submit-step'));
  $('#submit-confirm').click();
  await tick();
  const submission = request.mock.calls.find(
    ([path, opts]) => path === '/api/submissions' && opts?.method === 'POST',
  );
  expect(JSON.parse(submission[1].body).turnstile_token).toBe('fixture-extension-submit');
  expect($('#notice').textContent).toContain('moderation');
  expect(JSON.parse(submission[1].body).revision).toBe(item.revision);
  expect($('#submit-dialog').open).toBe(false);
  expect(form.elements.repository_url.value).toBe('');
});

test('editing or closing a submission invalidates late preview results', async () => {
  let resolve;
  setup((path) =>
    path === '/api/extensions'
      ? Promise.resolve({ ok: true, json: async () => ({ extensions: fixtures }) })
      : new Promise((r) => {
          resolve = r;
        }),
  );
  await tick();
  $('#submit-open').click();
  change('[name=repository_url]', item.repository_url);
  $('#repository-form').dispatchEvent(new window.Event('submit', { cancelable: true }));
  $('#submit-close').click();
  resolve({ ok: true, json: async () => item });
  await tick();
  expect($('#submit-confirm').hidden).toBe(true);
  expect($('#preview').textContent).toBe('');
  $('#submit-open').click();
  expect($('#review-submit').disabled).toBe(false);
});

test('keyboard search and result navigation remain available', async () => {
  setup();
  await tick();
  document.body.dispatchEvent(new window.KeyboardEvent('keydown', { key: '/', bubbles: true }));
  expect(document.activeElement.id).toBe('search');
  $('#search').dispatchEvent(
    new window.KeyboardEvent('keydown', { key: 'ArrowDown', bubbles: true }),
  );
  expect(document.activeElement.classList.contains('card-main')).toBe(true);
});

test('the catalog uses the documentation stylesheet and three-column page shell', async () => {
  setup();
  await tick();
  const build = readFileSync('build.mjs', 'utf8');
  expect(build).toContain('resources/vis-docs/assets');
  expect(readFileSync('dist/assets/theme.css')).toEqual(
    readFileSync('../../resources/vis-docs/assets/theme.css'),
  );
  expect($('.top .brand').textContent).toBe('Vis');
  expect($('.top .brand').getAttribute('href')).toBe('/');
  expect($('.top .center-link').getAttribute('aria-label')).toBe('Extension Center');
  expect($('.top .center-link').getAttribute('title')).toBe('Extension Center');
  expect($('.top .center-link svg').getAttribute('aria-hidden')).toBe('true');
  expect($('.top .center-link').textContent).toBe('');
  expect($('.top .center-link').getAttribute('href')).toBe('/extensions/');
  expect($('.top .center-link').getAttribute('aria-current')).toBe('location');
  expect($('.top .center-link').hasAttribute('target')).toBe(false);
  expect($('.shell > .side #catalog-filters')).not.toBeNull();
  expect($('.shell > .main > .content #catalog-page')).not.toBeNull();
  expect($('.shell > .toc')).not.toBeNull();
  expect($('[data-catalog-filter="all"]').classList.contains('active')).toBe(true);
  expect($('.eyebrow')).toBeNull();
});

test('the mobile catalog drawer traps focus, closes on Escape and applies tags', async () => {
  setup(undefined, true);
  await tick();
  const toggle = $('#navtoggle');
  expect($('#catalog-navigation').inert).toBe(true);
  const open = () => {
    toggle.checked = true;
    toggle.dispatchEvent(new window.Event('change'));
  };
  open();
  expect(toggle.getAttribute('aria-expanded')).toBe('true');
  expect($('.main').inert).toBe(true);
  expect(document.body.style.overflow).toBe('hidden');
  [...document.querySelectorAll('.side a')].at(-1).focus();
  document.activeElement.dispatchEvent(
    new window.KeyboardEvent('keydown', { key: 'Tab', bubbles: true, cancelable: true }),
  );
  expect(document.activeElement).toBe(toggle);
  toggle.dispatchEvent(
    new window.KeyboardEvent('keydown', { key: 'Escape', bubbles: true, cancelable: true }),
  );
  expect(toggle.checked).toBe(false);
  expect($('.main').inert).toBe(false);
  expect(document.body.style.overflow).toBe('');
  open();
  $('[data-tag="local"]').click();
  expect(names()).toEqual(['example/local-models']);
  expect(toggle.checked).toBe(false);
  expect(document.activeElement).toBe($('#search'));
});

test('detail section links scroll without losing the selected extension', async () => {
  setup();
  await tick();
  $('.card-main').click();
  await tick();
  const hash = window.location.hash;
  $('.toc a[href="#install"]').click();
  expect($('#install').scrollIntoView).toHaveBeenCalledWith({ block: 'start' });
  expect(window.location.hash).toBe(hash);
  expect($('#detail-page').hidden).toBe(false);
});

test('the hidden documentation navigation toggle is not styled as a full-width text field', async () => {
  setup();
  await tick();
  const style = document.createElement('style');
  style.textContent =
    readFileSync('../../resources/vis-docs/assets/theme.css', 'utf8') +
    readFileSync('web/style.css', 'utf8');
  document.body.append(style);
  expect(window.getComputedStyle($('#search')).width).toBe('100%');
  expect(window.getComputedStyle($('#navtoggle')).width).not.toBe('100%');
  expect($('#navtoggle').tabIndex).toBe(-1);
});

test('typing while Turnstile loads does not cancel the challenge', async () => {
  setup();
  await tick();
  const turnstile = window.turnstile;
  delete window.turnstile;
  $('#submit-open').click();
  change('[name=repository_url]', item.repository_url);
  const script = document.head.querySelector('script[src*="turnstile"]');
  window.turnstile = turnstile;
  script.dispatchEvent(new window.Event('load'));
  await tick();
  expect(turnstile.render).toHaveBeenCalledOnce();
  script.remove();
});

test('a browser named element is not mistaken for the loaded Turnstile API', async () => {
  setup();
  await tick();
  const api = window.turnstile;
  expect($('#turnstile')).toBeNull();
  // A named element must not be treated as the SDK, and our container must not claim its name.
  window.turnstile = $('#turnstile-widget');
  $('#submit-open').click();
  const script = document.head.querySelector('script[src*="turnstile"]');
  expect(script).not.toBeNull();
  window.turnstile = api;
  script.dispatchEvent(new window.Event('load'));
  await tick();
  expect(api.render).toHaveBeenCalledOnce();
  script.remove();
});

test('an expired or removed challenge cannot authorize a later form', async () => {
  const request = setup();
  await tick();
  $('#submit-open').click();
  const callbacks = window.turnstile.render.mock.calls.at(-1)[1];
  callbacks['expired-callback']();
  change('[name=repository_url]', item.repository_url);
  const before = request.mock.calls.length;
  $('#repository-form').dispatchEvent(new window.Event('submit', { cancelable: true }));
  await tick();
  expect(request.mock.calls).toHaveLength(before);
  expect($('#submit-status').textContent).toContain('anti-spam');
  $('#submit-close').click();
  callbacks.callback('late-token');
  expect($('#submit-dialog').open).toBe(false);
});

test('documentation links outside the catalog sidebar use normal same-tab navigation', async () => {
  setup();
  await tick();
  for (const link of [
    $('.top .brand'),
    ...document.querySelectorAll('#share a'),
  ]) {
    expect(link.target).toBe('');
    expect(new URL(link.href).origin).toBe(window.location.origin);
    let prevented;
    const listener = (event) => {
      prevented = event.defaultPrevented;
      event.preventDefault();
    };
    document.addEventListener('click', listener, { once: true });
    link.click();
    expect(prevented).toBe(false);
  }
});

test('repository scrolling remains scoped after visiting feedback on a detail page', async () => {
  setup();
  await tick();
  $('.card-main').click();
  await tick();
  $('#back-to-catalog').click();
  const feedbackBody = $('.feedback-dialog .dialog-body');
  feedbackBody.scrollTop = 77;
  $('#submit-open').click();
  const repositoryBody = $('#submit-dialog .dialog-body');
  repositoryBody.scrollTop = 200;
  $('#submit-close').click();
  expect(repositoryBody.scrollTop).toBe(0);
  expect(feedbackBody.scrollTop).toBe(77);
});

test('version selection changes the pinned detail, is linkable, and survives back navigation', async () => {
  const latest = {
      ...item,
      version: '1.2.0',
      revision: 'b'.repeat(40),
      source_url: item.repository_url + '/tree/' + 'b'.repeat(40),
    },
    older = { ...item, version: '1.0.0' };
  const releases = [latest, older].map((release) => ({
    ...release,
    release_tag: 'v' + release.version,
    release_url: item.repository_url + '/releases/tag/v' + release.version,
  }));
  const request = vi.fn(async (path) => ({
    ok: true,
    json: async () =>
      path === '/api/extensions'
        ? { extensions: [latest] }
        : {
            ...(path.includes('version=1.0.0') ? older : latest),
            latest_version: '1.2.0',
            releases,
          },
  }));
  setup(request);
  await tick();
  $('.card-main').click();
  await tick();
  expect($('#release-version').value).toBe('1.2.0');
  choose('#install-scope', 'global');
  choose('#release-version', '1.0.0');
  $('#version-form').dispatchEvent(new window.Event('submit', { bubbles: true, cancelable: true }));
  await tick();
  expect(window.location.search).toBe('?version=1.0.0');
  expect(window.location.pathname).toBe(
    '/extensions/example/extension-examples/extensions/greeting',
  );
  expect($('[data-release]').getAttribute('href')).toBe(
    '/extensions/example/extension-examples/extensions/greeting?version=1.2.0',
  );
  expect(request).toHaveBeenCalledWith('/api/extensions/' + item.id + '?version=1.0.0', undefined);
  expect($('#install-command').textContent).toContain("--version '1.0.0'");
  expect($('#release-version').value).toBe('1.0.0');
  expect($('#install-scope').value).toBe('global');
  expect($('#install-command').textContent).toBe(installCommand(older, 'global'));
  const writeText = vi.fn().mockResolvedValue();
  Object.defineProperty(navigator, 'clipboard', { value: { writeText }, configurable: true });
  $('#copy-command').click();
  await tick();
  expect(writeText).toHaveBeenCalledWith(installCommand(older, 'global'));
  expect($('#source-link').href).toBe(older.source_url);
  expect($('#version-help').textContent).toContain('different version');
  expect($('.release-history').textContent).toContain('Approved releases (2)');
  window.history.replaceState(
    null,
    '',
    '/extensions/example/extension-examples/extensions/greeting',
  );
  window.dispatchEvent(new window.PopStateEvent('popstate'));
  await tick();
  expect($('#release-version').value).toBe('1.2.0');
  for (const selector of ['#release-version', '#install-scope']) {
    const select = $(selector);
    const trigger = select.closest('.vis-select').querySelector('[role="combobox"]');
    expect(trigger.textContent).toContain(select.selectedOptions[0].label);
  }
  expect(document.querySelector('[role="listbox"]')).toBeNull();
});

test('slug deep links resolve the listing after catalog loading and preserve the version', async () => {
  const path = '/extensions/example/extension-examples/extensions/Greeting%20%26%20tools';
  const listing = { ...item, subdirectory: 'extensions/Greeting & tools' };
  window.history.replaceState(null, '', path + '?version=1.0.0');
  let resolveCatalog;
  const catalog = new Promise((resolve) => {
    resolveCatalog = resolve;
  });
  const request = setup(
    vi.fn(async (url) => ({
      ok: true,
      json: async () => (url === '/api/extensions' ? catalog : listing),
    })),
  );
  await tick();
  expect(request).toHaveBeenCalledTimes(1);
  resolveCatalog({ extensions: [listing] });
  await tick();
  expect($('#catalog-page').hidden).toBe(true);
  expect($('#detail-page').hidden).toBe(false);
  expect($('#detail h1').textContent).toBe(listing.repository);
  expect(request).toHaveBeenCalledWith('/api/extensions/' + item.id + '?version=1.0.0', undefined);
  expect(window.location.pathname + window.location.search).toBe(path + '?version=1.0.0');
  expect($('link[rel="canonical"]').href).toBe('https://vis.blockether.com' + path);
  expect($('#install-command').textContent).toContain("--version '1.0.0'");
});

test('unknown slug navigation shows a detail error rather than the catalog', async () => {
  window.history.replaceState(null, '', '/extensions/example/not-listed');
  const request = setup();
  await tick();
  expect(request).toHaveBeenCalledTimes(1);
  expect($('#catalog-page').hidden).toBe(true);
  expect($('#detail h1').textContent).toBe('Could not load this extension');
  expect($('#detail p').textContent).toBe('Repository not listed.');
  expect($('meta[name="robots"]').content).toBe('noindex, follow');
});

test('repository confirmation pins the selected release tag as well as its SHA', async () => {
  const request = vi.fn(async (path) => ({
    ok: true,
    json: async () =>
      path === '/api/extensions'
        ? { extensions: [] }
        : { ...item, source_paths: [], release_tag: 'vis-greeter/v1.0.0' },
  }));
  setup(request);
  await tick();
  $('#submit-open').click();
  change('#repository-url', item.repository_url);
  change('#release-tag', 'vis-greeter/v1.0.0');
  $('#repository-form').dispatchEvent(
    new window.Event('submit', { bubbles: true, cancelable: true }),
  );
  await tick();
  $('#submit-confirm').click();
  await tick();
  const body = JSON.parse(request.mock.calls.find(([path]) => path === '/api/submissions')[1].body);
  expect(body.release_tag).toBe('vis-greeter/v1.0.0');
  expect(body.revision).toBe(item.revision);
});

test('official badges survive client navigation without trusting API status flags', async () => {
  const official = {
    ...item,
    repository: 'Blockether/vis-lang-python',
    repository_url: 'https://github.com/Blockether/vis-lang-python',
    subdirectory: '',
    name: 'vis-lang-python',
    official: false,
  };
  const community = { ...item, official: true, is_official: true };
  setup(
    vi.fn(async (path) => ({
      ok: true,
      json: async () =>
        path === '/api/extensions' ? { extensions: [official, community] } : official,
    })),
  );
  await tick();
  expect(document.querySelectorAll('.official-badge')).toHaveLength(1);
  const card = $('[data-name="blockether/vis-lang-python"]');
  expect(card.querySelector('.extension-title > .official-badge').textContent).toBe('Official');
  card.querySelector('.card-main').click();
  await tick();
  expect($('#detail .extension-title > .official-badge').textContent).toBe('Official');
  expect($('#detail .security-note').textContent).toContain('Review the source first.');
});

test('official and tag filters preserve counts, detail navigation, back history and clearing', async () => {
  const official = {
    ...item,
    repository: 'Blockether/vis-lang-python',
    repository_url: 'https://github.com/Blockether/vis-lang-python',
    subdirectory: '',
    name: 'vis-lang-python',
    tags: ['python', 'development'],
  };
  const community = { ...item, tags: ['python', 'vis-official'], official: true };
  const entries = [official, community];
  setup(
    vi.fn(async (path) => ({
      ok: true,
      json: async () => (path === '/api/extensions' ? { extensions: entries } : official),
    })),
  );
  await tick();
  expect($('[data-catalog-filter="official"] .count').textContent).toBe('1');
  expect($('[data-tag="python"] .count').textContent).toBe('2');
  $('[data-tag="python"]').click();
  $('[data-catalog-filter="official"]').click();
  expect(names()).toEqual(['blockether/vis-lang-python']);
  expect(window.location.search).toBe('?tag=python&official=1');
  expect($('#filters [name=tag]').value).toBe('python');
  expect($('#filters [name=official]').value).toBe('1');
  expect($('[data-tag="python"] .count').textContent).toBe('1');
  $('.card-main').click();
  await tick();
  expect($('#detail-page').hidden).toBe(false);
  expect($('#back-to-catalog').getAttribute('href')).toBe('/extensions/?tag=python&official=1');
  $('[data-tag="development"]').click();
  expect($('#detail-page').hidden).toBe(true);
  expect(window.location.pathname).toBe('/extensions/');
  expect(window.location.search).toBe('?tag=development&official=1');
  window.history.back();
  await new Promise((resolve) => window.addEventListener('popstate', resolve, { once: true }));
  await tick();
  expect($('#detail-page').hidden).toBe(false);
  expect($('[data-tag="python"]').classList.contains('active')).toBe(true);
  $('#back-to-catalog').click();
  expect($('#detail-page').hidden).toBe(true);
  $('[data-catalog-filter="all"]').click();
  expect(names()).toHaveLength(2);
  expect(window.location.search).toBe('');
  $('[data-catalog-filter="official"]').click();
  change('#search', 'absent');
  $('#clear-filters').click();
  expect(names()).toHaveLength(2);
  expect(window.location.search).toBe('');
});
