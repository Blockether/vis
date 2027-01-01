import assert from 'node:assert/strict';

// Pause the portal after the HTML arrives. Waiting for page.goto() alone misses the old manual.
export async function checkManualPaint(page, url, entry) {
  const { promise, resolve } = Promise.withResolvers();
  await page.route(entry, async route => { await promise; await route.fallback(); }, { times: 1 });
  const layout = page.locator('[data-reference-layout="docs"]');
  const header = layout.locator('header').first();
  const article = layout.locator('article.content');
  const bounds = () => Promise.all([header.boundingBox(), article.locator('h1').first().boundingBox()]);
  let before;
  let nodes;
  try {
    await page.goto(url, { waitUntil: 'commit' });
    await page.locator('article.content').waitFor({ state: 'attached' });
    await page.waitForFunction(() => document.readyState !== 'loading' &&
      [...document.querySelectorAll('link[rel=stylesheet]')].every(link => link.sheet));
    assert(await header.isVisible(), 'The real Docs header must be visible before React');
    assert(await article.isVisible(), 'The article must be readable before React');
    assert.equal(await page.locator('header.top, .shell').count(), 0, 'Render only one manual');
    assert.equal(await page.locator('html').getAttribute('data-theme'), 'blockether-dark');
    await page.waitForFunction(() => ['Hanken Grotesk', 'JetBrains Mono'].every(name =>
      [...document.fonts].some(face => face.family.includes(name) && face.status === 'loaded')), undefined, { polling: 25 });
    assert(await header.locator('[data-initial-icon="Dark"] svg').isVisible(), 'The correct theme icon is visible before hydration');
    before = await bounds();
    nodes = await layout.evaluateHandle(el => [el, el.querySelector('header'), el.querySelector('article')]);
  } finally {
    resolve();
  }
  await layout.locator('[data-code-copy]').first().waitFor();
  assert(await nodes.evaluate(elements => elements.every(el => el.isConnected)), 'Hydrate the existing document');
  assert.deepEqual(await bounds(), before, 'The header and article must not move during hydration');
  await nodes.dispose();
  const sources = await page.evaluate(() => performance.getEntriesByType('resource')
    .map(entry => entry.name).filter(name => /\/(hanken-grotesk|jetbrains-mono)(-[\w]+)?\.woff2$/.test(name)));
  assert.equal(new Set(sources).size, 2, 'The manual and the portal use the same font URLs');
}

export async function checkManual(browser, base, options) {
  const page = await browser.newPage({ ...options, permissions: ['clipboard-read', 'clipboard-write'] });
  await checkManualPaint(page, base + 'docs/?theme=blockether-dark', '**/src/design/main.tsx*');
  await page.route('**/src/design/main.tsx*', route => route.abort(), { times: 1 });
  await page.goto(base + 'docs/quickstart.html');
  assert(await page.locator('[data-reference-layout] article.content h1').isVisible(), 'A failed portal leaves the article readable');
  const response = await page.goto(base + 'docs/');
  assert(response?.ok(), 'Open the manual on the design origin');
  const html = await response.text();
  await page.locator('[data-reference-layout="docs"] article').waitFor();
  await page.evaluate(() => document.fonts.ready);
  const typography = await page.locator('article.content').evaluate(article => {
    const styles = getComputedStyle(article);
    const matches = (selector, role) => {
      const row = getComputedStyle(article.querySelector(selector));
      return row.fontSize === styles.getPropertyValue('--text-' + role).trim() &&
        row.lineHeight === styles.getPropertyValue('--leading-' + role).trim();
    };
    return matches('h1', 'subhead') && matches('p', 'message') && matches('li', 'message');
  });
  assert(typography, 'Use the shared reference heading and prose scale');
  const marker = item => getComputedStyle(item, '::before').content;
  const bullet = page.locator('#improve-vis-for-your-project ~ ul > li').first();
  assert.equal(await bullet.evaluate(marker), '"•"', 'Manual lists use the Markdown bullet');
  const example = page.locator('.code-example:has(pre > code)').first();
  const copy = example.getByRole('button', { name: 'Copy code' });
  await copy.waitFor();
  assert.equal(await copy.count(), 1, 'One design system copy action per example');
  const layout = await example.evaluate(block => {
    const pre = block.querySelector('pre').getBoundingClientRect();
    const code = block.querySelector('code');
    const text = code.getBoundingClientRect();
    const button = block.querySelector('button').getBoundingClientRect();
    const firstLine = text.top + parseFloat(getComputedStyle(code).lineHeight) / 2;
    return {
      absolute: getComputedStyle(block.querySelector('[data-code-copy]')).position,
      offset: Math.abs(button.top + button.height / 2 - firstLine),
      extra: Math.abs(text.top - pre.top - (pre.bottom - text.bottom)),
      gutter: button.left - pre.right,
      overflow: code.scrollWidth - code.clientWidth,
    };
  });
  assert.equal(layout.absolute, 'absolute');
  assert(layout.offset <= 1 && layout.extra <= 1, 'Copy is centered on line one without adding a row');
  assert(layout.gutter >= 0, 'The code column ends before Copy');
  assert.equal(layout.overflow, 0, 'Long lines wrap on a phone');
  await copy.click();
  const text = await example.locator('code').textContent();
  await page.waitForFunction(async source => (await navigator.clipboard.readText()) === source, text);
  assert(html.includes('/@vite/client'), 'The dev manual uses the shared Vite watcher');
  assert(!html.includes('CapacitorStorage.'), 'The manual must not seed gateway storage');
  await page.goto(base + 'docs/plugin-packages.html');
  const numbered = page.locator('[data-reference-layout="docs"] article ol > li').first();
  assert.match(await numbered.evaluate(marker), /counter\(list-item\)/);
  await page.close();
}
