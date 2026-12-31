import assert from 'node:assert/strict';

export async function checkManual(browser, base, options) {
  const page = await browser.newPage({ ...options, permissions: ['clipboard-read', 'clipboard-write'] });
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
