import assert from 'node:assert/strict';

export async function checkReferenceSearch(browser, base, options) {
  const page = await browser.newPage(options);
  const footerImages = new Set();
  page.on('request', request => {
    const path = new URL(request.url()).pathname;
    if (path.endsWith('/assets/blockether.png')) footerImages.add(path);
  });
  await page.goto(base + 'design/?theme=blockether-dark');
  const header = page.locator('[data-reference-layout] > header');
  const compact = options.viewport.width < 768;
  const toggleSearch = header.getByRole('button', { name: 'Search', exact: true });
  const pressSearch = () => options.hasTouch ? toggleSearch.tap() : toggleSearch.click();
  const field = header.getByRole('searchbox', { includeHidden: true });
  await header.waitFor();
  assert.equal(await field.count(), 1, 'Search belongs in the shared header');
  assert.equal(await field.isVisible(), !compact, 'Start with one row and a search icon on narrow screens');
  const input = await field.elementHandle();
  const closedHeight = await header.evaluate(el => el.offsetHeight);
  const bar = await header.elementHandle();
  const checkHeader = async () => {
    assert(await bar.evaluate(node => node.isConnected), 'Keep one React header');
    assert(await input.evaluate(node => node.isConnected), 'Keep one search input');
    assert.equal(await field.isVisible(), !compact, 'Selecting a result closes mobile search');
    assert.equal(await toggleSearch.isVisible(), compact);
    if (compact) {
      assert.equal(await toggleSearch.getAttribute('aria-expanded'), 'false');
      assert.equal(await header.evaluate(el => el.offsetHeight), closedHeight);
      assert(await toggleSearch.evaluate(el => el.getBoundingClientRect().left > innerWidth / 2));
    }
    const theme = header.getByRole('combobox', { name: 'Theme' });
    assert.equal(await theme.textContent(), '', 'Use an icon for the theme menu');
    assert.equal(await theme.locator('svg').count(), 1);
    if (options.hasTouch) {
      for (const control of [theme, header.getByRole('button', { name: /^Mode:/ }), ...(compact ? [toggleSearch] : [])]) {
        assert(await control.evaluate(node => {
          const box = node.getBoundingClientRect();
          const x = box.left + box.width / 2;
          const y = box.top + box.height / 2;
          return [-21, 0, 21].every(dx => [-21, 0, 21].every(dy =>
            node.contains(document.elementFromPoint(x + dx, y + dy))));
        }), 'Each header icon owns its full touch target');
      }
    }
  };
  const openSearch = async () => {
    if (compact) {
      await pressSearch();
      assert.equal(await toggleSearch.getAttribute('aria-expanded'), 'true');
      assert(await field.evaluate(el => document.activeElement === el), 'Focus search immediately');
    }
    assert(await field.evaluate(node => {
      const width = node.closest('[data-slot=search-input]').getBoundingClientRect().width;
      return width >= Math.min(640, innerWidth * (innerWidth < 768 ? 0.9 : 0.5));
    }), 'Give search the central space in the header');
    const offset = await field.evaluate(node => {
      const box = node.closest('[data-slot=search-input]').getBoundingClientRect();
      return box.left + box.width / 2 - innerWidth / 2;
    });
    assert(Math.abs(offset) <= 1, 'Center search in the viewport');
  };
  await checkHeader();
  for (const [source, query, target, suffix] of [
    ['design', 'notice.set', 'sdk', '#flows/overview'],
    ['sdk', 'Installing and sharing plugins', 'docs', 'plugin-packages.html'],
    ['docs', 'Tooltip', 'design', '#tooltip'],
  ]) {
    const layout = page.locator('[data-reference-layout="' + source + '"]');
    await layout.waitFor();
    const toggle = layout.locator('header button[aria-expanded]').first();
    if (await toggle.isVisible()) {
      await toggle.click();
      const center = el => el.getBoundingClientRect().x + el.getBoundingClientRect().width / 2;
      const button = await toggle.locator('svg').evaluate(center);
      const icon = await layout.locator('[data-reference-links] svg').first().evaluate(center);
      assert(Math.abs(button - icon) < 1, 'The menu toggle aligns with reference icons');
    }
    assert.deepEqual(await layout.locator('[data-reference-links] a').allTextContents(), ['Docs', 'Plugin SDK', 'Design System']);
    await openSearch();
    if (compact) {
      await field.fill('Button');
      await pressSearch();
      assert(!await field.isVisible());
      assert(!await layout.locator('aside').first().isVisible(), 'Close search results with the field');
      await openSearch();
      assert.equal(await field.inputValue(), '');
      await field.press('Escape');
      assert(!await field.isVisible());
      assert(await toggleSearch.evaluate(el => el === document.activeElement));
      await openSearch();
    }
    if (source === 'sdk') {
      await field.fill('Button');
      await layout.locator('nav').getByRole('button', { name: /Show all .* in Docs/ }).click();
      assert.equal(await layout.locator('nav a').first().textContent(), 'Button');
      await field.press('Escape');
      assert.equal(await field.isVisible(), !compact);
      assert.equal(await field.inputValue(), '');
      if (compact) await openSearch();
    }
    await field.fill(query);
    const link = layout.locator('nav a[href*="' + suffix + '"]').first();
    await link.click();
    await page.locator('[data-reference-layout="' + target + '"]').waitFor();
    if (target === 'docs') {
      await page.locator('.manual-content .bk-mark').evaluate(image => image.decode());
      const path = new URL('assets/blockether.png', page.url()).pathname;
      assert.deepEqual([...footerImages], [path], 'Fetch the footer image only from Docs');
    }
    await checkHeader();
    assert.equal(new URL(page.url()).searchParams.get('theme'), 'blockether-dark');
  }
  if (!compact) {
    await field.fill('Button');
    await page.setViewportSize({ width: 390, height: options.viewport.height });
    await toggleSearch.waitFor();
    assert(!await field.isVisible());
    await header.getByRole('button', { name: 'Design navigation' }).click();
    assert.equal(await field.inputValue(), '', 'A hidden search must not filter navigation after a resize');
  }
  await page.close();
}
