import assert from 'node:assert/strict';

export async function checkReferenceSearch(browser, base, options) {
  const page = await browser.newPage(options);
  await page.goto(base + 'design/?theme=blockether-dark');
  const header = page.locator('[data-reference-layout] > header');
  const field = header.getByRole('searchbox');
  await header.waitFor();
  assert.equal(await field.count(), 1, 'Search belongs in the shared header');
  const input = await field.elementHandle();
  const bar = await header.elementHandle();
  const checkHeader = async () => {
    assert(await bar.evaluate(node => node.isConnected), 'Keep one React header');
    assert(await input.evaluate(node => node.isConnected), 'Keep one search input');
    const theme = header.getByRole('combobox', { name: 'Theme' });
    assert.equal(await theme.textContent(), '', 'Use an icon for the theme menu');
    assert.equal(await theme.locator('svg').count(), 1);
    if (options.hasTouch) {
      for (const control of [theme, header.getByRole('button', { name: /^Mode:/ })]) {
        assert(await control.evaluate(node => {
          const box = node.getBoundingClientRect();
          const x = box.left + box.width / 2;
          const y = box.top + box.height / 2;
          return [-21, 0, 21].every(dx => [-21, 0, 21].every(dy =>
            node.contains(document.elementFromPoint(x + dx, y + dy))));
        }), 'Each appearance icon owns its full touch target');
      }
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
    const search = field;
    if (source === 'sdk') {
      await search.fill('Button');
      await layout.locator('nav').getByRole('button', { name: /Show all .* in Docs/ }).click();
      assert.equal(await layout.locator('nav a').first().textContent(), 'Button');
      await search.press('Escape');
      assert.equal(await search.inputValue(), '');
    }
    await search.fill(query);
    const link = layout.locator('nav a[href*="' + suffix + '"]').first();
    await link.click();
    await page.locator('[data-reference-layout="' + target + '"]').waitFor();
    await checkHeader();
    assert.equal(new URL(page.url()).searchParams.get('theme'), 'blockether-dark');
  }
  await page.close();
}
