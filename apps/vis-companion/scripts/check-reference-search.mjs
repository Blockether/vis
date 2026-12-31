import assert from 'node:assert/strict';

export async function checkReferenceSearch(browser, base, options) {
  const page = await browser.newPage(options);
  await page.goto(base + 'design/?theme=blockether-dark');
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
    const search = layout.locator('aside').first().getByRole('searchbox');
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
    assert.equal(new URL(page.url()).searchParams.get('theme'), 'blockether-dark');
  }
  await page.close();
}
