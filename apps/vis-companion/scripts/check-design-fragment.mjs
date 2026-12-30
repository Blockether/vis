// Compare the exported DOM with the real transcript in the design system.
import assert from 'node:assert/strict';
import { chromium } from 'playwright';
import { designFragment, openDesign } from './design-fragment.mjs';

const browser = await chromium.launch();
try {
  for (const width of [736, 390]) {
    const options = { viewport: { width, height: 900 }, hasTouch: width < 640, reducedMotion: 'reduce' };
    const source = await browser.newPage(options);
    const preview = await browser.newPage(options);
    await preview.route('**/*', route => route.abort());
    for (const theme of ['blockether-light', 'blockether-dark']) {
      await openDesign(source, { fixture: 'RunCases', state: 'closed', theme });
      await source.locator('[data-step-digest]').first().click();
      await source.mouse.move(0, 0);
      await source.getByRole('tab', { name: 'Activity' }).first().waitFor();
      const variants = theme === 'blockether-light'
        ? [{ name: 'Upright', css: '[data-step-digest] > span:first-child { font-style: normal; }' }]
        : [];
      const fragment = await designFragment(source.locator('.transcript-column'), variants);
      // The surrounding chat has different typography and button styles.
      await preview.setContent('<!doctype html><style>body{margin:0}html{font-size:14px}button{padding:10px}</style>' + fragment);
      await preview.getByRole('tab', { name: 'Activity' }).first().waitFor();
      const shot = async page => {
        await page.evaluate(() => document.fonts.ready);
        return page.screenshot({ clip: { x: 0, y: 0, width, height: 380 }, animations: 'disabled' });
      };
      assert.ok((await shot(source)).equals(await shot(preview)), `${width} ${theme} differs from Companion`);
      if (variants.length) {
        const samples = await preview.locator('[data-specimen]').evaluateAll(hosts =>
          hosts.map(host => getComputedStyle(host.shadowRoot.querySelector('[data-step-digest] > span:first-child')).fontStyle));
        assert.deepEqual(samples, ['italic', 'normal']);
      }
      console.log(width, theme, 'matches Companion');
    }
    await source.close();
    await preview.close();
  }
  // The checkbox preview is transparent. The surrounding panel supplies its colour.
  const source = await browser.newPage({ viewport: { width: 1140, height: 940 }, reducedMotion: 'reduce' });
  await openDesign(source, { theme: 'blockether-dark' });
  const panel = source.locator('#checkbox [data-preview]');
  const width = await panel.evaluate(node => node.clientWidth);
  const preview = await browser.newPage({ viewport: { width, height: 940 }, reducedMotion: 'reduce' });
  await preview.setContent('<!doctype html><style>body{margin:0}</style>' + await designFragment(panel));
  const shot = locator => locator.screenshot({ animations: 'disabled' });
  assert.ok((await shot(panel)).equals(await shot(preview.locator('[data-preview]'))), 'Checkbox panel differs');
  console.log('Checkbox panel matches Companion');
} finally {
  await browser.close();
}
