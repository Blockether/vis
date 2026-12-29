import assert from 'node:assert/strict';
import { expectedScale } from './check-icons.mjs';

// A narrow pane on a tablet and a narrow desktop window are different cases.
// Resize the same conversation so stale measurements also fail.
export async function checkSessionSizes(browser, base) {
  for (const touch of [true, false]) {
    const page = await browser.newPage({ viewport: { width: 390, height: 844 }, isMobile: touch, hasTouch: touch, reducedMotion: 'reduce' });
    try {
      await page.goto(base + 'look.html?scene=SessionFooter&state=running&theme=modern-light');
      await page.waitForSelector('body[data-look-ready=running]');
      await page.locator('[data-session-header]').waitFor();
      await page.evaluate(() => document.fonts.ready);
      const sizes = touch
        ? [[320, 568], [359, 667], [360, 800], [390, 844], [430, 932], [568, 320], [844, 390],
          [639, 900], [640, 900], [768, 1024], [1024, 768], [1024, 768, 500], [1024, 768, 320]]
        : [[320, 680], [520, 800], [640, 800], [1280, 800, 360], [1440, 900]];
      for (const [width, height, pane] of sizes) {
        await page.setViewportSize({ width, height });
        const style = pane && await page.addStyleTag({ content: '[data-session-surface] { max-width: ' + pane + 'px; }' });
        const mouse = !touch && width >= 640;
        const scale = expectedScale(width, mouse);
        const conversation = expectedScale(Math.min(pane ?? width, touch && height < 480 ? 639 : width), mouse);
        const metrics = await page.evaluate((mouse) => {
          const surface = document.querySelector('[data-session-surface]');
          const header = surface.querySelector('[data-session-header]');
          const bar = header.getBoundingClientRect();
          const card = surface.querySelector('[data-composer-card]');
          const transcript = surface.querySelector('[aria-label=Transcript]');
          const bounds = surface.getBoundingClientRect();
          const icon = (node, selector) => node.querySelector(selector).getBoundingClientRect().width;
          const controls = Array.from(header.querySelectorAll('button:enabled'));
          // The title, menu and sidebar button must respond across the full height of the bar.
          const missed = controls.filter((node) => {
            const box = node.getBoundingClientRect();
            const x = box.left + box.width / 2;
            const bottom = bar.top + 44;
            return box.width && !(mouse ? [bar.top + bar.height / 2] : [bar.top + 1, bar.top + bar.height / 2, bottom - 1])
              .every((y) => node.contains(document.elementFromPoint(x, y)));
          }).map((node) => node.getAttribute('aria-label') ?? 'Title');
          const contained = [header, card, transcript].every((node) => {
            const box = node.getBoundingClientRect();
            return box.left >= bounds.left - 1 && box.right <= bounds.right + 1 && box.bottom <= innerHeight + 1;
          });
          return { header: bar.height, title: getComputedStyle(header.querySelector('h1')).fontSize,
            action: icon(header, '.lucide-panel-right'), row: icon(header, '.lucide-chevron-down'),
            send: icon(card, '.lucide-arrow-up'), contained, missed };
        }, mouse);
        assert.deepEqual(metrics, { header: scale.header, title: '14px', action: scale.action, row: scale.row, send: conversation.action,
          contained: true, missed: [] }, JSON.stringify({ width, height, pane, touch, metrics }));
        if (style) await style.evaluate((node) => node.remove());
      }
    } finally {
      await page.close();
    }
  }
}
