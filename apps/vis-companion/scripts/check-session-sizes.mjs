import assert from 'node:assert/strict';
import { expectedScale } from './check-icons.mjs';

async function checkComposer(page, scale, mouse, size) {
  const actual = await page.evaluate((mouse) => {
    const surface = document.querySelector('[data-session-surface]');
    const card = surface.querySelector('[data-composer-card]');
    const picker = card.querySelector('[data-composer-controls]');
    const row = picker.parentElement;
    const draft = card.querySelector('[role=textbox]');
    const phase = surface.querySelector('[data-live-phase]');
    const controls = [...row.querySelectorAll('button:enabled'), ...phase.querySelectorAll('button:enabled')]
      .filter((node) => node.offsetWidth);
    const missed = controls.filter((node) => {
      const rect = node.getBoundingClientRect();
      const x = rect.x + rect.width / 2;
      const y = rect.y + rect.height / 2;
      return !(mouse ? [0] : [-21, 0, 21]).every((dy) => node.contains(document.elementFromPoint(x, y + dy)));
    }).map((node) => node.ariaLabel);
    const box = (node) => node.getBoundingClientRect();
    const icons = Array.from(row.querySelectorAll('button.icon-control svg'), (icon) => parseFloat(getComputedStyle(icon).width));
    const line = surface.querySelector('.transcript-column');
    const copy = line.querySelector('[data-message-actions] svg');
    return {
      heights: [...new Set([row, picker, phase, ...row.querySelectorAll('button.icon-control')].map((node) => node.offsetHeight))],
      icons: [...new Set(icons)], mark: box(copy).width, queue: box(phase.querySelector('.lucide-list-plus')).width,
      model: [getComputedStyle(picker).paddingRight, picker.querySelector('.truncate').clientWidth > 0],
      header: copy.closest('[data-message-actions]').parentElement.offsetHeight,
      // The end buttons share half a gap with the card padding.
      overflow: [surface, card, phase, draft, line].some((el) => el.scrollWidth > el.clientWidth)
        || controls.some((el) => box(el).left < box(card).left || box(el).right > box(card).right),
      inset: [box(draft).left - box(card).left, box(card).right - box(draft).right, box(row).left - box(card).left],
      missed,
    };
  }, !size.touch);
  assert.deepEqual(actual, {
    heights: [scale.compact], icons: [scale.action], mark: scale.mark,
    model: [size.width < 640 || (size.touch && size.pane < 640) ? '6px' : '12px', true],
    header: size.touch ? 32 : 24,
    queue: scale.row, overflow: false, inset: [12, 12, 12], missed: [],
  }, JSON.stringify({ ...size, actual }));
}

async function checkMessages(page, base, touch) {
  await page.goto(base + 'tests/pages/index.html?page=RunCases&state=messages&theme=blockether-light');
  await page.waitForSelector('body[data-page-ready=messages]');
  await page.evaluate(() => document.fonts.ready);
  for (const width of [320, 360, 390, 639, 640, 768, 1280]) {
    await page.setViewportSize({ width, height: 900 });
    const mouse = !touch && width >= 640;
    const { mark } = expectedScale(width, mouse, touch);
    const measured = await page.evaluate((mouse) => {
      const buttons = [...document.querySelectorAll('[data-message-actions] button, [data-code-copy] button')];
      const headings = [...document.querySelectorAll('article[data-transcript-message] > :first-child, [data-assistant-footer]')];
      const left = document.querySelector('.transcript-column').getBoundingClientRect().left;
      return {
        rows: headings.map((el) => el.offsetHeight),
        insets: headings.map((el) => el.getBoundingClientRect().left - left),
        marks: buttons.map((el) => el.querySelector('svg').getBoundingClientRect().width),
        missed: buttons.filter((el) => {
          const b = el.getBoundingClientRect();
          return !(mouse ? [0] : [-21, 0, 21]).every((dy) => el.contains(document.elementFromPoint(b.x + b.width / 2, b.y + b.height / 2 + dy)));
        }).map((el) => el.ariaLabel),
      };
    }, !touch);
    const row = touch ? 32 : 24;
    assert.deepEqual(measured, { rows: [row, row, row], insets: [12, 12, 12], marks: Array(4).fill(mark), missed: [] }, 'Messages at ' + width);
  }
}

async function checkActivity(page, base, touch) {
  await page.goto(base + 'tests/pages/index.html?page=RunCases&state=open&theme=modern-light');
  await page.waitForSelector('body[data-page-ready=open]');
  await page.evaluate(() => document.fonts.ready);
  for (const width of [320, 390, 768, 1280]) {
    await page.setViewportSize({ width, height: 900 });
    const mouse = !touch && width >= 640;
    const { row, mark } = expectedScale(width, mouse, touch);
    const measured = await page.locator('[data-activity-chronology]').evaluateAll((lists) => {
      const groups = lists.flatMap((list) => [...list.children]);
      return groups.map((group) => {
        const icon = group.querySelector(':scope > [aria-hidden=true]').getBoundingClientRect();
        const heading = group.querySelector(':scope > button, [data-activity-row] :is(h4, p) > :first-child').getBoundingClientRect();
        const drift = icon.top + icon.height / 2 - heading.top - heading.height / 2;
        return [heading.height, icon.width, Math.abs(drift), group.scrollWidth - group.clientWidth];
      });
    });
    assert.ok(measured.length);
    for (const group of measured) assert.deepEqual(group, [touch ? 32 : 24, row, 0, 0], 'Activity at ' + width);
    const meta = await page.locator(':is([data-activity-axis], [data-digest-row]) :is([data-count-pair], time)').evaluateAll(nodes =>
      nodes.filter(node => node.offsetWidth).map(node => {
        const label = node.closest('[data-digest-row]')?.querySelector('[data-step-digest]') ??
          node.closest('button, h4, p');
        const size = element => parseFloat(getComputedStyle(element).fontSize);
        const glyph = node.querySelector('svg, [data-language-logo]');
        return [size(label) - size(node), glyph.getBoundingClientRect().width];
      }));
    assert.ok(meta.length);
    for (const pair of meta) assert.deepEqual(pair, [1, mark], 'Activity metadata at ' + width);
  }
  const group = page.locator('[data-activity-group]').first();
  // The transcript inherits the shared icon role. A rule on the transcript wins over it.
  for (const [icons, expected] of [
    [':root { --icon-row: 18px; }', 18],
    [':root { --icon-row: 18px; } .transcript-column { --icon-row: 20px; }', 20],
  ]) {
    const override = await page.addStyleTag({ content: ':root { --height-sm: 48px; } ' + icons });
    assert.deepEqual(await group.evaluate((node) => [node.querySelector('button').offsetHeight, node.firstElementChild.offsetWidth]),
      [48, expected], icons);
    await override.evaluate((node) => node.remove());
  }
}

async function checkQueue(page, touch) {
  const toggle = page.getByRole('button', { name: 'Queued, 3' });
  await toggle.click();
  const tray = page.getByRole('region', { name: 'Queued messages' });
  await tray.waitFor();
  for (const [width, height] of [[320, 640], [390, 844], [844, 390], [1024, 768]]) {
    await page.setViewportSize({ width, height });
    const measured = await tray.evaluate((node) => {
      const buttons = [...node.querySelectorAll('button:enabled')];
      return {
        heights: [...new Set(buttons.map((el) => el.offsetHeight))],
        overflow: node.scrollWidth - node.clientWidth,
        capped: node.offsetHeight <= Math.ceil(innerHeight * 0.3),
        fits: node.getBoundingClientRect().top > 0 && document.querySelector('[data-composer-card]').getBoundingClientRect().bottom <= innerHeight,
      };
    });
    const row = touch ? 32 : 28;
    assert.deepEqual(measured, { heights: [row], overflow: 0, capped: true, fits: true }, 'Open queue at ' + width);
  }
  await toggle.click();
}

// A narrow pane on a tablet and a narrow desktop window are different cases.
// Resize the same conversation so stale measurements also fail.
export async function checkSessionSizes(browser, base) {
  for (const touch of [true, false]) {
    const page = await browser.newPage({ viewport: { width: 390, height: 844 }, isMobile: touch, hasTouch: touch, reducedMotion: 'reduce' });
    try {
      await checkMessages(page, base, touch);
      await checkActivity(page, base, touch);
      await page.setViewportSize({ width: 390, height: 844 });
      await page.goto(base + 'tests/pages/index.html?page=SessionFooter&state=queued&theme=modern-light');
      await page.waitForSelector('body[data-page-ready=queued]');
      await page.locator('[data-session-header]').waitFor();
      await page.evaluate(() => document.fonts.ready);
      await page.setViewportSize({ width: 1440, height: 900 });
      // The macOS title bar shares the same row as the adjacent workspace tabs.
      if (!touch) await page.evaluate(() => { document.documentElement.dataset.titlebar = 'overlay'; });
      const actions = page.locator('[data-session-title] button[aria-label="Session actions"]');
      await actions.click();
      const menu = page.getByRole('dialog', { name: 'Session actions' });
      await menu.waitFor();
      for (const width of [320, 768, 1440]) {
        await page.setViewportSize({ width, height: 568 });
        await page.evaluate(() => new Promise((resolve) => requestAnimationFrame(() => requestAnimationFrame(resolve))));
        const bounds = await menu.evaluate((el) => {
          const box = el.getBoundingClientRect();
          return [box.left, innerWidth - box.right, innerHeight - box.bottom];
        });
        assert.ok(bounds.every((n) => n >= 11), 'Session actions at ' + width + ' ' + bounds);
        await page.keyboard.press('End');
        assert.ok(await menu.evaluate((el) =>
          [...el.querySelectorAll('button:not(:disabled)')].at(-1) === document.activeElement));
      }
      await page.keyboard.press('Escape');
      const sizes = touch
        ? [[320, 568], [359, 667], [360, 800], [390, 844], [430, 932], [568, 320], [844, 390],
          [639, 900], [640, 900], [768, 1024], [1024, 768], [1024, 768, 500], [1024, 768, 320]]
        : [[320, 680], [520, 800], [640, 800], [1280, 800, 360], [1440, 900]];
      for (const [width, height, pane] of sizes) {
        await page.setViewportSize({ width, height });
        const style = pane && await page.addStyleTag({ content: '[data-session-surface] { max-width: ' + pane + 'px; }' });
        const mouse = !touch && width >= 640;
        const scale = expectedScale(width, mouse, touch);
        const conversation = expectedScale(Math.min(pane ?? width, touch && height < 480 ? 639 : width), mouse, touch);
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
        }, !touch);
        assert.deepEqual(metrics, { header: scale.header, title: '13px', action: scale.action, row: scale.row, send: conversation.action,
          contained: true, missed: [] }, JSON.stringify({ width, height, pane, touch, metrics }));
        await checkComposer(page, conversation, mouse, { width, height, pane, touch });
        if (style) await style.evaluate((node) => node.remove());
      }
      await page.setViewportSize({ width: 320, height: 640 });
      const override = await page.addStyleTag({ content: `
        :root { --height-sm: 34px; --height-md: 48px; }
        [data-composer-controls] { padding-inline: 10px; }
      ` });
      assert.deepEqual(await page.evaluate(() => {
        const model = document.querySelector('[data-composer-controls]');
        return [document.querySelector('[data-message-actions]').parentElement.offsetHeight,
          model.offsetHeight, getComputedStyle(model).paddingLeft, document.querySelector('[data-live-phase]').offsetHeight];
      }), [34, 48, '10px', 48]);
      await override.evaluate((node) => node.remove());
      await checkComposer(page, expectedScale(320, false, touch), false, { width: 320, touch });
      await checkQueue(page, touch);
      await page.setViewportSize({ width: 320, height: 640 });
      const draft = page.locator('[data-composer-card] [role=textbox]');
      await draft.fill('LongPathWithoutBreaks'.repeat(12));
      assert.equal(await draft.evaluate((el) => el.scrollWidth - el.clientWidth), 0, 'Draft must wrap');
    } finally {
      await page.close();
    }
  }
}
