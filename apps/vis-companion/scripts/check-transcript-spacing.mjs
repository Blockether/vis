import { checkTabClose } from './check-tab-close.mjs';
// Measure real transcript gaps and file tabs on a phone, tablet and desktop.
import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { resolve } from 'node:path';
import { chromium } from 'playwright';
import { createServer } from 'vite';
const root = resolve(import.meta.dirname, '..');
const cases = JSON.parse(readFileSync(resolve(root, 'tests/pages/run-cases.json'), 'utf8'));
const notes = [...cases.settled, ...cases.live].map((step) => step.assistant_prose).filter(Boolean);

// Near the end of Code the next, shorter panel can end above the sticky tabs.
async function checkStepTabs(page, device) {
  const column = page.locator('.transcript-column').first();
  await column.evaluate(node => {
    node.setAttribute('data-keeps-reading-position', '');
    node.style.cssText = 'height:360px; overflow:auto; overflow-anchor:none; padding-block-start:0';
  });
  const list = column.getByRole('tablist', { name: 'Step view' }).first();
  const positions = () => list.evaluate(node => ({
    heading: node.closest('[data-step-fold]').querySelector('[data-step-digest]').getBoundingClientRect().top,
    bar: node.getBoundingClientRect().top,
    start: node.parentElement.getBoundingClientRect().top,
  }));
  await list.getByRole('tab', { name: 'Code' }).click();
  await list.evaluate(node => {
    const scroller = node.closest('[data-keeps-reading-position]');
    const end = node.parentElement.getBoundingClientRect().bottom - scroller.getBoundingClientRect().top;
    scroller.scrollTop += end - parseFloat(getComputedStyle(node).top) - node.offsetHeight - 6;
  });
  const before = await positions();
  assert.ok(before.start < before.bar, device + ': Code tabs must be stuck');
  for (const name of ['Thinking', 'Activity', 'Code']) {
    await list.getByRole('tab', { name }).click();
    const after = await positions();
    assert.ok(Math.abs(after.bar - before.bar) <= 1, device + ': tab bar jumped on ' + name);
    assert.ok(Math.abs(after.heading - before.heading) <= 1, device + ': digest jumped on ' + name);
    assert.ok(Math.abs(after.start - after.bar) <= 1, device + ': skipped the start of ' + name);
  }
}

/** Check the icon insets and the full touch area of the first close button. */
async function checkFileTabs(page, device) {
  await page.goto(`${server.resolvedUrls.local[0]}tests/pages/index.html?page=FilePanel&state=code&theme=blockether-light`);
  await page.waitForSelector('body[data-page-ready="code"]');
  await checkTabClose(page, page.getByRole('tablist', { name: 'Open files' }), !device.endsWith('desktop'));
  await page.evaluate(() => document.fonts.ready);
  if (!device.endsWith('desktop')) {
    const reachable = await page.getByRole('tablist', { name: 'Open files' }).locator('.lucide-x').first().evaluate(icon => {
      const button = icon.closest('button');
      const { right, top } = button.getBoundingClientRect();
      return [1, 35].every(dx => [1, 43].every(dy => button.contains(document.elementFromPoint(right - dx, top + dy))));
    });
    assert.ok(reachable, device + '/file tab: 36 by 44 close target');
  }
  for (const [tokens, leadWidth] of [
    [':root {}'],
    [':root { --space-sm: 12px; }'],
    [':root { --icon-row: 15px; }', 15],
    ['[role="tab"] { --icon-row: 15px; }', 15],
  ]) {
    const style = await page.addStyleTag({ content: tokens });
    const tabs = await page.getByRole('tablist', { name: 'Open files' }).locator('[data-button-group]').evaluateAll((items) =>
      items.map((item) => {
        const tab = item.getBoundingClientRect();
        const lead = item.querySelector('[role="tab"] svg').getBoundingClientRect();
        const cross = item.querySelector('.lucide-x').getBoundingClientRect();
        const button = item.querySelector('.lucide-x').closest('button');
        const field = button.getBoundingClientRect();
        const end = tab.right - parseFloat(getComputedStyle(item).borderRightWidth);
        const name = getComputedStyle(item.querySelector('[role="tab"]'));
        const paint = getComputedStyle(button);
        return {
          lead: lead.width,
          left: lead.left - tab.left,
          right: end - cross.right,
          centre: (cross.top + cross.bottom - lead.top - lead.bottom) / 2,
          gap: end - field.right,
          // Reported: a pale line stood between a cross and the next tab.
          seam: (item.nextElementSibling?.getBoundingClientRect().left ?? tab.right) - field.right,
          target: Math.max(field.width, parseFloat(getComputedStyle(button, '::after').width) || 0),
          matchesTab: paint.color === name.color && paint.backgroundColor === 'rgba(0, 0, 0, 0)',
        };
      }));
    assert.equal(tabs.length, 3);
    for (const { lead, left, right, centre, gap, seam, target, matchesTab } of tabs) {
      if (leadWidth) assert.ok(Math.abs(lead - leadWidth) < 0.1, `${device}/file tab ${tokens}: leading icon ${lead}, expected ${leadWidth}`);
      assert.ok(Math.abs(seam) < 0.1, `${device}/file tab ${tokens}: ${seam}px between two tabs`);
      assert.ok(Math.abs(centre) < 0.1 && Math.abs(gap) < 0.1, `${device}/file tab ${tokens}: cross off centre by ${centre}, gap ${gap}`);
      assert.ok(matchesTab, `${device}/file tab ${tokens}: colours of the cross`);
      if (device.endsWith('desktop')) assert.ok(Math.abs(left - right) < 0.1, `${device}/file tab ${tokens}: left ${left}, right ${right}`);
      else assert.ok(target >= 36, `${device}/file tab ${tokens}: close target ${target}`);
    }
    await style.evaluate((node) => node.remove());
  }
  console.log(`${device}/file tabs: centred crosses`);
}

const server = await createServer({ root, logLevel: 'error', server: { host: '127.0.0.1', port: 0 } });
await server.listen();
const browser = await chromium.launch();
try {
  await Promise.all(Object.entries({
    phone: { viewport: { width: 390, height: 844 }, isMobile: true, hasTouch: true },
    tablet: { viewport: { width: 768, height: 1024 }, isMobile: true, hasTouch: true },
    desktop: { viewport: { width: 1280, height: 900 } },
  }).map(async ([device, options]) => {
    const context = await browser.newContext(options);
    const page = await context.newPage();
    await page.addInitScript(() => {
      window.resizeErrors = [];
      window.addEventListener('error', (event) => {
        if (event.message?.includes('ResizeObserver')) window.resizeErrors.push(event.message);
      });
    });
    const checkResize = async (state) => {
      // Delivery follows animation callbacks. Wait through the last layout before navigating.
      const errors = await page.evaluate(async () => {
        await new Promise((resolve) => requestAnimationFrame(() => requestAnimationFrame(resolve)));
        return window.resizeErrors;
      });
      assert.deepEqual(errors, [], `${device}/${state}: ${errors.join(', ')}`);
    };
    await checkFileTabs(page, device);
    if (device === 'desktop') {
      // Reported: a narrow window with a mouse got the wide cross of a finger.
      await page.setViewportSize({ width: 600, height: 900 });
      await checkFileTabs(page, 'narrow desktop');
      await page.setViewportSize(options.viewport);
    }
    const expected = 16;
    // Text is 16px of ink in a taller line, so rounding moves a gap by one pixel at most.
    const slack = 1;
    // Two closed steps with no text between them stand 26px apart, title to title.
    const closedSteps = 10;
    await page.goto(`${server.resolvedUrls.local[0]}tests/pages/index.html?page=RunCases&state=visualization&theme=blockether-dark`);
    await page.waitForSelector('body[data-page-ready="visualization"]');
    await page.evaluate(() => document.fonts.ready);
    const previews = await page.locator('iframe').evaluateAll((frames) => {
      const ink = (node) => {
        const range = document.createRange();
        range.selectNodeContents(node);
        return range.getBoundingClientRect();
      };
      // A step row starts with its title. A row without one must fail here, not measure the text above it.
      const marks = [...document.querySelectorAll('[data-step-digest]')].map((node) => {
        const title = node.querySelector('span');
        if (!title?.textContent.trim()) throw new Error('A step row has no title');
        return ink(title);
      });
      if (!marks.length) throw new Error('No step rows');
      const texts = [...document.querySelectorAll('.type-progress p, .type-answer p')].map(ink);
      return frames.map((frame) => {
        const box = frame.closest('.border-edge-strong').getBoundingClientRect();
        const others = [...marks, ...texts];
        return {
          above: box.top - Math.max(...others.filter((item) => item.bottom <= box.top + 1).map((item) => item.bottom)),
          below: Math.min(...others.filter((item) => item.top >= box.bottom - 1).map((item) => item.top)) - box.bottom,
        };
      });
    });
    assert.equal(previews.length, 3);
    for (const [index, gaps] of previews.entries()) {
      for (const [side, gap] of Object.entries(gaps)) {
        assert.ok(Math.abs(gap - expected) <= slack, `${device}/visualization ${index}: gap ${side} ${gap}, expected ${expected}`);
      }
    }
    await checkResize('visualization');
    await page.goto(`${server.resolvedUrls.local[0]}tests/pages/index.html?page=RunCases&state=messages&theme=blockether-dark`);
    await page.waitForSelector('body[data-page-ready="messages"]');
    await page.evaluate(() => document.fonts.ready);
    const offsets = await page.locator('.type-answer').first().evaluate((answer) => {
      const textLeft = (item) => item.getBoundingClientRect().left + parseFloat(getComputedStyle(item).paddingLeft);
      // A sublist always indents by one bullet, even below a wider number.
      const bullet = parseFloat(getComputedStyle(answer.querySelector('ul.markdown-list > li')).paddingLeft);
      return {
        markers: Array.from(answer.querySelectorAll('.markdown-list > li > .markdown-list'), (list) =>
          list.firstElementChild.getBoundingClientRect().left - list.parentElement.getBoundingClientRect().left - bullet),
        tables: Array.from(answer.querySelectorAll('.markdown-list + [aria-label="Table"]'), (table) =>
          table.getBoundingClientRect().left - textLeft(table.previousElementSibling.lastElementChild)),
      };
    });
    assert.equal(offsets.markers.length, 4);
    assert.equal(offsets.tables.length, 2);
    for (const [kind, values] of Object.entries(offsets)) {
      for (const offset of values) assert.ok(Math.abs(offset) < 1, `${device}: ${kind} miss list text by ${offset}px`);
    }
    const metrics = (selector) => page.locator(selector).first().evaluate((node) => {
      const style = getComputedStyle(node);
      return [style.fontSize, style.lineHeight];
    });
    const samples = {
      request: await metrics('.type-request p'),
      answer: await metrics('.type-answer p'),
      inline: await metrics('.type-answer p code'),
      block: await metrics('.type-answer pre code'),
      requestBlock: await metrics('.type-request pre code'),
    };
    // Prose has the body size (`src/typography.css`). On a phone code blocks are one step smaller.
    const body = ['12px', '18px'];
    assert.deepEqual(samples.inline, samples.answer);
    assert.ok(await page.locator('.type-answer p code').first().evaluate((node) =>
      getComputedStyle(node).fontFamily === getComputedStyle(node.parentElement).fontFamily),
    `${device}: inline code changed the prose font`);
    assert.deepEqual(samples.block, device === 'phone' ? ['11px', '16px'] : body);
    // A request is Markdown with the look of an answer.
    assert.deepEqual(samples.requestBlock, samples.block);
    assert.deepEqual(samples.request, body);
    assert.deepEqual(samples.answer, body);
    await checkResize('messages');
    for (const state of ['closed', 'open', 'expanded', 'live']) {
      await page.goto(`${server.resolvedUrls.local[0]}tests/pages/index.html?page=RunCases&state=${state}&theme=blockether-dark`);
      await page.waitForSelector(`body[data-page-ready="${state}"]`);
      await page.evaluate(() => document.fonts.ready);
      assert.deepEqual(await metrics('.type-progress p'), body);
      const captions = await page.locator('[data-step-digest] > span:first-child').evaluateAll(titles => {
        const prose = getComputedStyle(document.querySelector('.type-progress p'));
        return titles.length > 0 && titles.every(title => {
          const style = getComputedStyle(title);
          return style.fontStyle === 'italic' && style.fontWeight === prose.fontWeight &&
            style.fontSize === prose.fontSize && style.lineHeight === prose.lineHeight &&
            [...title.querySelectorAll('code')].every(code => getComputedStyle(code).fontStyle === 'normal');
        });
      });
      assert.ok(captions, `${device}/${state}: expected italic prose with upright code in step titles`);
      if (state === 'open') {
        const tabs = page.getByRole('tablist', { name: 'Step view' });
        assert.ok(await tabs.count());
        assert.ok(await tabs.evaluateAll((lists) => lists.every((list) => list.scrollWidth <= list.clientWidth)),
          `${device}: step tabs overflow`);
        const aligned = await tabs.getByRole('tab').evaluateAll((buttons) =>
          buttons.length > 0 && buttons.every((button) => {
            const icon = button.querySelector('svg')?.getBoundingClientRect();
            const label = button.querySelector('span')?.getBoundingClientRect();
            return icon?.width && label?.width && icon.right <= label.left &&
              Math.abs(icon.y + icon.height / 2 - label.y - label.height / 2) < 1;
          }));
        assert.ok(aligned, `${device}: step icons and labels are misaligned`);
        if (device === 'desktop') {
          const tab = tabs.getByRole('tab', { name: 'Code' }).first();
          const style = () => tab.evaluate((button) => ({
            background: getComputedStyle(button).backgroundColor,
            label: getComputedStyle(button.querySelector('span')).color,
            icon: getComputedStyle(button.querySelector('svg')).color,
            padding: getComputedStyle(button).padding,
          }));
          const before = await style();
          await tab.hover();
          const after = await style();
          assert.equal(after.background, before.background, 'hover filled a step tab');
          assert.equal(after.label, before.label, 'hover changed the label');
          assert.notEqual(after.icon, before.icon, 'hover did not highlight the icon');
          assert.equal(after.padding, '0px');
        }
        // The name of a row, its target and its time stand on one line.
        const drift = await page.locator('[data-activity-row]').evaluateAll((rows) => rows.flatMap((row) => {
          const time = row.querySelector('h4 time, p time');
          if (!time) return [];
          const middles = [...time.closest('h4, p').querySelectorAll('span, time')].flatMap((element) =>
            [...element.childNodes].filter((node) => node.nodeType === 3 && node.textContent.trim() &&
              !element.closest('.sr-only')).map((node) => {
              const range = document.createRange();
              range.selectNodeContents(node);
              const box = range.getBoundingClientRect();
              return box.top + box.height / 2;
            }));
          return [Math.max(...middles) - Math.min(...middles)];
        }));
        assert.ok(drift.length && drift.every((value) => value <= slack), `${device}: a step row is off its line by ${drift}px`);
        // An open step shows its code together with the output.
        assert.ok(await page.locator('[role="tabpanel"] [data-code-body]').count(), `${device}: an open step hides its code`);
      }
      if (state === 'expanded') {
        await page.waitForSelector('[role="tabpanel"] [data-code-body]');
      }
      // A step slides open. Measure it at rest; the spinner of a running step never rests.
      await page.waitForFunction(() => document.getAnimations().every((motion) =>
        motion.playState !== 'running' || motion.effect?.getComputedTiming().endTime === Infinity));
      const boxes = await page.evaluate((texts) => {
        const notes = new Set(texts);
        const boxes = [];
        const ink = (node) => {
          const range = document.createRange();
          range.selectNodeContents(node);
          return range.getBoundingClientRect();
        };
        const add = (kind, node, box) => boxes.push({ kind, text: node.textContent.trim(), top: box.top, bottom: box.bottom, left: box.left });
        for (const part of document.querySelectorAll('section[data-transcript-part]')) {
          // An open step holds its row and its fold in one box.
          for (const el of [...part.children].flatMap((node) => node.matches('[data-step-fold]') ? [...node.children] : [node])) {
            if (el.matches('[data-transcript-user-input]')) {
              // The visible background includes the request's inner padding.
              add('queued', el, el.getBoundingClientRect());
              continue;
            }
            if (el.matches('[data-digest-row]')) {
              // A range over the whole button includes clipped screen-reader labels.
              const title = el.querySelector('[data-step-digest] span');
              if (!title?.textContent.trim()) throw new Error('A step row has no title');
              add('digest', el, ink(title));
              boxes.at(-1).isClosed = !!el.querySelector(':scope > button:first-child[aria-expanded="false"]');
              continue;
            }
            // The fold holds the space around an open step, so that it slides with it. Measure its content.
            const parts = el.matches('[data-slot="collapsible-content"]') ? [...el.firstElementChild?.children ?? []] : [el];
            const shown = parts.map((part) => part.getBoundingClientRect()).filter((item) => item.height);
            if (!shown.length) continue;
            const box = { left: shown[0].left, top: Math.min(...shown.map((item) => item.top)),
              bottom: Math.max(...shown.map((item) => item.bottom)) };
            const note = notes.has(el.textContent.trim());
            add(note ? 'prose' : 'panel', el, note ? ink(el) : box);
          }
        }
        return boxes;
      }, notes);
      assert.equal(boxes[0].kind, 'prose');
      assert.equal(boxes[1].kind, 'digest');
      let checked = 0;
      for (let i = 1; i < boxes.length; i++) {
        const current = boxes[i];
        if (current.kind === 'panel' && boxes[i - 1].kind !== 'digest') continue;
        const gap = current.top - boxes[i - 1].bottom;
        // queued-gaps measures 17px to the ink on either side of the band.
        const queued = current.kind === 'queued' || boxes[i - 1].kind === 'queued';
        const wanted = queued ? 17 : current.kind === 'digest' && boxes[i - 1].isClosed ? closedSteps : expected;
        assert.ok(Math.abs(gap - wanted) <= slack, `${device}/${state}: ${current.kind} ${current.text.slice(0, 40)}: gap ${gap}, expected ${wanted}`);
        checked++;
      }
      assert.ok(checked >= 7, `${device}/${state}: missing transcript parts`);
      assert.ok(boxes[0].left >= 14, `${device}/${state}: no left gutter`);
      if (state === 'open') await checkStepTabs(page, device);
      await checkResize(state);
      console.log(`${device}/${state}: ${checked} boundaries, ${expected}px gap`);
    }
    await context.close();
  }));
} finally {
  await browser.close();
  await server.close();
}
