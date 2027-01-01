import { checkTabClose } from './check-tab-close.mjs';
import assert from 'node:assert/strict';
import { expectedScale } from './check-icons.mjs';

// Compare the actual search faces, including the space reserved by scrollbars.
async function search(face) {
  return face.evaluate((node) => {
    const rect = node.getBoundingClientRect();
    const parent = node.parentElement.getBoundingClientRect();
    const style = getComputedStyle(node);
    const text = getComputedStyle(node.querySelector('input') ?? node);
    const glass = node.querySelector('.lucide-search').getBoundingClientRect();
    return {
      height: rect.height, edges: [rect.left - parent.left, parent.right - rect.right],
      glass: [glass.left - rect.left, glass.width], gap: style.columnGap, radius: style.borderRadius,
      type: [text.fontSize, text.lineHeight, text.fontWeight],
    };
  });
}

export async function checkSidebars(browser, base) {
  for (const touch of [true, false]) {
    const page = await browser.newPage({ viewport: { width: 390, height: 900 }, isMobile: touch, hasTouch: touch, reducedMotion: 'reduce' });
    const open = async (name, state) => {
      await page.goto(base + 'tests/pages/index.html?page=' + name + '&state=' + state + '&theme=modern-light');
      await page.waitForSelector('body[data-page-ready=' + state + ']');
      await page.evaluate(() => { document.documentElement.dataset.style = 'modern'; });
      await page.evaluate(() => document.fonts.ready);
    };
    const widths = touch ? [320, 359, 360, 390, 639, 640, 767, 768, 1024] : [320, 520, 574, 639, 640, 1280, 1440];
    const resize = async (width) => {
      await page.setViewportSize({ width, height: 900 });
      // Changing the docking mode remounts the panel after the media query fires.
      await page.evaluate(() => new Promise((resolve) => requestAnimationFrame(() => requestAnimationFrame(resolve))));
    };
    const settings = new Map();
    const rowHeight = touch ? 32 : 28;
    try {
      await open('Settings', 'navigation');
      for (const width of widths) {
        await resize(width);
        const nav = page.locator('.settings-view nav');
        const field = nav.locator('.search-band');
        assert.equal(await nav.evaluate((el) => el.scrollWidth - el.clientWidth), 0, 'Settings scroll at ' + width);
        const add = nav.getByRole('button', { name: 'Add machine', exact: true });
        if (touch) assert.ok(await add.evaluate((el) => {
          const box = el.getBoundingClientRect();
          const x = box.left + box.width / 2;
          const y = box.top + box.height / 2;
          return [-21, 21].every((dy) => el.contains(document.elementFromPoint(x, y + dy)));
        }), 'Add machine reach at ' + width);
        const application = page.getByRole('button', { name: 'Application', exact: true });
        assert.equal(await application.evaluate((el) => el.offsetHeight), rowHeight);
        if (width >= 640) {
          // Application has compact controls. Switching to standard fields must not move the rail.
          const position = await application.boundingBox();
          const compact = await search(field);
          await add.click();
          const standard = await search(field);
          assert.deepEqual(compact, { ...standard, height: touch ? 32 : 28 }, 'Application search at ' + width);
          assert.deepEqual(await application.boundingBox(), position, 'Settings rail moved at ' + width);
          settings.set(width, standard);
          await nav.getByRole('button', { name: 'Cancel adding a machine' }).click();
        } else {
          settings.set(width, await search(field));
        }
        const close = page.locator('.settings-view > [data-slot=dialog-header] [data-action=close] svg');
        assert.equal(await close.evaluate((el) => el.getBoundingClientRect().width), expectedScale(width, !touch && width >= 640).action);
      }
      await resize(390);
      await open('Sessions', 'list');
      for (const width of widths) {
        await resize(width);
        const trigger = page.locator('.project-list .search-band');
        if (width < 1024) assert.deepEqual(await search(trigger), settings.get(width), 'Search sessions at ' + width);
        else await trigger.waitFor({ state: 'hidden' });
        const rows = await page.locator('.project-list :is(.project-row-height, .session-row-height):visible')
          .evaluateAll((nodes) => [...new Set(nodes.map((el) => el.offsetHeight))]);
        assert.deepEqual(rows, [rowHeight], 'Project and session rows at ' + width);
        const machine = page.locator('[aria-label="Machines"] button').first();
        assert.deepEqual(await machine.evaluate((el) => [el.offsetHeight, getComputedStyle(el).fontSize]),
          [rowHeight, '12px'], 'Machine at ' + width);
      }
      await resize(390);
      await page.getByRole('button', { name: 'Search sessions' }).click();
      const field = page.locator('[data-slot=sidebar-search] .search-band');
      await field.waitFor();
      const recent = page.locator('[data-slot=sidebar-search] .type-navigation-section').first();
      assert.equal(await recent.evaluate((el) => getComputedStyle(el).fontSize), '14px');
      for (const width of widths) {
        await resize(width);
        assert.deepEqual(await search(field), settings.get(width), 'Open search at ' + width);
      }

      await resize(390);
      await open('SessionFooter', 'sidebar');
      await page.getByRole('button', { name: 'Right sidebar', exact: true }).click();
      const panel = page.getByRole('complementary', { name: 'Session sidebar' });
      const tab = (name) => panel.getByRole('tab', { name, exact: true });
      await tab('Live').waitFor();
      await tab('Files').click();
      await panel.getByTitle('src/').waitFor();
      await checkTabClose(page, panel.getByRole('tablist', { name: 'Session sidebar' }), touch);
      for (const width of widths) {
        await resize(width);
        const header = rowHeight;
        const { row, action, mark } = expectedScale(width, !touch && width >= 640);
        assert.deepEqual(await search(panel.locator('.search-band')), settings.get(width), 'Find files at ' + width);
        const spacing = await panel.getByRole('tab').evaluateAll(tabs => tabs.map(tab => {
          const close = tab.nextElementSibling;
          const icon = tab.querySelector('svg').getBoundingClientRect();
          const cross = close.querySelector('svg').getBoundingClientRect();
          return [icon.left - tab.getBoundingClientRect().left, close.getBoundingClientRect().right - cross.right,
            Math.abs(icon.top + icon.height / 2 - cross.top - cross.height / 2)];
        }));
        for (const [left, right, offset] of spacing) {
          assert.ok(left > 0 && Math.abs(left - right) <= 1 && offset <= 1,
            'Tab insets and vertical alignment at ' + width + ': ' + [left, right, offset]);
        }
        const metrics = await panel.evaluate((node, touch) => {
          const box = (selector) => node.querySelector(selector).getBoundingClientRect();
          const strip = node.querySelector('header [role=tablist]');
          const bar = box('header');
          const actions = [...node.querySelectorAll('header button, .search-actions button:enabled')];
          const missed = actions.filter((button) => {
            const rect = button.getBoundingClientRect();
            const top = button.closest('header') ? bar.top : rect.top + rect.height / 2 - 22;
            return touch && ![1, 43].every((y) => button.contains(document.elementFromPoint(rect.left + rect.width / 2, top + y)));
          }).map((button) => button.ariaLabel ?? button.textContent);
          return {
            scrollbar: getComputedStyle(strip).scrollbarWidth, vertical: getComputedStyle(strip).overflowY, bar: bar.height, tabs: [...new Set([...node.querySelectorAll('header [role=tab]')].map((tab) => tab.offsetHeight))],
            rows: [...node.querySelectorAll('nav button')].map((el) => el.offsetHeight),
            labels: [...node.querySelectorAll('header [role=tab]')].every((el) => el.innerText.trim() && el.clientWidth >= el.scrollWidth),
            icons: ['[data-action=close] svg', '.search-actions svg', '[title="src/"] svg', '[title="src/"] .lucide-folder'].map((selector) => box(selector).width),
            missed,
          };
        }, touch);
        assert.deepEqual(metrics, { scrollbar: 'none', vertical: 'hidden', bar: header, tabs: [header], rows: [rowHeight, rowHeight], labels: true, icons: [action, action, mark, row], missed: [] },
          'Session sidebar at ' + width);
        // User report: no hole above the search, and the menu shows its last row.
        assert.equal(await panel.evaluate((node) => node.querySelector('.search-band').getBoundingClientRect().top
          - node.querySelector('header').getBoundingClientRect().bottom), touch ? (44 - header) + (44 - rowHeight) / 2 : 8, 'Gap above the file search at ' + width);
        if ([320, 390, 768, 1280].includes(width)) {
          await panel.getByRole('button', { name: 'Group actions', exact: true }).click();
          const menu = page.getByRole('menu', { name: 'Group actions' });
          assert.deepEqual(await menu.evaluate((node) => [
            node.querySelector('[role=menuitem]').offsetHeight, node.scrollHeight - node.clientHeight,
          ]), [touch ? 32 : 24, 0], 'Group menu at ' + width);
          await page.keyboard.press('Escape');
          await menu.waitFor({ state: 'detached' });
          for (const [name, selector] of [
            ['Review', '.pane-header'],
            ['Tasks', '[role=region][aria-label=Tasks] > div:first-child'],
            ['Live', 'aside[aria-label="Live views"] > div:first-child'],
          ]) {
            await tab(name).click();
            const height = await panel.locator(selector).first().evaluate((el) => el.offsetHeight);
            // Task rows are compact headers over their output.
            const compact = touch ? 32 : 28;
            assert.equal(height, name === 'Tasks' ? compact : rowHeight, name + ' at ' + width);
          }
          await tab('Files').click();
        }
      }
      await panel.getByText('routes.ts', { exact: true }).click();
      const file = tab('routes.ts');
      await file.waitFor();
      const dimensions = (button) => button.evaluate(node => {
        const style = getComputedStyle(node);
        const box = node.getBoundingClientRect();
        const icon = node.querySelector('svg').getBoundingClientRect();
        const close = node.nextElementSibling.querySelector('svg').getBoundingClientRect();
        return {
          height: box.height, font: style.fontFamily, size: style.fontSize, weight: style.fontWeight, leading: style.lineHeight, gap: style.columnGap,
          inset: icon.left - box.left, icon: icon.width, close: close.width,
          after: close.left - box.right + parseFloat(style.paddingRight),
          end: node.nextElementSibling.getBoundingClientRect().right - close.right,
        };
      });
      for (const width of touch ? [390, 768] : [740, 1280]) {
        await resize(width);
        assert.equal((await dimensions(file)).size, '11px');
        assert.deepEqual(await dimensions(file), await dimensions(tab('Files')), 'File and sidebar tabs at ' + width);
      }
      await panel.getByRole('button', { name: 'Close routes.ts' }).click();
      await resize(widths.at(-1));
      // The panel inherits the shared icon role. A rule on the panel wins over it.
      for (const [icons, expected] of [
        [':root { --icon-row: 17px; }', 17],
        [':root { --icon-row: 17px; } .session-sidebar { --icon-row: 19px; }', 19],
      ]) {
        const style = await page.addStyleTag({ content: ':root { --height-lg: 48px; } ' + icons });
        assert.deepEqual(await panel.evaluate((node) => [
          node.querySelector('header').offsetHeight, node.querySelector('nav button').offsetHeight,
          node.querySelector('nav button .lucide-folder').getBoundingClientRect().width,
        ]), [48, 48, expected], icons);
        await style.evaluate((node) => node.remove());
      }
      await panel.getByRole('button', { name: 'Group actions', exact: true }).click();
      await page.getByRole('menuitem', { name: 'Browser', exact: true }).click();
      assert.equal(await tab('Browser').count(), 1, 'The menu opens one browser');
      for (const width of [320, 359, 390, widths.at(-1)]) {
        await resize(width);
        const address = panel.getByRole('textbox', { name: 'Address' });
        const bar = await address.evaluate(input => {
          const form = input.form;
          const { top, height } = input.getBoundingClientRect();
          const aligned = [...form.querySelectorAll('button')].every(button => {
            const box = button.getBoundingClientRect();
            return !box.width || Math.abs(box.top + box.height / 2 - top - height / 2) <= 1;
          });
          return { aligned, height: form.offsetHeight, overflow: form.scrollWidth - form.clientWidth, width: input.offsetWidth };
        });
        assert.ok(bar.aligned && !bar.overflow && bar.height <= (touch ? 45 : 33) && bar.width >= 120,
          'Single Browser row at ' + width + ': ' + JSON.stringify(bar));
        if (width === 320) {
          await panel.getByRole('button', { name: 'Page tools' }).click();
          assert.ok(await page.getByRole('menuitem', { name: 'Annotate' }).isDisabled());
          assert.equal(await page.getByRole('menuitem', { name: 'Comments', exact: true }).count(), 0);
          await page.keyboard.press('Escape');
          await panel.getByRole('button', { name: 'Browser options' }).click();
          await page.getByRole('menuitem', { name: 'Device toolbar' }).waitFor();
          await page.keyboard.press('Escape');
        }
      }
      if (!touch) {
        const review = tab('Review');
        const cross = panel.getByRole('button', { name: 'Close Review tab' }).locator('svg');
        await review.hover();
        const cursor = locator => locator.evaluate(node => getComputedStyle(node).cursor);
        assert.equal(await cursor(review), 'grab');
        assert.equal(await cursor(cross), 'pointer');
        // The close target ends exactly where the next tab starts.
        const edges = await review.evaluate(tab => {
          const pair = tab.parentElement;
          const { right, top, bottom } = pair.getBoundingClientRect();
          const x = Math.ceil(right);
          const hit = dx => document.elementFromPoint(x + dx, (top + bottom) / 2);
          return [pair.contains(hit(-1)), pair.nextElementSibling.contains(hit(0))];
        });
        assert.deepEqual(edges, [true, true], 'Review must not steal the first pixel of the next tab');
        // With Browser active, leave the pointer still in the middle of Review.
        const samples = await cross.evaluate(async svg => {
          const values = new Set();
          for (let frame = 0; frame < 60; frame++) {
            await new Promise(requestAnimationFrame);
            values.add(getComputedStyle(svg).opacity);
          }
          return [...values];
        });
        assert.deepEqual(samples, ['1'], 'Review cross under a stationary pointer');
        assert.equal(await tab('Browser').getAttribute('aria-selected'), 'true');
        await page.mouse.move(0, 200);
        assert.equal(await cross.evaluate(svg => getComputedStyle(svg).opacity), '1', 'Review cross stays visible outside the tab');
        const browserTab = tab('Browser');
        await browserTab.hover();
        await page.mouse.down();
        try {
          const box = await browserTab.boundingBox();
          await page.mouse.move(box.x + box.width / 2 + 8, box.y + box.height / 2);
          assert.equal(await cursor(browserTab), 'grabbing');
        } finally {
          await page.mouse.up();
        }
        assert.equal(await cursor(browserTab), 'grab');
      }
      if (touch) await resize(390);
      await checkAnnotations(page, panel, base, touch);
      await panel.getByRole('button', { name: 'Close Browser tab' }).click();
      assert.equal(await tab('Browser').count(), 0);
    } finally {
      await page.close();
    }
  }
}

async function checkAnnotations(page, panel, base, touch) {
  const script = await page.request.get(base + 'vis-browser.js');
  assert.ok(script.ok());
  const source = await script.text();
  const url = 'http://127.0.0.1:19190/';
  await page.route(url, route => route.fulfill({
    contentType: 'text/html',
    body: `<!doctype html><meta name="viewport" content="width=device-width, initial-scale=1"><script data-vis-parent="${new URL(base).origin}">${source}</script>
      <style>body{min-height:200vh}</style><h2>News</h2><p class="controls"><button id="save" onclick="this.remove()">Subscribe</button></p>
      <input placeholder="Email" value="private">`,
  }));
  const address = panel.getByRole('textbox', { name: 'Address' });
  await address.fill(url);
  await address.press('Enter');
  const frame = panel.frameLocator('iframe[title="Browser page"]');
  const click = name => panel.getByRole('button', { name, exact: true }).click();
  const comment = panel.getByLabel('Comment', { exact: true });
  const pick = async selector => {
    await frame.locator('vis-pick').click({ trial: true, position: { x: 16, y: 8 } });
    const box = await frame.locator(selector).boundingBox();
    const x = box.x + box.width / 2;
    const y = box.y + box.height / 2;
    if (touch) await page.touchscreen.tap(x, y);
    else await page.mouse.click(x, y);
    await comment.waitFor();
    assert.equal(await panel.getByRole('button', { name: 'Edit styles' }).count(), 0);
  };
  await frame.locator('#save').waitFor();
  await click('Browser options');
  await page.getByRole('menuitem', { name: 'Device toolbar' }).click();
  await page.getByRole('menuitemradio', { name: 'Responsive', exact: true }).click();
  if (await panel.getByRole('button', { name: 'Annotate', exact: true }).isVisible()) await click('Annotate');
  else {
    await click('Page tools');
    await page.getByRole('menuitem', { name: 'Annotate', exact: true }).click();
  }
  await pick('#save');
  const height = () => comment.evaluate(node => node.parentElement.offsetHeight);
  assert.equal(await height(), 28);
  assert.equal(await panel.getByLabel('Add comment', { exact: true }).count(), 0);
  const initial = (await comment.boundingBox()).y;
  const scroll = y => frame.locator('body').evaluate((body, offset) => body.ownerDocument.defaultView.scrollTo(0, offset), y);
  await scroll(24);
  await page.waitForFunction(top => {
    const field = document.querySelector('[data-browser-panel] [aria-label="Comment"]');
    return field && Math.abs(field.getBoundingClientRect().y - top + 24) < 2;
  }, initial);
  await scroll(240);
  await comment.waitFor({ state: 'hidden' });
  await scroll(0);
  await comment.waitFor();
  await comment.fill('Wrapped comment '.repeat(12));
  assert.equal(await height(), 28);
  await comment.fill('Update button');
  const scale = async name => {
    await panel.getByRole('combobox', { name: 'Scale' }).click();
    await page.getByRole('option', { name, exact: true }).click();
  };
  await scale('200%');
  const scroller = panel.locator('[data-page-scroll]');
  await scroller.evaluate(node => node.scrollTo(8, 40));
  assert.deepEqual(await scroller.evaluate(node => [node.scrollLeft, node.scrollTop]), [8, 40]);
  assert.equal(await comment.inputValue(), 'Update button');
  const target = await frame.locator('#save').boundingBox();
  const outline = await frame.locator('vis-pick-outline').boundingBox();
  const pin = await frame.locator('vis-pick-pin').boundingBox();
  for (const key of ['x', 'y', 'width', 'height']) assert.ok(Math.abs(target[key] - outline[key]) <= 2);
  assert.ok(Math.abs(pin.x + pin.width / 2 - target.x - target.width) < 2);
  assert.ok(Math.abs(pin.y + pin.height / 2 - target.y) < 2);
  const dock = await comment.evaluate(node => node.closest('.pointer-events-auto').getBoundingClientRect().y);
  assert.ok(Math.abs(dock - target.y - target.height - 6) < 2);
  await scale('Fit to window');
  await click('Select parent element');
  await panel.getByText('p.controls', { exact: true }).waitFor();
  assert.equal(await comment.inputValue(), 'Update button');
  await click('Add comment');
  assert.equal(await panel.getByRole('button', { name: 'Accept' }).count(), 0);
  await pick('h2');
  await frame.locator('vis-pick-pin').nth(1).waitFor();
  assert.equal(await comment.inputValue(), '');
  if (!touch) assert.ok(await comment.evaluate(node => node === document.activeElement));
  await comment.fill('Update title');
  await click('Add comment');
  await pick('input');
  await comment.fill('Change hint');
  await click('Add comment');
  await frame.locator('vis-pick-pin').nth(2).waitFor();
  assert.deepEqual(await frame.locator('vis-pick-pin').allTextContents(), ['1', '2', '3']);
  await pick('vis-pick-pin:first-of-type');
  assert.equal(await comment.inputValue(), 'Update button');
  await comment.fill('Updated');
  await click('Save comment');
  await comment.waitFor({ state: 'detached' });
  if (touch) await page.getByRole('button', { name: 'Close right sidebar' }).click();
  await page.getByTitle('Browser · 1 Updated', { exact: true }).waitFor();
  assert.equal(await page.getByTitle('Browser · 1 Update button', { exact: true }).count(), 0);
  await page.getByRole('button', { name: 'Remove Browser · 2 Update title' }).click();
  if (touch) await page.getByRole('button', { name: 'Right sidebar', exact: true }).click();
  await panel.waitFor();
  if (!await frame.locator('vis-pick').isVisible()) await click('Annotate');
  await frame.locator('vis-pick-pin').nth(1).waitFor();
  await frame.locator('vis-pick-pin').nth(2).waitFor({ state: 'detached' });
  assert.deepEqual(await frame.locator('vis-pick-pin').allTextContents(), ['1', '3']);
  assert.equal(await frame.locator('#save').evaluate(node => node.style.width), '');
}
