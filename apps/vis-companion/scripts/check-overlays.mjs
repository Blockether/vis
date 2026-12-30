import assert from 'node:assert/strict';
import { expectedScale } from './check-icons.mjs';

async function checkPicker(page, base, touch) {
  await page.goto(base + 'design.html?scene=ModelPicker&state=exact&theme=modern-light');
  await page.waitForSelector('body[data-scene-ready=exact]');
  const search = page.getByLabel('Search models');
  const panel = page.getByRole('dialog', { name: 'Model' });
  for (const [width, height] of [[320, 568], [359, 740], [360, 740], [390, 844], [568, 320],
    [639, 720], [640, 720], [667, 240], [768, 1024], [1024, 768], [1440, 900]]) {
    await page.setViewportSize({ width, height });
    await search.fill('gpt');
    await page.getByRole('list', { name: 'Matching models' }).waitFor();
    await page.evaluate(() => new Promise((resolve) => requestAnimationFrame(() => requestAnimationFrame(resolve))));
    const mouse = !touch && width >= 640;
    const sizes = await panel.evaluate((node) => {
      const get = (selector) => node.querySelector(selector);
      const provider = get('.picker-provider');
      const rail = get('.picker-column');
      const add = get('.picker-add');
      const row = get('.picker-model');
      const list = row.closest('ul').parentElement;
      const logo = provider.firstElementChild.getBoundingClientRect();
      const plus = add.querySelector('svg');
      const box = node.getBoundingClientRect();
      const name = row.querySelector('[title]:not([role])');
      const speed = get('[aria-label=Speed].level-slider');
      const word = speed.querySelector('.level-slider-word').getBoundingClientRect();
      const edge = speed.getBoundingClientRect().left + speed.clientWidth / 3;
      return {
        inset: Math.min(box.left, box.top, innerWidth - box.right, innerHeight - box.bottom),
        search: get('.search-band').offsetHeight,
        overflow: list.scrollWidth - list.clientWidth,
        visible: Math.min(list.clientHeight, list.parentElement.clientHeight),
        readable: name.clientWidth >= Math.min(96, name.scrollWidth),
        marks: row.querySelectorAll('[role=img] svg').length,
        aligned: Math.abs(logo.left - plus.getBoundingClientRect().left) < 1,
        // Reported: the logos and the plus stood farther in than the mark of the slider.
        indent: logo.left - rail.getBoundingClientRect().left
          - (speed.querySelector('svg').getBoundingClientRect().left - speed.getBoundingClientRect().left),
        // Reported: the glass stood farther in than the logos, and the column cut the names.
        glass: get('.search-band .lucide-search').getBoundingClientRect().left - logo.left,
        query: get('.search-band input').getBoundingClientRect().left
          - provider.querySelector('.emphasis-label').getBoundingClientRect().left,
        cut: [...node.querySelectorAll('.picker-provider .emphasis-label')].filter((el) => el.scrollWidth > el.clientWidth).length,
        rail: rail.offsetWidth,
        centre: logo.left + logo.right - rail.getBoundingClientRect().left - rail.getBoundingClientRect().right,
        // Reported: the ticks were too small to see.
        tick: [speed.querySelector('.level-slider-stop')].map((el) => [el.offsetWidth, el.offsetHeight === speed.clientHeight])[0],
        divider: getComputedStyle(rail).borderRightWidth === '1px'
          && rail.getBoundingClientRect().bottom === add.getBoundingClientRect().bottom,
        contrast: getComputedStyle(plus).color !== getComputedStyle(add).backgroundColor,
        split: word.left < edge && word.right > edge - 3,
        targets: [row, provider, add, get('.level-slider')].map((el) => el.offsetHeight),
      };
    });
    const label = JSON.stringify({ width, height, touch, ...sizes });
    assert.ok(sizes.contrast && sizes.aligned && sizes.divider, label);
    assert.ok(!sizes.split, label);
    assert.ok(Math.abs(sizes.glass) < 1 && Math.abs(sizes.indent) < 1, label);
    if (width >= 640) assert.ok(Math.abs(sizes.query) < 1 && sizes.cut === 0, label);
    // Reported: the column of logos was too wide on a phone.
    else assert.ok(sizes.rail <= 40 && Math.abs(sizes.centre) <= 1, label);
    assert.deepEqual(sizes.tick, [2, true], label);
    // Reported: the search was too tall. It is a compact field and the line below it.
    // On a phone it is lower still.
    assert.equal(sizes.search, (width < 640 ? 30 : expectedScale(width, mouse).compact) + 1, label);
    assert.ok(sizes.inset >= 11 && sizes.overflow === 0, label);
    assert.ok(sizes.readable && sizes.marks === 5, label);
    assert.ok(sizes.visible >= sizes.targets[0] * 2, label);
    if (touch && width >= 640) assert.ok(sizes.targets.every((size) => size >= 44), label);
    // Reported: 44px rows were too tall on a phone, and sliders of 36px too.
    if (width < 640) assert.deepEqual(sizes.targets, [36, 36, 29, 28], label);
    await search.press('ArrowDown');
    assert.ok(await panel.locator('.picker-model').first().evaluate((el) => el === document.activeElement), label);
    await page.keyboard.press('ArrowUp');
    assert.ok(await search.evaluate((el) => el === document.activeElement), label);
    await search.fill('');
    const active = panel.locator('.picker-provider[aria-pressed=true]');
    assert.ok(await active.evaluate((el) => getComputedStyle(el).boxShadow === 'none'
      && getComputedStyle(el).backgroundColor !== getComputedStyle(el.closest('nav')).backgroundColor), label);
  }
}

async function checkSurfaces(page, base, touch) {
  await page.goto(base + 'design.html?scene=Overlays&state=controls');
  await page.waitForSelector('body[data-scene-ready=controls]');
  const button = (name) => page.getByRole('button', { name, exact: true });
  const panel = page.locator('dialog[open], [role=dialog], [role=listbox], [role=menu]').last();
  const assertFits = async (label) => {
    const box = await panel.evaluate((node) => {
      const { left, top, right, bottom } = node.getBoundingClientRect();
      return [left, top, innerWidth - right, innerHeight - bottom, node.clientWidth - node.scrollWidth];
    });
    assert.ok(box.every((n) => n >= -1), label + ' ' + box);
  };
  for (const [width, height] of [[320, 568], [390, 844], [568, 320], [640, 740], [844, 240], [768, 1024], [1440, 900]]) {
    await page.setViewportSize({ width, height });
    const mouse = !touch && width >= 640;
    const { header, action, compact } = expectedScale(width, mouse);
    const context = width + ' ' + (touch ? 'touch' : 'fine');
    for (const name of ['Project', 'Options', 'Date']) {
      const trigger = name === 'Project' ? page.getByRole('combobox') : button(name);
      assert.equal(await trigger.evaluate((el) => el.offsetHeight), compact, context + name);
      await trigger.click();
      await assertFits(context + name);
      if (name === 'Date') {
        assert.equal(await panel.getByRole('gridcell').first().evaluate((el) => el.offsetHeight), touch ? 44 : 32);
        await panel.getByText('Done', { exact: true }).click();
        continue;
      }
      if (name === 'Options') {
        await page.keyboard.press('ArrowRight');
        await page.getByRole('menu', { name: 'Projects' }).waitFor();
        await assertFits(context + ' submenu');
        assert.ok(await panel.evaluate((node) => node.offsetHeight <= Math.ceil(innerHeight * 0.7)));
      }
      const row = panel.locator('[role=option], [role=menuitem]').first();
      assert.equal(await row.evaluate((el) => el.offsetHeight), touch ? 44 : 24, context);
      await page.keyboard.press('End');
      assert.ok(await panel.evaluate((node) => {
        const active = document.activeElement.getBoundingClientRect();
        return node.contains(document.activeElement) && active.bottom <= node.getBoundingClientRect().bottom + 1;
      }), context + ' last option');
      if (name === 'Options') await page.keyboard.press('ArrowLeft');
      await page.keyboard.press('Escape');
      await page.waitForSelector('[role=menu], [role=listbox]', { state: 'detached' });
    }

    for (const name of ['fit', 'full', 'wide', 'split', 'screen', 'bottom', 'right', 'left', 'paste', 'window']) {
      await button(name).click();
      await assertFits(context + name);
      if (name === 'paste') {
        assert.ok(await panel.locator('textarea').evaluate((el) => el.clientHeight >= 96));
        await button('Save').focus();
        await page.keyboard.press('Tab');
        assert.ok(await panel.evaluate((el) => el.contains(document.activeElement)));
      } else if (name === 'window') {
        const floating = width >= 640 && height >= 336;
        assert.equal(await panel.getAttribute('data-mode'), floating ? 'float' : 'pane');
        if (floating) {
          const grip = page.getByRole('separator', { name: 'Resize window' });
          assert.ok(await grip.evaluate((el) => el.offsetHeight >= 32));
          await page.locator('[data-session-surface]').evaluate((el) => { el.style.width = '340px'; });
          await page.waitForSelector('[data-mode=pane]');
          await page.locator('[data-session-surface]').evaluate((el) => el.style.removeProperty('width'));
        }
      } else {
        assert.deepEqual(await panel.evaluate((node) => [
          node.querySelector('header').offsetHeight, node.querySelector('header svg').getBoundingClientRect().height,
          node.querySelector('footer').getBoundingClientRect().bottom <= node.getBoundingClientRect().bottom + 1,
        ]), [header, action, true], context + name);
      }
      await page.keyboard.press('Escape');
      await panel.waitFor({ state: 'detached' });
    }
  }
  // An export or context menu remembers a point even when its original trigger is gone.
  await button('Actions').click();
  await page.setViewportSize({ width: 320, height: 568 });
  await assertFits('Context menu after resize');
  await page.keyboard.press('End');
  assert.ok(await panel.evaluate((node) => {
    const active = document.activeElement;
    return active === [...node.querySelectorAll('button')].at(-1) &&
      active.getBoundingClientRect().bottom <= node.getBoundingClientRect().bottom;
  }));
  await page.keyboard.press('Escape');

  // Both edges of a saved position can move beyond the screen in landscape.
  for (const top of [350, 550]) {
    await page.setViewportSize({ width: 1440, height: 900 });
    const trigger = button('Actions');
    await trigger.evaluate((el, y) => { el.style.cssText = 'position:fixed;right:32px;top:' + y + 'px'; }, top);
    await trigger.click();
    await page.setViewportSize({ width: 568, height: 320 });
    await assertFits('Context menu after rotation from ' + top);
    assert.ok(await panel.evaluate((node) => node.clientHeight >= 2 * node.querySelector('button').offsetHeight));
    await page.keyboard.press('Escape');
  }
}

async function checkQueue(page, base) {
  for (const state of ['paste', 'message']) {
    await page.setViewportSize({ width: 844, height: 240 });
    await page.goto(base + 'design.html?scene=QueueEdit&state=' + state);
    await page.waitForSelector('body[data-scene-ready=' + state + ']');
    const dialog = page.getByRole('dialog');
    for (const [width, height] of [[844, 240], [320, 568], [768, 1024]]) {
      await page.setViewportSize({ width, height });
      assert.ok(await dialog.evaluate((node) => {
        const { top, bottom } = node.getBoundingClientRect();
        const save = node.querySelector('footer button:last-child').getBoundingClientRect();
        return top >= 0 && bottom <= innerHeight && save.bottom <= bottom &&
          node.scrollHeight <= node.clientHeight && node.scrollWidth <= node.clientWidth;
      }), state + ' editor must keep its footer above the keyboard at ' + width);
    }
  }
}

export async function checkOverlays(browser, base) {
  for (const touch of [true, false]) {
    const page = await browser.newPage({ hasTouch: touch, isMobile: touch, reducedMotion: 'reduce' });
    try {
      page.setDefaultTimeout(15000);
      await checkSurfaces(page, base, touch);
      await checkPicker(page, base, touch);
      if (touch) await checkQueue(page, base);
    } finally {
      await page.close();
    }
  }
}
