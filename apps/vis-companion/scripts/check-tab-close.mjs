import assert from 'node:assert/strict';
import { expectedScale } from './check-icons.mjs';

// The cross keeps its place even when its ink is hidden.
export async function checkTabClose(page, strip, touch) {
  const close = (selected) => strip.locator('[role="tab"][aria-selected="' + selected + '"] + * svg.lucide-x').first();
  const opacity = (selected) => close(selected).evaluate(async icon => {
    await Promise.all(icon.getAnimations().map(anim => anim.finished));
    return getComputedStyle(icon).opacity;
  });
  // Measure the rendered SVG viewBox independently of the button's hit area.
  const size = (icon) => icon.evaluate(node => Math.round(node.getScreenCTM().a * node.viewBox.baseVal.width));
  const panelClose = strip.locator('xpath=ancestor::*[.//button[@aria-label="Close files" or @aria-label="Close right sidebar"]][1]').getByRole('button', { name: /^Close (files|right sidebar)$/i });
  const { width } = page.viewportSize();
  const { mark, action } = expectedScale(width, !touch && width >= 640);
  assert.equal(await size(panelClose.locator('svg')), action, 'The panel close button should match the other actions');
  assert.equal(await size(close(true)), mark, 'The close glyph should use the mark size');
  assert.equal(await size(close(false)), mark);
  await page.mouse.move(0, 200);
  assert.equal(await opacity(true), '1');
  assert.equal(await opacity(false), touch ? '1' : '0');
  if (touch) return;
  const tab = strip.getByRole('tab', { selected: false }).first();
  await tab.hover();
  assert.equal(await opacity(false), '1');
  // Moving across one tab must not flash the cross or change its colour.
  const ink = () => close(false).evaluate(svg => [getComputedStyle(svg).color, getComputedStyle(svg).opacity]);
  const initial = await ink();
  const box = await tab.boundingBox();
  const cross = await close(false).boundingBox();
  for (const x of [box.x + box.width - 1, box.x + box.width, cross.x + cross.width / 2, box.x + box.width - 1]) {
    await page.mouse.move(x, box.y + box.height / 2);
    assert.deepEqual(await ink(), initial, 'Stable tab close while crossing the label boundary');
  }
  await close(false).locator('xpath=ancestor::button[1]').hover();
  assert.equal(await opacity(false), '1');
  await page.mouse.move(0, 200);
  await close(false).evaluate(icon => icon.closest('button').focus());
  assert.equal(await opacity(false), '1');
  await close(false).evaluate(icon => icon.closest('button').blur());
  assert.equal(await opacity(false), '0');
}
