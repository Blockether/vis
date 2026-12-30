import assert from 'node:assert/strict';
import { expectedScale } from './check-icons.mjs';

// Every tab keeps its close icon visible, including inactive tabs.
export async function checkTabClose(page, strip, touch) {
  const close = (selected) => strip.locator('[role="tab"][aria-selected="' + selected + '"] + * svg.lucide-x').first();
  const opacity = (selected) => close(selected).evaluate(icon => getComputedStyle(icon).opacity);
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
  const crosses = strip.locator('[role="tab"] + * svg.lucide-x');
  assert.equal(await crosses.count(), await strip.getByRole('tab').count());
  assert.ok(await crosses.evaluateAll(icons => icons.every(icon => getComputedStyle(icon).opacity === '1')), 'All tab crosses visible at rest');
  if (touch) return;
  for (const selected of [true, false]) {
    const icon = close(selected);
    const ink = () => icon.evaluate(svg => getComputedStyle(svg).color);
    const strength = () => icon.evaluate(svg => Number(getComputedStyle(svg.closest('button')).opacity));
    const initial = await ink();
    assert.equal(await strength(), 1);
    await strip.getByRole('tab', { selected }).first().hover();
    assert.equal(await ink(), initial, 'Hovering the label leaves the cross unchanged');
    assert.equal(await strength(), 1, 'Hovering the label keeps the cross visible');
    await icon.locator('xpath=ancestor::button[1]').hover();
    const hovered = await strength();
    assert.ok(hovered > 0 && hovered < 1, 'The close action dims without changing its ink');
    const box = await icon.boundingBox();
    for (const dx of [1, box.width / 2, box.width - 1]) {
      await page.mouse.move(box.x + dx, box.y + box.height / 2);
      assert.equal(await opacity(selected), '1');
      assert.equal(await ink(), initial);
      assert.equal(await strength(), hovered);
    }
    await page.mouse.move(0, 200);
    assert.equal(await ink(), initial);
    assert.equal(await strength(), 1);
  }
  await close(false).evaluate(icon => icon.closest('button').focus());
  assert.equal(await opacity(false), '1');
  await close(false).evaluate(icon => icon.closest('button').blur());
  assert.equal(await opacity(false), '1');
}
