import assert from 'node:assert/strict';

// The cross keeps its place even when its ink is hidden.
export async function checkTabClose(page, strip, touch) {
  const close = (selected) => strip.locator('[role="tab"][aria-selected="' + selected + '"] + * svg.lucide-x').first();
  const opacity = (selected) => close(selected).evaluate(icon => getComputedStyle(icon).opacity);
  const size = (icon) => icon.evaluate(node => node.getBoundingClientRect().width);
  const panelClose = strip.locator('xpath=ancestor::*[.//button[@aria-label="Close files" or @aria-label="Close right sidebar"]][1]').getByRole('button', { name: /^Close (files|right sidebar)$/i });
  assert.equal(await size(close(true)), await size(panelClose.locator('svg')));
  await page.mouse.move(0, 200);
  assert.equal(await opacity(true), '1');
  assert.equal(await opacity(false), touch ? '1' : '0');
  if (touch) return;
  const tab = strip.getByRole('tab', { selected: false }).first();
  await tab.hover();
  assert.equal(await opacity(false), '1');
  await close(false).locator('xpath=ancestor::button[1]').hover();
  assert.equal(await opacity(false), '1');
  await page.mouse.move(0, 200);
  await close(false).evaluate(icon => icon.closest('button').focus());
  assert.equal(await opacity(false), '1');
  await close(false).evaluate(icon => icon.closest('button').blur());
  assert.equal(await opacity(false), '0');
}
