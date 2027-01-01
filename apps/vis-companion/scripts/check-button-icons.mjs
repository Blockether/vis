import assert from 'node:assert/strict';

export const buttonLabels = ['default', 'outline', 'cancel', 'danger', 'info'];

export async function checkIconPickers(page) {
  // Finish scrolling before opening a picker. Scrolling dismisses a popover.
  await page.locator('#button').evaluate(node => node.scrollIntoView({ block: 'center' }));
  const rows = page.locator('#button [data-button-example]');
  assert.equal(await rows.count(), buttonLabels.length);
  const strokes = await rows.locator('[data-sample] svg').evaluateAll(icons =>
    icons.map(icon => getComputedStyle(icon).strokeWidth));
  assert.equal(new Set(strokes).size, 1, 'Close and adjacent button icons should have the same stroke');
  for (const row of await rows.all()) {
    const sample = row.locator('[data-sample]');
    for (const [side, name] of [['left', 'Search'], ['right', 'Save']]) {
      await row.getByRole('button', { name: new RegExp('Choose ' + side + ' icon') }).click();
      const dialog = page.getByRole('dialog', { name: 'Choose ' + side + ' icon' });
      await dialog.getByRole('searchbox').fill(name);
      await dialog.getByRole('button', { name, exact: true }).click();
      await dialog.waitFor({ state: 'hidden' });
      assert.equal(await sample.locator('.lucide-' + name.toLowerCase()).count(), 1);
    }
    assert.equal(await sample.locator('svg').count(), 2);
    assert.equal(await sample.locator('.lucide-x').count(), 0);
    assert.equal(await sample.locator('button').count(), 1, 'A decorative icon must not remove the example');
    await row.getByRole('checkbox').first().click();
    assert.equal(await sample.locator('svg').count(), 1);
    assert.equal(await sample.locator('.lucide-save').count(), 1);
    await row.getByRole('checkbox').first().click();
    assert.equal(await sample.locator('.lucide-search').count(), 1);
  }
}
