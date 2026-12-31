// The touch area of a small control reaches beyond its face. It must not cover the face of another control:
// a tap on what a person sees would do something else.
import assert from 'node:assert/strict';

const CONTROLS = 'button, a[href], input, select, textarea, summary, [role=button], [role=checkbox], [role=option], [role=radio], [role=switch], [role=tab]';

/** Each face of which another control takes a part by its invisible reach. */
function coveredFaces(root, selector) {
  const name = control => (control.getAttribute('aria-label') || control.textContent || control.localName).trim().slice(0, 40);
  const found = new Set();
  for (const control of root.querySelectorAll(selector)) {
    if (control.disabled || !control.checkVisibility({ visibilityProperty: true })) continue;
    control.scrollIntoView({ block: 'center', inline: 'nearest' });
    const face = control.getBoundingClientRect();
    if (face.width < 4 || face.height < 4) continue;
    for (const across of [0.1, 0.3, 0.5, 0.7, 0.9]) {
      for (const down of [0.1, 0.5, 0.9]) {
        const x = face.left + face.width * across, y = face.top + face.height * down;
        const hit = document.elementFromPoint(x, y)?.closest(selector);
        if (!hit || hit.contains(control) || control.contains(hit)) continue;
        const other = hit.getBoundingClientRect();
        // A control that is drawn over another one takes its place there.
        if (x >= other.left && x <= other.right && y >= other.top && y <= other.bottom) continue;
        // The button in a field and the mark on a canvas item belong to what they cover.
        if (hit.dataset.canvasTalk || (other.left >= face.left && other.right <= face.right && other.top >= face.top && other.bottom <= face.bottom)) continue;
        found.add(control.closest('[data-component]')?.dataset.component + ': "' + name(hit) + '" covers "' + name(control) + '"');
      }
    }
  }
  return [...found];
}

export async function checkTouchAreas(page, scope = 'body') {
  const found = await page.locator(scope).evaluateAll((roots, [body, selector]) => {
    const read = new Function('return ' + body)();
    return roots.flatMap(root => read(root, selector));
  }, [coveredFaces.toString(), CONTROLS]);
  assert.deepEqual(found, [], 'A touch area covers another control');
}
