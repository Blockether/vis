import assert from 'node:assert/strict';

/** Walk the actual scroll surface for checks which need every example mounted. */
export async function loadDesign(page) {
  const slots = page.locator('[data-design-item]');
  const total = await slots.count();
  assert(total > 0);
  assert(await page.locator('[data-component]').count() < total, 'Do not mount all examples on entry');
  await page.evaluate(async () => {
    const slots = [...document.querySelectorAll('[data-design-item]')];
    for (const slot of slots) {
      if (slot.querySelector('[data-component]')) continue;
      slot.scrollIntoView({ block: 'center', behavior: 'instant' });
      await new Promise((resolve, reject) => {
        const observer = new MutationObserver(() => {
          if (!slot.querySelector('[data-component]')) return;
          observer.disconnect();
          clearTimeout(timer);
          resolve();
        });
        observer.observe(slot, { childList: true });
        const timer = setTimeout(() => reject(Error('Missing example ' + slot.dataset.label)), 10000);
      });
    }
    document.querySelector('[data-reference-layout] main').scrollTop = 0;
  });
}
