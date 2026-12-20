import assert from 'node:assert/strict';
import { setTimeout as sleep } from 'node:timers/promises';

// Inspect compositor frames, not the DOM: a paint-skipped turn still has text and a box.
export async function probeFastScroll(page, cdp, transcript, viewport, { reportOnly = false, onCaptured } = {}) {
  const box = await transcript.boundingBox();
  assert(box && box.height > 300, 'Transcript viewport is missing');
  await page.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
  const frames = [];
  let phase = 'tail';
  const receive = ({ data, sessionId }) => {
    void cdp.send('Page.screencastFrameAck', { sessionId }).catch((error) => console.error('Screencast ack:', error));
    frames.push({ phase, data });
  };
  cdp.on('Page.screencastFrame', receive);
  await cdp.send('Page.startScreencast', { format: 'jpeg', quality: 75, maxWidth: 640, everyNthFrame: 1 });
  const top = () => transcript.evaluate((scroller) => scroller.scrollTop);
  const initial = await top();
  // Count turn rows that the fling mounts and drops: a remount is the work this probe prices.
  await transcript.evaluate((scroller) => {
    const counts = { mounted: 0, dropped: 0 };
    const rows = (nodes) => [...nodes].reduce((sum, node) => sum + (node instanceof Element
      ? node.matches('[data-turn-id]') + node.querySelectorAll('[data-turn-id]').length : 0), 0);
    const observer = new MutationObserver((records) => {
      for (const record of records) {
        counts.mounted += rows(record.addedNodes);
        counts.dropped += rows(record.removedNodes);
      }
    });
    observer.observe(scroller, { childList: true, subtree: true });
    window.benchRowCounts = { counts, observer };
  });
  try {
    await sleep(350);
    phase = 'up';
    for (let n = 0; n < 10; n++) {
      await page.mouse.wheel(0, -5_500);
      await sleep(90);
    }
    await sleep(300);
    assert(initial - await top() > 25_000, 'Fast scroll up did not move through history');
    phase = 'top';
    await page.mouse.wheel(0, -500_000);
    await sleep(500);
    assert(await top() <= 4, 'Fling did not reach top');
    phase = 'down';
    for (let n = 0; n < 10; n++) {
      await page.mouse.wheel(0, 45_000);
      await sleep(90);
    }
    await sleep(350);
    assert(await top() > 100_000, 'Fast scroll down did not move through history');
  } finally {
    await cdp.send('Page.stopScreencast');
    cdp.off('Page.screencastFrame', receive);
  }
  const rows = await page.evaluate(() => {
    window.benchRowCounts.observer.disconnect();
    return window.benchRowCounts.counts;
  });
  await onCaptured?.();
  // Decode only after capture. Reading layout or screenshots during the fling changes timing.
  const summary = await page.evaluate(async ({ frames, box, viewport }) => {
    const canvas = new OffscreenCanvas(144, 160);
    const ctx = canvas.getContext('2d', { willReadFrequently: true });
    const result = {};
    await Array.fromAsync(frames, async ({ phase, data }, index) => {
      const bytes = Uint8Array.from(atob(data), (char) => char.charCodeAt(0));
      const image = await createImageBitmap(new Blob([bytes], { type: 'image/jpeg' }));
      const x = image.width / viewport.width;
      const y = image.height / viewport.height;
      // Stay inside the transcript, away from sticky controls and its scrollbar.
      ctx.drawImage(image, (box.x + box.width * .08) * x, (box.y + box.height * .15) * y,
        box.width * .84 * x, box.height * .66 * y, 0, 0, 144, 160);
      image.close();
      const rgba = ctx.getImageData(0, 0, 144, 160).data;
      let ink = 0, flat = 0, longest = 0;
      for (let row = 0; row < 160; row++) {
        let lo = 255, hi = 0;
        for (let col = 0; col < 144; col++) {
          const i = (row * 144 + col) * 4;
          const luma = (rgba[i] * 2 + rgba[i + 1] * 5 + rgba[i + 2]) / 8;
          lo = Math.min(lo, luma);
          hi = Math.max(hi, luma);
        }
        if (hi - lo >= 12) { ink++; flat = 0; }
        else longest = Math.max(longest, ++flat);
      }
      const entry = result[phase] ??= { frames: 0, blank: [], band: [] };
      entry.frames++;
      if (ink <= 3) entry.blank.push(index);
      // The dense fixture has no gap spanning 70% of the crop.
      if (longest >= 112) entry.band.push(index);
    });
    return result;
  }, { frames, box, viewport });
  console.error('Transcript scroll frames:', JSON.stringify(summary));
  assert(summary.tail?.frames, 'No frame captured at rest');
  for (const phase of ['up', 'top', 'down']) {
    const entry = summary[phase];
    assert(entry?.frames >= (phase === 'top' ? 1 : 4), `Insufficient compositor frames: ${phase}`);
  }
  const missing = Object.fromEntries(Object.entries(summary)
    .filter(([, { band }]) => band.length).map(([phase, { band }]) => [phase, band]));
  if (!reportOnly) assert.deepEqual(missing, {}, 'Transcript lost paint in captured frames');
  return { ...Object.fromEntries(Object.entries(summary).map(([phase, { frames, blank, band }]) => [phase, {
    frames, blank: blank.length, band: band.length,
  }])), rows };
}
