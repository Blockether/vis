import assert from 'node:assert/strict';
import { createHash } from 'node:crypto';

// DOM text alone cannot tell what the browser can find. Search for each rendered request
// and answer through the browser's Find implementation.
async function checkNativeFind(page, turns) {
  const queries = turns.flatMap((turn) => [
    turn.request, turn.iterations[0].assistant_prose.replaceAll('**', ''),
  ]);
  const missing = await page.evaluate((queries) => {
    const selection = document.getSelection();
    selection.removeAllRanges();
    const missing = [];
    for (const query of queries) {
      if (!window.find(query, true, false, true)) missing.push(query);
    }
    selection.removeAllRanges();
    return missing;
  }, queries);
  assert.equal(missing.length, 0, `Native Find missed ${missing.length} queries: ${missing.slice(0, 5).join(', ')}`);
  return queries.length;
}

// Chromium does not expose every paint-skipped answer in a single AX snapshot on main.
// Compare like with like: capture what the engine exposes at the same three reader positions.
async function checkHistoryAX(page, cdp, transcript, turns) {
  const samples = {};
  for (const index of [0, Math.floor(turns.length / 2), turns.length - 1]) {
    const turn = turns[index];
    const row = transcript.locator(`[data-turn-id="${turn.turn_id}"]`);
    await row.evaluate((node) => {
      node.dispatchEvent(new WheelEvent('wheel', { bubbles: true }));
      node.scrollIntoView({ block: 'center', behavior: 'instant' });
    });
    await page.waitForFunction((id) => {
      const row = document.querySelector(`[data-turn-id="${id}"]`);
      const viewport = row.closest('[data-keeps-reading-position]').getBoundingClientRect();
      const article = row.querySelector('article[aria-busy]');
      const bounds = article?.getBoundingClientRect();
      return bounds && bounds.bottom > viewport.top && bounds.top < viewport.bottom &&
        article.firstElementChild?.checkVisibility({ contentVisibilityAuto: true });
    }, turn.turn_id, { timeout: 10_000 });
    const { nodes } = await cdp.send('Accessibility.getFullAXTree');
    const text = new Set(nodes.filter((node) => !node.ignored).map((node) => node.name?.value?.trim()));
    const requests = turns.filter((turn) => text.has(turn.request)).map((turn) => turn.position);
    const answers = turns.filter((turn) => text.has(`Review ${turn.position}:`)).map((turn) => turn.position);
    assert.ok(requests.includes(turn.position), `Request ${turn.position} missing from visible AX tree`);
    assert.ok(answers.includes(turn.position), `Answer ${turn.position} missing from visible AX tree`);
    samples[turn.position] = { requests, answers };
  }
  return samples;
}

export async function checkHistory(page, cdp, transcript, turns) {
  const native_find_queries = await checkNativeFind(page, turns);
  const ax = await checkHistoryAX(page, cdp, transcript, turns);
  const scroll = await transcript.evaluate(async (root) => {
    const viewport = root.closest('[data-keeps-reading-position]');
    const maxTop = () => viewport.scrollHeight - viewport.clientHeight;
    // rAF runs before paint. Sample once the callback's frame had a chance to lay out
    // and paint; content-visibility can still report the previous frame inside rAF.
    const nextFrame = () => new Promise((done) => requestAnimationFrame(() => setTimeout(done, 0)));
    let frames = 0;
    let blankFrames = 0;
    let paintSkippedFrames = 0;
    let maxScrollError = 0;
    const bottom = maxTop();
    const rows = [...root.querySelectorAll('[data-turn-id]')].map((row) => ({
      row, height: row.getBoundingClientRect().height, article: row.querySelector('article[aria-busy]'),
    }));
    for (const step of [0.8, 3]) {
      for (const direction of [-1, 1]) {
        viewport.scrollTop = direction === -1 ? bottom : 0;
        await nextFrame();
        const stride = viewport.clientHeight * step;
        for (let offset = 0; ; offset = Math.min(offset + stride, bottom)) {
          const requested = direction === -1 ? bottom - offset : offset;
          viewport.dispatchEvent(new WheelEvent('wheel', { bubbles: true, deltaY: requested - viewport.scrollTop }));
          viewport.scrollTop = requested;
          await nextFrame();
          frames++;
          maxScrollError = Math.max(maxScrollError, Math.abs(viewport.scrollTop - requested));
          const box = viewport.getBoundingClientRect();
          const points = [0.2, 0.5, 0.8].flatMap((y) => [0.35, 0.5, 0.65].map((x) =>
            document.elementFromPoint(box.left + x * box.width, box.top + y * box.height)));
          if (points.some((point) => point?.closest('[data-history-placeholder]'))) blankFrames++;
          if (points.some((point) => {
            const child = point?.closest('article[style*="content-visibility"]')?.firstElementChild;
            return child?.checkVisibility() && !child.checkVisibility({ contentVisibilityAuto: true });
          })) paintSkippedFrames++;
          if (offset === bottom) break;
        }
      }
    }
    viewport.scrollTop = maxTop();
    await nextFrame();
    const changed = rows.filter(({ row, height }) => row.getBoundingClientRect().height !== height);
    const replaced = rows.filter(({ row, article }) => !row.isConnected || row.querySelector('article[aria-busy]') !== article);
    return {
      scroll_frames: frames, blank_frames: blankFrames, paint_skipped_frames: paintSkippedFrames,
      changed_heights: changed.length, replaced_rows: replaced.length, max_scroll_error_px: maxScrollError,
    };
  });
  assert.equal(scroll.blank_frames, 0, 'A visible transcript row must never be replaced by a placeholder');
  assert.ok(scroll.max_scroll_error_px <= 1, `History scroll drifted ${scroll.max_scroll_error_px} px`);
  assert.equal(scroll.changed_heights, 0, 'Scrolling across history must retain measured row heights');
  return { native_find_queries, ax, ...scroll };
}

// Paint-skip already has a baseline cost during fast scroll. Compare the same run shape.
export function compareHistory(baseline, candidate) {
  assert.equal(candidate.native_find_queries, baseline.native_find_queries, 'Native Find comparison needs the same queries');
  assert.deepEqual(candidate.ax, baseline.ax, 'Transcript text exposed to accessibility changed');
  assert.equal(candidate.scroll_frames, baseline.scroll_frames, 'Scroll comparison needs the same number of frames');
  assert.ok(candidate.paint_skipped_frames <= baseline.paint_skipped_frames,
    `Paint-skipped frames increased from ${baseline.paint_skipped_frames} to ${candidate.paint_skipped_frames}`);
}

export async function watchHistoryAnchor(transcript, action = 'start') {
  const result = await transcript.evaluate(async (root, action) => {
    if (action === 'stop') {
      const sample = window.bench.historyAnchor;
      cancelAnimationFrame(sample.frame);
      delete window.bench.historyAnchor;
      return { streaming_frames: sample.frames, max_anchor_drift_px: sample.drift, lost_anchor_frames: sample.lost };
    }
    const viewport = root.closest('[data-keeps-reading-position]');
    viewport.dispatchEvent(new WheelEvent('wheel', { bubbles: true, deltaY: -3 * viewport.clientHeight }));
    viewport.scrollTop -= 3 * viewport.clientHeight;
    // Let the reader position and paint-skip measurements settle before the stream.
    await new Promise((done) => setTimeout(done, 600));
    const bounds = viewport.getBoundingClientRect();
    const anchor = [...root.querySelectorAll('[data-turn-id]')].find((row) => {
      const box = row.getBoundingClientRect();
      return box.bottom > bounds.top && box.top < bounds.bottom;
    });
    if (!anchor) throw new Error('No reading anchor in viewport');
    const top = anchor.getBoundingClientRect().top;
    const sample = { drift: 0, frames: 0, frame: 0, lost: 0 };
    const next = () => {
      sample.frames++;
      if (!anchor.isConnected || anchor.hasAttribute('data-history-placeholder')) sample.lost++;
      sample.drift = Math.max(sample.drift, Math.abs(anchor.getBoundingClientRect().top - top));
      sample.frame = requestAnimationFrame(next);
    };
    window.bench.historyAnchor = sample;
    next();
  }, action);
  if (result) {
    assert.equal(result.lost_anchor_frames, 0, 'Streaming must keep the original reading anchor visible');
    assert.equal(result.max_anchor_drift_px, 0, 'The viewport must preserve its reading anchor while streaming');
  }
  return result;
}

// A fast jump to an old row must not eat the first real press. Do not use locator.click():
// it waits for stability and scrolls, giving an async thaw time to hide the failure.
export async function checkFirstHistoryPress(page, id, forkPosts, { touch = false } = {}) {
  const before = forkPosts();
  // Wait for the button to be hittable, not for React to have mounted its handlers.
  const target = await page.waitForFunction((id) => {
    const row = document.querySelector(`[data-turn-id="${CSS.escape(id)}"]`);
    const button = row?.querySelector('button[aria-label="Fork from this turn"]');
    if (!button) return null;
    const box = button.getBoundingClientRect();
    const x = box.x + box.width / 2;
    const y = box.y + box.height / 2;
    if (!button.contains(document.elementFromPoint(x, y))) return null;
    const events = [];
    for (const type of ['pointerdown', 'pointerup', 'click']) {
      document.addEventListener(type, (event) => events.push({
        type,
        trusted: event.isTrusted,
        pointer: event.pointerType,
        target: event.target.closest('button')?.getAttribute('aria-label') ?? null,
        sameButton: button.contains(event.target),
        originalConnected: button.isConnected,
      }), { capture: true, once: true });
    }
    window.bench.historyPress = events;
    return { x, y };
  }, id, { timeout: 10_000 });
  const { x, y } = await target.jsonValue();
  await target.dispose();
  if (touch) await page.touchscreen.tap(x, y);
  else await page.mouse.click(x, y);
  // Record failures too, so a detached target is distinguishable from a bad hit test.
  const deadline = Date.now() + 2_000;
  while (forkPosts() === before && Date.now() < deadline) {
    await new Promise((resolve) => setTimeout(resolve, 25));
  }
  const events = await page.evaluate(() => window.bench.historyPress);
  assert.equal(forkPosts() - before, 1, `First press must fork once: ${JSON.stringify(events)}`);
  assert.ok(events.some((event) => event.type === 'pointerdown' && event.trusted && event.pointer === (touch ? 'touch' : 'mouse') &&
    event.target === 'Fork from this turn'),
    `First press did not begin on the visible Fork button: ${JSON.stringify(events)}`);
  return { fork_posts: forkPosts() - before };
}

// Read the actual browser markup, not React's input props. React stores its
// internal fields as DOM properties; it does not serialize them in outerHTML.
export async function transcriptDOM(page, transcript, turns, capture) {
  const positions = [0, Math.floor(turns.length / 2), turns.length - 1];
  async function visit(position) {
    const row = transcript.locator(`[data-turn-id="${turns[position].turn_id}"]`);
    await row.evaluate((node) => {
      node.dispatchEvent(new WheelEvent('wheel', { bubbles: true }));
      node.scrollIntoView({ block: 'center', behavior: 'instant' });
    });
    await row.locator('article[aria-busy] > div').first().waitFor({ state: 'visible' });
    return row;
  }
  async function read(state, position) {
    // The paint-skip neighbourhood changes after its scroll settles.
    await page.waitForTimeout(700);
    const html = Buffer.from(await transcript.evaluate((node) => node.outerHTML));
    await capture(state, position, html);
    return { bytes: html.length, sha256: createHash('sha256').update(html).digest('hex') };
  }
  // All visits share a scroll position. Finish each phase in order.
  const closed = await Array.fromAsync(positions, async (position) => {
    await visit(position);
    return [position, await read('closed', position)];
  });
  await Array.fromAsync(positions, async (position) => {
    const row = await visit(position);
    await row.getByRole('button', { name: /^Expand steps/ }).click();
    await row.getByRole('button', { name: /^Collapse steps/ }).waitFor();
  });
  const expanded = await Array.fromAsync(positions, async (position) => {
    const row = await visit(position);
    await row.getByRole('button', { name: /^Collapse steps/ }).waitFor();
    return [position, await read('expanded', position)];
  });
  return { closed: Object.fromEntries(closed), expanded: Object.fromEntries(expanded) };
}
