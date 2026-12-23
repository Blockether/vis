// These functions run in the page. A DOM oracle checks boxes, not compositor pixels.
export function installFrameProbe(node, { liveId, liveText, history }) {
  const row = '[data-turn-id]';
  const chunk = '[data-turn-chunk]';
  const column = node.querySelector('.transcript-column');
  const clean = (text) => text.replace(/\s+/gu, ' ').trim();
  const box = (el) => el.getBoundingClientRect();
  const view = () => box(node);
  const overlap = (a, b) => Math.min(a.bottom, b.bottom) - Math.max(a.top, b.top);
  const nums = (a, b) => [a.x - b.x, a.y - b.y, a.width, a.height].map((n) => Math.round(n * 64) / 64);
  const quietKey = () => [node.scrollTop, node.scrollHeight, node.clientHeight, node.clientWidth].join('/');
  const range = document.createRange();
  const painted = (el) => el.checkVisibility({
    contentVisibilityAuto: true, opacityProperty: true, visibilityProperty: true,
  });
  const walker = (el) => document.createTreeWalker(el, NodeFilter.SHOW_TEXT);
  const counts = {};
  const defects = {};
  let phase = 'open';
  let anchor;
  let raf;
  let liveFrames = 0, lastReply = 0;
  const recentScrollTops = [];
  let version = 0;
  const mutations = new MutationObserver(() => version++);
  mutations.observe(node, { subtree: true, childList: true, attributes: true, characterData: true });

  function visible(viewport) {
    const items = [...column.children];
    const chunks = items.filter((el) => el.matches(chunk) && overlap(box(el), viewport) > 2);
    const rows = [...chunks.flatMap((el) => [...el.children].filter((item) => item.matches(row))),
      ...items.filter((el) => el.matches(row))]
      .filter((el) => painted(el) && overlap(box(el), viewport) > 0);
    return { chunks, rows };
  }

  function* textBoxes(el) {
    const text = walker(el);
    for (let part = text.nextNode(); part; part = text.nextNode()) {
      if (!clean(part.data) || !painted(part.parentElement)) continue;
      range.selectNodeContents(part);
      const rects = [...range.getClientRects()].filter((r) => r.width > 0 && r.height > 0);
      if (rects.length) yield [clean(part.data), rects];
    }
  }

  function hasText(el, viewport) {
    for (const [, rects] of textBoxes(el)) {
      if (rects.some((r) => overlap(r, viewport) > 0)) return true;
    }
    return false;
  }

  function report(kind, details) {
    const key = `${phase}: ${kind}`;
    defects[key] ??= { frames: 0, first: details };
    defects[key].frames++;
  }

  function sample() {
    counts[phase] = (counts[phase] ?? 0) + 1;
    const viewport = view();
    recentScrollTops.push(node.scrollTop);
    if (recentScrollTops.length > 6) recentScrollTops.shift();
    const { chunks, rows } = visible(viewport);
    const empty = chunks.find((el) => !rows.some((item) => el.contains(item)));
    if (empty) report('blank chunk', { firstTurn: empty.dataset.firstTurn, top: node.scrollTop,
      mounted: !empty.hasAttribute('data-empty-turn-chunk'), rows: empty.children.length,
      rect: nums(box(empty), viewport), recentScrollTops: [...recentScrollTops] });
    if (!rows.length) report('no visible turns', { top: node.scrollTop });
    const blank = rows.find((el) => overlap(box(el), viewport) > 48 &&
      !hasText(el, viewport));
    if (blank) report('visible row has no text boxes', { id: blank.dataset.turnId, top: node.scrollTop });
    let previous;
    for (const el of rows) {
      const id = el.dataset.turnId;
      if (id === liveId) continue;
      const expected = history[id];
      const position = expected?.position;
      if (previous != null && previous + 1 !== position) report('noncontiguous rows', { id, previous });
      previous = position;
      const actual = clean(el.textContent);
      if (!expected || !actual.includes(expected.request) || (expected.prose && !actual.includes(expected.prose))) {
        report('wrong stored text', { id });
        break;
      }
    }
    if (phase === 'following stream') {
      const live = rows.find((el) => el.dataset.turnId === liveId);
      if (live) {
        liveFrames++;
        const reply = clean(live.querySelectorAll('[data-transcript-message]')[1]?.querySelector('p')?.textContent ?? '');
        if (reply.length < lastReply || (reply && !(liveText + ' ').startsWith(reply + ' '))) {
          report('live reply lost or reordered text', { length: reply.length, previousLength: lastReply });
        }
        lastReply = reply.length;
      }
    }
    if (anchor) {
      const current = box(anchor.el).top - viewport.top;
      const drift = anchor.el.isConnected ? current - anchor.offset : null;
      if (drift === null || Math.abs(drift) > 1) report('reading line moved', { id: anchor.id, drift });
    }
  }

  // Sample what this refresh paints. A posted message is too late: a timer can commit, or
  // WebKit can move the scroller, after the paint and before the message. A resize observer
  // made after those of the app runs after their corrections, in the same refresh.
  const ticker = document.createElement('div');
  ticker.style.cssText = 'position:fixed;visibility:hidden;contain:strict;height:1px';
  document.body.append(ticker);
  let tick = 0;
  const sampler = new ResizeObserver(sample);
  sampler.observe(ticker);
  const schedule = () => {
    tick = tick % 2 + 1;
    ticker.style.width = `${tick}px`;
    raf = requestAnimationFrame(schedule);
  };
  window.frameProbe = {
    phase(name, park = false) {
      phase = name;
      anchor = undefined;
      if (!park) return;
      const viewport = view();
      const y = (viewport.top + viewport.bottom) / 2;
      const el = visible(viewport).rows.find((item) => box(item).top <= y && box(item).bottom > y);
      if (!el) throw new Error('No reading row at the viewport midpoint');
      // Track the actual reading line rather than the top of a long prose row.
      const text = walker(el);
      let line = el;
      for (let part = text.nextNode(); part; part = text.nextNode()) {
        range.selectNodeContents(part);
        if ([...range.getClientRects()].some((r) => r.top <= y && r.bottom > y)) {
          line = part.parentElement;
          break;
        }
      }
      anchor = { el: line, id: el.dataset.turnId, offset: box(line).top - viewport.top };
    },
    async settle(minQuietMs) {
      await document.fonts.ready;
      async function* frames() {
        for (let i = 0; i < 180; i++) yield new Promise(requestAnimationFrame);
      }
      const stamp = () => `${version}/${quietKey()}`;
      let last = stamp(), stable = 0, since = performance.now();
      for await (const now of frames()) {
        const current = stamp();
        if (current === last) stable++;
        else {
          stable = 0;
          since = performance.now();
        }
        if (stable >= 4 && now - since >= minQuietMs) return;
        last = current;
      }
      throw new Error(`Transcript never settled: ${last}`);
    },
    capture() {
      const viewport = view();
      return {
        viewport: [node.clientWidth, node.clientHeight],
        rows: visible(viewport).rows.map((el) => ({
          id: el.dataset.turnId, box: nums(box(el), viewport),
          text: [...textBoxes(el)].flatMap(([text, rects]) => {
            const shown = rects.filter((r) => overlap(r, viewport) > 0);
            return shown.length ? [[text, shown.map((r) => nums(r, viewport))]] : [];
          }),
        })),
        expanded: visible(viewport).rows.flatMap((el) =>
          [...el.querySelectorAll('[aria-expanded="true"]')].map((item) => clean(item.textContent))),
      };
    },
    stop() {
      cancelAnimationFrame(raf);
      sampler.disconnect();
      ticker.remove();
      mutations.disconnect();
      return { counts, liveFrames, defects };
    },
  };
  raf = requestAnimationFrame(schedule);
}
