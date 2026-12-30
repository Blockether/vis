// Keep a reading position in this frame, including across layout changes.
// Send numbers only. The surrounding panel never needs the text of the page.
(() => {
  if (parent === window) return;
  const blocks = 'p,h1,h2,h3,h4,li,blockquote,pre';
  let client, position, pending, timer, tick;
  let width = innerWidth;
  function fingerprint(node) {
    const text = node.textContent.trim().slice(0, 100);
    if (!text) return 0;
    let key = 0;
    for (const char of text) key = (Math.imul(key, 31) + char.charCodeAt(0)) | 0;
    return key;
  }
  function extent() {
    return Math.max(0, document.scrollingElement.scrollHeight - innerHeight);
  }
  function remember() {
    tick = 0;
    if (!client || pending || width !== innerWidth) return;
    const max = extent();
    const progress = max ? Math.min(1, Math.max(0, scrollY / max)) : 0;
    let key = 0, offset = 0;
    if (progress > 0 && progress < 1) {
      for (const y of [0.2, 0.35, 0.5, 0.7]) {
        const node = document.elementFromPoint(innerWidth * 0.4, innerHeight * y)?.closest(blocks);
        if (!node || !(key = fingerprint(node))) continue;
        offset = node.getBoundingClientRect().top;
        break;
      }
    }
    position = { progress, key, offset };
    parent.postMessage({ kind: 'vis.scroll', url: location.href, ...position }, client);
  }
  function schedule() {
    if (!tick) tick = requestAnimationFrame(remember);
  }
  function align() {
    if (!pending) return;
    const { progress, key, offset } = pending;
    const match = key && Array.from(document.querySelectorAll(blocks)).find(node =>
      fingerprint(node) === key && node.getClientRects().length);
    const top = match ? scrollY + match.getBoundingClientRect().top - offset : extent() * progress;
    window.scrollTo({ top, behavior: 'instant' });
  }
  const sizes = new ResizeObserver(align);
  function finish() {
    if (!pending) return;
    clearTimeout(timer);
    sizes.disconnect();
    pending = null;
    schedule();
  }
  function restore(saved, delay) {
    pending = saved;
    clearTimeout(timer);
    align();
    sizes.observe(document.documentElement);
    timer = setTimeout(finish, delay);
  }
  window.addEventListener('scroll', schedule, { passive: true });
  window.addEventListener('resize', () => {
    if (width === innerWidth) return;
    width = innerWidth;
    if (position) restore(position, 180);
  });
  for (const event of ['pointerdown', 'keydown', 'wheel', 'touchstart']) {
    window.addEventListener(event, finish, { passive: true, capture: true });
  }
  window.addEventListener('message', event => {
    if (event.source !== parent || event.data?.kind !== 'vis.scroll.init' ||
        event.data.url !== location.href || client) return;
    client = event.origin;
    const saved = event.data.position;
    if (saved && saved.progress > 0) {
      position = saved;
      restore(saved, 1800);
    } else schedule();
  });
})();
