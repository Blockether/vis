// Keep the same element in view as text wraps. Never copy form values out of the page.
(() => {
  if (parent === window) return;
  let width = innerWidth;
  let position, timer, tick;
  // A fixed desktop column can extend beyond the left edge, where even
  // horizontal scrolling cannot reach it. Leave fluid layouts at native size.
  let fitted = '';
  function fitColumn() {
    const root = document.documentElement;
    if (fitted && root.style.zoom === fitted) root.style.removeProperty('zoom');
    fitted = '';
    if (root.style.zoom || getComputedStyle(root).zoom !== '1' || scrollX) return;
    const available = root.clientWidth;
    if (!available || root.scrollWidth <= available) return;
    const column = document.querySelector('main, [role="main"], article');
    const rect = column?.getBoundingClientRect();
    if (!rect || rect.left >= -1 || rect.width <= available || rect.right <= 0) return;
    root.style.zoom = String(available / rect.width);
    fitted = root.style.zoom;
  }
  const extent = () => Math.max(0, document.scrollingElement.scrollHeight - innerHeight);

  function remember() {
    tick = 0;
    if (timer || width !== innerWidth || !document.scrollingElement) return;
    const max = extent();
    const progress = max ? Math.min(1, Math.max(0, scrollY / max)) : 0;
    let node;
    if (progress > 0 && progress < 1) {
      const field = document.activeElement;
      if (field?.matches('input,textarea,select,[contenteditable]')) {
        const rect = field.getBoundingClientRect();
        if (rect.bottom > 0 && rect.top < innerHeight) node = field;
      }
      for (const y of [0.2, 0.35, 0.5, 0.7]) {
        if (node) break;
        node = document.elementFromPoint(innerWidth * 0.4, innerHeight * y)?.closest('p,h1,h2,h3,h4,li,blockquote,pre');
      }
    }
    position = { progress, node, offset: node?.getBoundingClientRect().top };
  }
  function schedule() {
    if (!tick) tick = requestAnimationFrame(remember);
  }
  function align() {
    if (!position || !timer) return;
    const { progress, node, offset } = position;
    const top = node?.isConnected && node.getClientRects().length
      ? scrollY + node.getBoundingClientRect().top - offset : extent() * progress;
    window.scrollTo({ top, behavior: 'instant' });
  }
  const sizes = new ResizeObserver(align);
  function finish() {
    clearTimeout(timer);
    timer = 0;
    sizes.disconnect();
    schedule();
  }
  window.addEventListener('scroll', schedule, { passive: true });
  window.addEventListener('focusin', schedule);
  window.addEventListener('resize', () => {
    if (width === innerWidth) return;
    width = innerWidth;
    fitColumn();
    if (!position) return;
    clearTimeout(timer);
    timer = setTimeout(finish, 180);
    align();
    sizes.observe(document.documentElement);
  });
  for (const event of ['pointerdown', 'keydown', 'wheel', 'touchstart']) {
    window.addEventListener(event, finish, { passive: true, capture: true });
  }
  schedule();
})();
