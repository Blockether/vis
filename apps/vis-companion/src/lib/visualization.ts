// Put the policy before every byte of the fragment, even a malformed head.
export const VISUALIZATION_SHELL = `<!doctype html>
<meta charset="utf-8">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'unsafe-inline'; style-src 'unsafe-inline'; img-src data: blob:; base-uri 'none'; form-action 'none'">
<style>
  :root { color-scheme: light dark; font: 14px/1.5 system-ui; }
  body { margin: 0; padding: 12px; display: flow-root; }
  button, input, select { font: inherit; }
  img, svg, canvas { max-width: 100%; }
  body:has(> section[data-variant] ~ section[data-variant]) {
    background-image: radial-gradient(color-mix(in srgb, CanvasText 16%, transparent) 1px, transparent 1px);
    background-size: 16px 16px;
  }
  body > section[data-variant][hidden] { display: none !important; }
  .vis-picker {
    display: flex; align-items: center; max-width: 100%; width: fit-content;
    margin: 16px auto 0; border-radius: 32px; background: Canvas; color: CanvasText;
    box-shadow: 0 0 0 1px color-mix(in srgb, CanvasText 18%, transparent);
    font: 13px system-ui; overflow: hidden;
  }
  .vis-picker :is(select,button) {
    background: transparent; color: inherit; border: 0; cursor: pointer;
    min-width: 0; height: 34px; outline-offset: -3px;
  }
  .vis-picker button { flex: 0 0 36px; font-size: 20px; }
  .vis-picker button:hover { background: color-mix(in srgb, CanvasText 9%, transparent); }
  .vis-picker output { white-space: nowrap; opacity: .7; margin-right: 6px; }
  @media (pointer: coarse) {
    .vis-picker :is(select,button) { height: 44px; }
    .vis-picker button { flex-basis: 44px; }
  }
</style>
<body><script>
  new ResizeObserver(() => {
    parent.postMessage({visualHeight: document.body.offsetHeight}, '*');
  }).observe(document.body);
  document.addEventListener('DOMContentLoaded', () => {
    const variants = document.querySelectorAll('body > section[data-variant]');
    if (variants.length < 2) return;
    const bar = document.createElement('nav');
    bar.className = 'vis-picker';
    bar.innerHTML = '<button aria-label="Previous variant">‹</button><output></output><select aria-label="Variant"></select><button aria-label="Next variant">›</button>';
    const [prev, count, menu, next] = bar.children;
    variants.forEach(section => menu.add(new Option(section.dataset.variant)));
    function show(index) {
      menu.selectedIndex = (index + variants.length) % variants.length;
      variants.forEach((section, at) => { section.hidden = at !== menu.selectedIndex; });
      count.textContent = (menu.selectedIndex + 1) + ' / ' + variants.length;
    }
    prev.onclick = () => show(menu.selectedIndex - 1);
    next.onclick = () => show(menu.selectedIndex + 1);
    menu.onchange = () => show(menu.selectedIndex);
    show(0);
    document.body.append(bar);
  });
</script>`;
