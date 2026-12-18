import { VISUALIZATION_SETTINGS } from './visualization-settings';

// Put the policy before every byte of the fragment, even a malformed head.
export const VISUALIZATION_SHELL = `<!doctype html>
<meta charset="utf-8">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'unsafe-inline'; style-src 'unsafe-inline'; img-src data: blob:; base-uri 'none'; form-action 'none'">
<style>
  :root { color-scheme: light dark; font: 14px/1.5 ui-monospace, monospace; }
  :where(body, body *, body *::before, body *::after) { border-radius: 0px !important; }
  body { margin: 0; padding: 8px; display: flow-root; }
  button, input, select { font: inherit; }
  body > section[data-variant] { min-width: 0; }
  img, svg, canvas { max-width: 100%; }
  body > section[data-variant][hidden] { display: none !important; }
  .vis-picker {
    display: flex; align-items: center; justify-content: center; gap: 6px;
    margin-top: 12px; border-top: 1px solid color-mix(in srgb, CanvasText 16%, transparent);
    font: 12px ui-monospace, monospace;
  }
  .vis-picker :is(select,button) {
    background: transparent; color: inherit; border: 0; cursor: pointer;
    min-width: 0; height: 34px; outline-offset: -3px;
  }
  .vis-picker button { flex: 0 0 36px; font-size: 20px; }
  .vis-picker button:hover { background: color-mix(in srgb, CanvasText 9%, transparent); }
  .vis-picker output { white-space: nowrap; opacity: .7; font-variant-numeric: tabular-nums; }
  .vis-settings { font: 13px ui-monospace, monospace; margin-top: 8px; }
  .vis-settings[hidden], .vis-settings fieldset[hidden] { display: none !important; }
  .vis-settings summary { cursor: pointer; text-align: right; padding: 8px; }
  .vis-settings fieldset { min-width: 0; border: 1px solid color-mix(in srgb, CanvasText 22%, transparent); }
  .vis-settings label { display: grid; grid-template-columns: minmax(0, 1fr) minmax(0, 1fr) auto;
    align-items: center; gap: 8px; min-height: 36px; overflow-wrap: anywhere; }
  .vis-settings :is(input, select) { min-width: 0; max-width: 100%; margin: 0; }
  .vis-settings button { margin-top: 6px; padding: 4px 10px; cursor: pointer; }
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
      document.dispatchEvent(new Event('vis-variant'));
      count.textContent = (menu.selectedIndex + 1) + ' / ' + variants.length;
    }
    prev.onclick = () => show(menu.selectedIndex - 1);
    next.onclick = () => show(menu.selectedIndex + 1);
    menu.onchange = () => show(menu.selectedIndex);
    show(0);
    document.body.append(bar);
  });
${VISUALIZATION_SETTINGS}</script>`;
