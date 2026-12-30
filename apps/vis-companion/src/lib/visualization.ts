import { VISUALIZATION_SELECTION } from './visualization-selection';
import { VISUALIZATION_SETTINGS } from './visualization-settings';

// Put the policy before every byte of the fragment, even a malformed head.
// The isolated frame cannot inherit typography from the app document.
export function visualizationPage(html: string): string {
  const style = getComputedStyle(document.documentElement);
  const font = style.getPropertyValue('--visualization-frame-font');
  return VISUALIZATION_SHELL
    .replace('var(--visualization-frame-font)', () => font.replace(/[<>]/g, ''))
    .replace('var(--layout-visualization)', () => style.getPropertyValue('--layout-visualization').replace(/[<>]/g, '')) + html;
}

// Report the height of the tallest variant, so a switch never resizes the preview.
// Each hidden variant joins the layout for one measurement. Nothing paints in between,
// and the visible variant stays in place, so its animations and state survive.
export const VISUALIZATION_SIZE = `
(() => {
  const seen = new Map();
  let width;
  const box = () => document.body.getBoundingClientRect();
  new ResizeObserver(() => {
    const own = box();
    let tallest = own.height;
    const sections = Array.from(document.querySelectorAll('body > section[data-variant]')).slice(0, 64);
    const active = sections.find(section => !section.hidden);
    const hidden = sections.filter(section => section.hidden);
    if (active && hidden.length) {
      if (width !== own.width) seen.clear();
      width = own.width;
      seen.set(active, own.height);
      const {marginTop, marginBottom} = getComputedStyle(active);
      const outer = active.getBoundingClientRect().height + (parseFloat(marginTop) || 0) + (parseFloat(marginBottom) || 0);
      for (const section of hidden) {
        section.hidden = false;
        const height = box().height - outer;
        section.hidden = true;
        tallest = Math.max(tallest, height, seen.get(section) || 0);
      }
    }
    // Keep the same scroll range too: a scrollbar that comes and goes changes the width.
    document.documentElement.style.minHeight = hidden.length ? tallest + 'px' : '';
    parent.postMessage({visualHeight: tallest}, '*');
  }).observe(document.body);
})();
`;

export const VISUALIZATION_SHELL = `<!doctype html>
<meta charset="utf-8">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'unsafe-inline'; style-src 'unsafe-inline'; img-src data: blob:; font-src data:; base-uri 'none'; form-action 'none'">
<style>
  :root { color-scheme: light dark; font: var(--visualization-frame-font); }
  :where(body, body *, body *::before, body *::after) { border-radius: 0px !important; }
  body { margin: 0; padding: var(--layout-visualization); display: flow-root; }
  button, input, select { font: inherit; }
  body > section[data-variant] { min-width: 0; }
  img, svg, canvas { max-width: 100%; }
  body > section[data-variant][hidden] { display: none !important; }
  body[data-vis-picking] * { cursor: crosshair !important; user-select: none !important; }
  html > :is([data-vis-picked], [data-vis-hover]) {
    position: fixed; pointer-events: none; z-index: 2147483647;
    outline: 1px solid var(--pick-color); outline-offset: 1px;
    background: color-mix(in srgb, var(--pick-color) 6%, transparent);
  }
  html > [data-vis-hover] { opacity: .55; }
</style>
<body><script>
${VISUALIZATION_SIZE}
${VISUALIZATION_SELECTION}
${VISUALIZATION_SETTINGS}</script>`;
