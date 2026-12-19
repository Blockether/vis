import { VISUALIZATION_SELECTION } from './visualization-selection';
import { VISUALIZATION_SETTINGS } from './visualization-settings';

// Put the policy before every byte of the fragment, even a malformed head.
// The isolated frame cannot inherit typography from the app document.
export function visualizationPage(html: string): string {
  const style = getComputedStyle(document.documentElement);
  const font = style.getPropertyValue('--visualization-font');
  return VISUALIZATION_SHELL
    .replace('var(--visualization-font)', () => font.replace(/[<>]/g, ''))
    .replace('var(--layout-visualization)', () => style.getPropertyValue('--layout-visualization').replace(/[<>]/g, '')) + html;
}

export const VISUALIZATION_SHELL = `<!doctype html>
<meta charset="utf-8">
<meta http-equiv="Content-Security-Policy" content="default-src 'none'; script-src 'unsafe-inline'; style-src 'unsafe-inline'; img-src data: blob:; base-uri 'none'; form-action 'none'">
<style>
  :root { color-scheme: light dark; font: var(--visualization-font); }
  :where(body, body *, body *::before, body *::after) { border-radius: 0px !important; }
  body { margin: 0; padding: var(--layout-visualization); display: flow-root; }
  button, input, select { font: inherit; }
  body > section[data-variant] { min-width: 0; }
  img, svg, canvas { max-width: 100%; }
  body > section[data-variant][hidden] { display: none !important; }
  body[data-vis-picking] * { cursor: crosshair !important; user-select: none !important; }
  html > :is([data-vis-picked], [data-vis-hover]) {
    position: fixed; pointer-events: none; z-index: 2147483647;
    outline: 1px solid var(--vis-pick-color); outline-offset: 1px;
    background: color-mix(in srgb, var(--vis-pick-color) 6%, transparent);
  }
  html > [data-vis-hover] { opacity: .55; }
</style>
<body><script>
  new ResizeObserver(() => {
    parent.postMessage({visualHeight: document.body.getBoundingClientRect().height}, '*');
  }).observe(document.body);
${VISUALIZATION_SELECTION}
${VISUALIZATION_SETTINGS}</script>`;
