import { VISUALIZATION_SELECTION } from './visualization-selection';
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
  body[data-vis-picking] * { cursor: crosshair !important; user-select: none !important; }
  body[data-vis-picking] [data-vis-hover] { outline: 1px dashed var(--vis-pick-color) !important; outline-offset: -1px; }
  body[data-vis-picking] [data-vis-picked] { outline: 2px solid var(--vis-pick-color) !important; outline-offset: -2px; }
</style>
<body><script>
  new ResizeObserver(() => {
    parent.postMessage({visualHeight: document.body.offsetHeight}, '*');
  }).observe(document.body);
${VISUALIZATION_SELECTION}
${VISUALIZATION_SETTINGS}</script>`;
