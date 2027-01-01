import { themePalette } from '../lib/appearance';
import { referenceTheme } from './referenceTheme';

// Runs in the head, before the parser can paint the standalone manual.
const html = document.documentElement;
const palette = themePalette(referenceTheme());
html.dataset.theme = palette.id;
html.style.backgroundColor = palette.chrome;
html.dataset.manualPending = '';

function reveal() {
  delete html.dataset.manualPending;
  html.style.removeProperty('background-color');
  window.removeEventListener('error', failed, true);
  window.removeEventListener('vis:manual-ready', reveal);
  window.removeEventListener('vis:manual-failed', fallback);
}
function fallback() {
  const portal = document.querySelector<HTMLLinkElement>('link[data-reference-style]');
  if (portal) portal.disabled = true;
  reveal();
}
function failed(event: Event) {
  if (event.target instanceof Element && event.target.matches('[data-reference-entry], [data-reference-style]')) fallback();
}
window.addEventListener('error', failed, true);
window.addEventListener('vis:manual-ready', reveal);
window.addEventListener('vis:manual-failed', fallback);
