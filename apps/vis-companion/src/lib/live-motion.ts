/** Pages of these themes change in place, as in index.css: no motion of any kind. */
const STILL_THEMES = new Set(['paper', 'paper-dark', 'high-contrast-light', 'high-contrast-dark']);

/** Does this page show new transcript content in motion? */
export function wantsLiveMotion(): boolean {
  if (typeof window === 'undefined' || document.hidden) return false;
  if (STILL_THEMES.has(document.documentElement.dataset.theme ?? '')) return false;
  return !window.matchMedia?.('(prefers-reduced-motion: reduce)').matches;
}
