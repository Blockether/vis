import { normalizeThemePref } from '../lib/appearance';

export function referenceTheme() {
  let pref = new URLSearchParams(location.search).get('theme');
  try { pref ??= sessionStorage.getItem('vis.reference.theme'); } catch { /* Storage is optional. */ }
  return normalizeThemePref(pref);
}
