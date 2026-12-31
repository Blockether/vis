import { createElement } from 'react';
import { createRoot } from 'react-dom/client';
import { normalizeThemePref } from '@/lib/storage';
import { followSystemTheme, paintThemePref } from '@/lib/theme';
import { DesignLayout, type ReferencePage } from './DesignLayout';
import '../index.css';

export function renderer() {
  let saved: string | null = null;
  try { saved = sessionStorage.getItem('vis.reference.theme'); } catch { /* Storage is optional. */ }
  const theme = normalizeThemePref(new URLSearchParams(location.search).get('theme') ?? saved);
  paintThemePref(theme);
  followSystemTheme();
  let mount = document.getElementById('root');
  if (!mount) {
    mount = document.createElement('div');
    mount.id = 'root';
    document.body.replaceChildren(mount);
    const style = document.querySelector<HTMLLinkElement>('link[data-reference-style]');
    if (style) style.media = 'all';
    const original = document.querySelector<HTMLLinkElement>('link[href="assets/theme.css"]');
    if (original) original.disabled = true;
  }
  const root = createRoot(mount);
  return (page: ReferencePage) => root.render(createElement(DesignLayout, { page, initial: theme }));
}
