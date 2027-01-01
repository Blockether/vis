import { createElement } from 'react';
import { createRoot } from 'react-dom/client';
import { referenceTheme } from './referenceTheme';
import { followSystemTheme, paintThemePref } from '@/lib/theme';
import { DesignLayout, type ReferencePage } from './DesignLayout';
import '../index.css';

export function renderer() {
  const theme = referenceTheme();
  paintThemePref(theme);
  followSystemTheme();
  let mount = document.getElementById('root');
  if (!mount) {
    mount = document.createElement('div');
    mount.id = 'root';
    document.body.replaceChildren(mount);
    const original = document.querySelector<HTMLLinkElement>('link[href="assets/theme.css"]');
    if (original) original.disabled = true;
  }
  const root = createRoot(mount);
  return (page: ReferencePage) => root.render(createElement(DesignLayout, { page, initial: theme }));
}
