import { createElement } from 'react';
import { createRoot, hydrateRoot, type Root } from 'react-dom/client';
import { referenceTheme } from './referenceTheme';
import { followSystemTheme, paintThemePref } from '@/lib/theme';
import { DesignLayout, type ReferencePage } from './DesignLayout';
import '../index.css';

export function renderer() {
  const theme = referenceTheme();
  paintThemePref(theme);
  followSystemTheme();
  const mount = document.getElementById('root')!;
  let root: Root | undefined;
  return (page: ReferencePage) => {
    const layout = createElement(DesignLayout, { page, initial: theme });
    if (!root && mount.hasAttribute('data-prerendered')) {
      root = hydrateRoot(mount, layout);
    } else {
      root ??= createRoot(mount);
      root.render(layout);
    }
  };
}
