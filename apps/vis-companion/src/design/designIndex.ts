/** `SearchInput` is `search-input` in links. */
export const role = (name: string) => name.replace(/(?<=[a-z])(?=[A-Z])/g, '-').toLowerCase();

export const foundations = {
  palette: { id: 'palette', title: 'Colours' },
  typography: { id: 'typography', title: 'Typography' },
  spacing: { id: 'spacing', title: 'Spacing' },
  layout: { id: 'layout', title: 'Layout' },
  iconSizes: { id: 'icon-sizes', title: 'Icon sizes' },
  variables: { id: 'variables', title: 'All variables' },
};

// Vite folds Object.keys to file names. No example modules run on the other pages.
export function designEntries() {
  const examples = Object.keys(import.meta.glob('../components/*/*.example.tsx'));
  return [
    ...Object.values(foundations),
    ...examples.map(path => {
      const title = path.split('/')[2];
      return { id: role(title), title };
    }),
  ].map(({ id, title }) => ({ id, label: title, group: 'Design System', keywords: (title + ' ' + id).toLowerCase() }));
}
