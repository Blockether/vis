export function manualHref(page: string) {
  if (location.protocol === 'file:') return 'https://vis.blockether.com/' + page;
  return (document.documentElement.dataset.reference ? '/' : '/docs/') + page;
}

// The dev app and reference pages share a socket. Only refresh the affected page.
import.meta.hot?.on('vis:reference', (section: string) => {
  if (location.pathname.startsWith('/' + section + '/')) location.reload();
});
