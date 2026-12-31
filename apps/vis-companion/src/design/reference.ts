export function manualHref(page: string) {
  if (location.protocol === 'file:') return 'https://vis.blockether.com/' + page;
  return (document.documentElement.dataset.reference ? '/' : '/docs/') + page;
}
