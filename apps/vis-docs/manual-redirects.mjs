// Keep the fragment from the old URL. Markdown bookmarks stay in Markdown.
export function manualRedirects(aliases = {}) {
  return Object.entries(aliases)
    .sort()
    .flatMap(([alias, slug]) =>
      ['', '.html', '.md'].map(
        (ext) => `/${alias}${ext} /${slug}${ext === '.md' ? '.md' : '.html'} 301\n`,
      ),
    )
    .join('');
}
