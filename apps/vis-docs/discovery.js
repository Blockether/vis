/** Public metadata shared by the manual and SDK reference. */
export const origin = 'https://vis.blockether.com';
const escape = (value) =>
  String(value ?? '').replace(
    /[&<>"']/g,
    (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' })[c],
  );
const json = (value) => JSON.stringify(value).replace(/</g, '\\u003c');
export function metadataHead({
  title,
  description,
  path,
  type = 'WebPage',
  markdown,
}) {
  const url = origin + path,
    image = origin + '/assets/social-preview.png';
  const meta = (name, value, property = false) =>
    `<meta data-discovery ${property ? 'property' : 'name'}="${name}" content="${escape(value)}">`;
  return (
    `<title data-discovery>${escape(title)}</title>` +
    meta('description', description) +
    meta('robots', 'index, follow, max-image-preview:large') +
    `<link data-discovery rel="canonical" href="${escape(url)}">` +
    // Distinct CUT filenames avoid cached pre-rebrand icons, including Safari's touch-icon cache.
    '<link data-discovery rel="icon" type="image/x-icon" sizes="32x32" href="/vis-cut.ico">' +
    '<link data-discovery rel="icon" type="image/png" sizes="48x48" href="/vis-cut-48.png">' +
    '<link data-discovery rel="icon" type="image/png" sizes="32x32" href="/vis-cut-32.png">' +
    '<link data-discovery rel="icon" type="image/png" sizes="16x16" href="/vis-cut-16.png">' +
    '<link data-discovery rel="apple-touch-icon" sizes="180x180" href="/vis-cut-180.png">' +
    '<link data-discovery rel="manifest" href="/vis.webmanifest">' +
    '<link data-discovery rel="sitemap" type="application/xml" href="/sitemap.xml">' +
    '<link data-discovery rel="alternate" type="text/plain" title="LLM documentation index" href="/llms.txt">' +
    (markdown
      ? `<link data-discovery rel="alternate" type="text/markdown" title="Markdown" href="${escape(markdown)}">`
      : '') +
    meta('og:type', type === 'TechArticle' ? 'article' : 'website', true) +
    meta('og:site_name', 'Vis by Blockether', true) +
    meta('og:title', title, true) +
    meta('og:description', description, true) +
    meta('og:url', url, true) +
    meta('og:image', image, true) +
    meta('og:image:alt', 'Vis logo', true) +
    meta('og:image:type', 'image/png', true) +
    meta('og:image:width', '1200', true) +
    meta('og:image:height', '630', true) +
    meta('twitter:card', 'summary_large_image') +
    meta('twitter:title', title) +
    meta('twitter:description', description) +
    meta('twitter:image', image) +
    meta('twitter:image:alt', 'Vis logo') +
    `<script data-discovery type="application/ld+json">${json({ '@context': 'https://schema.org', '@type': type, name: title, description, url, inLanguage: 'en', publisher: { '@type': 'Organization', name: 'Blockether', url: 'https://blockether.com/' }, isPartOf: { '@type': 'WebSite', name: 'Vis', url: origin + '/' } })}</script>`
  );
}
export function sitemap(paths, index = false) {
  const tag = index ? 'sitemap' : 'url';
  return (
    `<?xml version="1.0" encoding="UTF-8"?><${index ? 'sitemapindex' : 'urlset'} xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">` +
    paths.map((path) => `<${tag}><loc>${escape(origin + path)}</loc></${tag}>`).join('') +
    `</${index ? 'sitemapindex' : 'urlset'}>\n`
  );
}
