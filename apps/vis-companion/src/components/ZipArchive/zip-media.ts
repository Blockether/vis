const TEXT_EXTENSIONS = new Set([
  'txt', 'md', 'markdown', 'csv', 'tsv', 'json', 'jsonl', 'ndjson', 'log', 'xml', 'html', 'htm',
  'css', 'js', 'mjs', 'ts', 'tsx', 'jsx', 'py', 'clj', 'cljs', 'cljc', 'edn', 'yml', 'yaml',
  'toml', 'ini', 'sh', 'sql', 'rs', 'java', 'go', 'rb', 'c', 'h', 'cpp', 'svg',
]);
const IMAGE_MEDIA: Record<string, string> = {
  png: 'image/png',
  jpg: 'image/jpeg',
  jpeg: 'image/jpeg',
  gif: 'image/gif',
  webp: 'image/webp',
  avif: 'image/avif',
};

function extensionOf(name: string): string {
  const base = name.split('/').pop() ?? '';
  const dot = base.lastIndexOf('.');
  return dot > 0 ? base.slice(dot + 1).toLowerCase() : '';
}

/** The media type of an entry, from its extension. */
export function zipEntryMediaType(name: string): string {
  const extension = extensionOf(name);
  if (IMAGE_MEDIA[extension]) return IMAGE_MEDIA[extension];
  if (extension === 'zip') return 'application/zip';
  if (extension === 'md' || extension === 'markdown') return 'text/markdown';
  if (extension === 'csv') return 'text/csv';
  if (extension === 'tsv') return 'text/tab-separated-values';
  if (TEXT_EXTENSIONS.has(extension)) return 'text/plain';
  return 'application/octet-stream';
}
