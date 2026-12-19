const textDownloads = [
  { value: 'geist', label: 'Geist', version: '5.3.1', weight: '100 900' },
  { value: 'source-sans-3', label: 'Source Sans 3', version: '5.3.2', weight: '200 900' },
];
const codeDownloads = [
  { value: 'source-code-pro', label: 'Source Code Pro', version: '5.3.2', weight: '200 900' },
  { value: 'roboto-mono', label: 'Roboto Mono', version: '5.3.1', weight: '100 700' },
];

const mono = [
  { value: 'jetbrains', label: 'JetBrains Mono' },
  { value: 'mono', label: 'System Mono' },
];

export const TEXT_FONTS = [
  { value: 'inter', label: 'Inter' },
  { value: 'system', label: 'System' },
  ...textDownloads,
  { value: 'serif', label: 'Serif' },
  ...mono,
];
export const CODE_FONTS = [...mono, ...codeDownloads];

const downloads = [...textDownloads, ...codeDownloads];
const loads = new Map<string, Promise<void>>();

export function loadFont(id: string) {
  const font = downloads.find((item) => item.value === id);
  if (!font) return;
  const existing = loads.get(id);
  if (existing) return existing;
  const base = `https://cdn.jsdelivr.net/npm/@fontsource-variable/${id}@${font.version}/files/${id}`;
  const load = Promise.all(['normal', 'italic'].flatMap((style) =>
    ['latin', 'latin-ext'].map(async (subset) => {
      const url = `${base}-${subset}-wght-${style}.woff2`;
      return new FontFace(font.label, `url("${url}")`, { style, weight: font.weight }).load();
    }),
  )).then((faces) => {
    for (const face of faces) document.fonts.add(face);
  }).catch(() => {
    loads.delete(id);
    throw new Error(`Could not download ${font.label}. Check your connection and try again.`);
  });
  loads.set(id, load);
  return load;
}
