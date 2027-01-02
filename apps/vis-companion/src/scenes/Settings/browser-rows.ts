import type { BrowserPreferences } from '@/lib/browser-preferences';

export const engines = [
  { value: 'google', label: 'Google' },
  { value: 'duckduckgo', label: 'DuckDuckGo' },
  { value: 'bing', label: 'Bing' },
] as const satisfies readonly { value: BrowserPreferences['searchEngine']; label: string }[];

export const rows = {
  searchEngine: { label: 'Search engine', terms: engines.map(engine => engine.label).join(' ') },
  zoom: { label: 'Page zoom', terms: 'scale size magnification' },
  history: {
    label: 'Save history',
    detail: 'Keep up to 100 visits per Space on this device. Remove visits in Browser options → History.',
  },
  profile: {
    label: 'Space profiles',
    detail: 'Vis for Mac shares saved site data across tabs with the same Spaces and gateway. Sessions without a Space have separate profiles.',
    terms: 'cookies storage',
  },
  downloads: {
    label: 'Downloads',
    detail: 'Use Browser options → Downloads on Mac. On the web, your browser manages downloaded files.',
  },
  autofill: {
    label: 'Autofill',
    detail: 'On desktop, choose Browser options → Import from browser to import Safari or Chrome passwords. Use AutoFill login on HTTPS pages. AutoFill protects the tab from agent control.',
    terms: 'CSV ZIP Passwords credential exchange',
  },
};

type Row = { label: string; detail?: string; terms?: string };

export function matches(row: Row, query: string) {
  return ['Browser', row.label, row.detail, row.terms].join(' ').toLowerCase().includes(query);
}

export function browserSettingsMatch(query: string) {
  return Object.values(rows).some(row => matches(row, query));
}
