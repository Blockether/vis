import type { BrowserPreferences } from '../../lib/browser-preferences';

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
  agentControl: {
    label: 'Agent control option',
    detail: 'Show “Allow agent control” in Page tools. You grant permission separately in each session.',
  },
  profile: {
    label: 'Tab profiles',
    detail: 'Each tab in Vis for Mac has its own profile. To remove site data, choose Browser options → Clear browsing data.',
    terms: 'cookies storage',
  },
  downloads: {
    label: 'Downloads',
    detail: 'Use Browser options → Downloads on Mac. On the web, your browser manages downloaded files.',
  },
  autofill: {
    label: 'Autofill',
    detail: 'Your system can suggest saved logins on supported sites. See Browser options → Passwords and autofill.',
  },
};

type Row = { label: string; detail?: string; terms?: string };

export function matches(row: Row, query: string) {
  return ['Browser', row.label, row.detail, row.terms].join(' ').toLowerCase().includes(query);
}

export function browserSettingsMatch(query: string) {
  return Object.values(rows).some(row => matches(row, query));
}
