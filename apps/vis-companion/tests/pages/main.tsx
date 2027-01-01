// One real screen in a known state, for the browser checks in `scripts/check-*.mjs`.
// Open `tests/pages/index.html?page=RunCases&state=open`. The checks wait for `data-page-ready`.
import { createElement, type ComponentType } from 'react';
import { createRoot } from 'react-dom/client';
import { normalizeThemePref } from '@/lib/appearance';
import { followSystemTheme, paintThemePref } from '@/lib/theme';
import '@/index.css';

type Page = ComponentType<{ state: string; ready: () => void }>;

const pages: Record<string, () => Promise<Page>> = {
  CouncilReply: async () => (await import('./council-reply')).CouncilReplyPage,
  FilePanel: async () => (await import('./file-panel')).FilePanelPage,
  ModelPicker: async () => (await import('./model-picker')).ModelPickerPage,
  Overlays: async () => (await import('./overlays')).OverlaysPage,
  QueueEdit: async () => (await import('./queue-edit')).QueueEditPage,
  RunCases: async () => (await import('./run-cases')).RunCasesPage,
  SessionFooter: async () => (await import('@/scenes/Session/session-footer-harness')).SessionFooterPage,
  SessionStatus: async () => (await import('./session-status')).SessionStatusPage,
  Sessions: async () => (await import('./sessions')).SessionsPage,
  Settings: async () => (await import('./settings')).SettingsPage,
  Typography: async () => (await import('./typography')).TypographyPage,
};

const params = new URLSearchParams(location.search);
paintThemePref(normalizeThemePref(params.get('theme')));
followSystemTheme();
const name = params.get('page') ?? '';
if (!Object.hasOwn(pages, name)) throw new Error('Unknown page ' + name);
const state = params.get('state') ?? '';
const page = await pages[name]();
createRoot(document.getElementById('root')!).render(createElement(page, {
  state,
  ready: () => { document.body.dataset.pageReady = state; },
}));
