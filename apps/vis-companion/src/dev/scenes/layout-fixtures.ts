import type { Scene } from './registry';

// Layout checks can isolate controls without publishing artificial screens.
export const fixtures: Record<string, Scene> = {
  FilePanel: {
    states: ['code', 'preview', 'links'],
    load: async () => (await import('./file-panel')).FilePanelScene,
  },
  Overlays: {
    states: ['controls'],
    load: async () => (await import('./overlays')).OverlaysScene,
  },
  SessionStatus: {
    states: ['rows'],
    load: async () => (await import('./session-status')).SessionStatusScene,
  },
  QueueEdit: {
    states: ['message', 'paste'],
    load: async () => (await import('./queue-edit')).QueueEditScene,
  },
  CouncilReply: {
    states: ['running', 'completed', 'failed', 'hover', 'open'],
    load: async () => (await import('./council-reply')).CouncilReplyScene,
  },
  Typography: {
    states: ['controls', 'embedded'],
    load: async () => (await import('./typography')).TypographyScene,
  },
  RunCases: {
    states: ['closed', 'open', 'expanded', 'live', 'messages', 'visualization', 'failed'],
    load: async () => (await import('./run-cases')).RunCasesScene,
  },
};
