import type { ComponentType } from 'react';

/** One scene: a real component in a named state. It calls `ready` once it is drawn. */
export type SceneView = ComponentType<{ state: string; ready: () => void }>;
/**
 * A scene loads its module only when it is shown, so a page compiles one scene, not all.
 * Add a scene here with the same `load` form.
 */
export type Scene = { states: readonly string[]; load: () => Promise<SceneView> };
export const SCENES: Record<string, Scene> = {
  Comment: {
    states: ['visualization', 'review', 'file', 'phones'],
    load: async () => (await import('./comment')).CommentScene,
  },
  Composer: {
    states: ['empty', 'prose', 'markdown', 'chips'],
    load: async () => (await import('./composer')).ComposerScene,
  },
  FilePanel: {
    states: ['code', 'preview', 'links'],
    load: async () => (await import('./file-panel')).FilePanelScene,
  },
  ImageViewer: {
    states: ['gallery', 'edit'],
    load: async () => (await import('./image-viewer')).ImageViewerScene,
  },
  LiveForm: {
    states: ['form', 'change', 'submit', 'long'],
    load: async () => (await import('./live-form')).LiveFormScene,
  },
  LiveVoice: {
    states: ['failed', 'connecting', 'downloading'],
    load: async () => (await import('./live-voice')).LiveVoiceScene,
  },
  ModelPicker: {
    states: ['quick', 'balanced', 'deep', 'exact', 'first', 'strong'],
    load: async () => (await import('./model-picker')).ModelPickerScene,
  },
  Overlays: {
    states: ['controls'],
    load: async () => (await import('./overlays')).OverlaysScene,
  },
  Recording: {
    states: ['card'],
    load: async () => (await import('./recording')).RecordingScene,
  },
  SessionsLive: {
    states: ['menu', 'select', 'actions', 'shift'],
    load: async () => (await import('./sessions-live')).SessionsLiveScene,
  },
  SessionsPolish: {
    states: ['now', 'polish', 'gap', 'band', 'next', 'chip', 'real', 'rowsA', 'rowsB', 'line', 'tight', 'rail', 'plain', 'ink', 'mark'],
    load: async () => (await import('./sessions-polish')).SessionsPolishScene,
  },
  SessionStatus: {
    states: ['rows'],
    load: async () => (await import('./session-status')).SessionStatusScene,
  },
  SessionFooter: {
    states: ['all', 'expanded', 'queued', 'team', 'running', 'sidebar', 'download', 'download-dictation', 'download-both', 'download-open', 'download-failed'],
    load: async () => (await import('./session-footer')).SessionFooterScene,
  },
  QueueEdit: {
    states: ['message', 'paste'],
    load: async () => (await import('./queue-edit')).QueueEditScene,
  },
  PasteChip: {
    states: ['closed', 'open'],
    load: async () => (await import('./paste-chip')).PasteChipScene,
  },
  SessionArchived: {
    states: ['bar', 'bar-error', 'busy'],
    load: async () => (await import('./session-archived')).SessionArchivedScene,
  },
  CouncilReply: {
    states: ['running', 'completed', 'failed', 'hover', 'open'],
    load: async () => (await import('./council-reply')).CouncilReplyScene,
  },
  Settings: {
    states: ['navigation', 'application'],
    load: async () => (await import('./settings')).SettingsScene,
  },
  Tasks: {
    states: ['list', 'output', 'stopping'],
    load: async () => (await import('./tasks')).TasksScene,
  },
  Typography: {
    states: ['controls', 'embedded'],
    load: async () => (await import('./typography')).TypographyScene,
  },
  TeamIdeas: {
    states: ['all'],
    load: async () => (await import('./team-ideas')).TeamIdeasScene,
  },
  TeamBlock: {
    states: ['closed', 'open', 'timeline', 'mix'],
    load: async () => (await import('./team-block')).TeamBlockScene,
  },
  RunCases: {
    states: ['closed', 'open', 'expanded', 'live', 'messages', 'visualization', 'failed'],
    load: async () => (await import('./run-cases')).RunCasesScene,
  },
};
