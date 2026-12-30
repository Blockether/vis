import type { ComponentType } from 'react';

/** One scene: a real component in a named state. It calls `ready` once it is drawn. */
export type SceneView = ComponentType<{ state: string; ready: () => void }>;
/**
 * A scene loads its module only when it is shown, so a page compiles one scene, not all.
 * Add a scene here with the same `load` form.
 */
export type Scene = { states: readonly string[]; load: () => Promise<SceneView> };
export const SCENES: Record<string, Scene> = {
  ImageViewer: {
    states: ['gallery', 'edit'],
    load: async () => (await import('./image-viewer')).ImageViewerScene,
  },
  ModelPicker: {
    states: ['quick', 'balanced', 'deep', 'exact', 'first', 'strong'],
    load: async () => (await import('./model-picker')).ModelPickerScene,
  },
  SessionArchived: {
    states: ['bar', 'bar-error', 'busy'],
    load: async () => (await import('./session-archived')).SessionArchivedScene,
  },
  SessionFooter: {
    states: ['all', 'expanded', 'queued', 'team', 'running', 'sidebar', 'download', 'download-dictation', 'download-both', 'download-open', 'download-failed'],
    load: async () => (await import('./session-footer')).SessionFooterScene,
  },
  Sessions: {
    states: ['list', 'menu', 'select', 'actions'],
    load: async () => (await import('./sessions')).SessionsScene,
  },
  Settings: {
    states: ['navigation', 'application'],
    load: async () => (await import('./settings')).SettingsScene,
  },
  Tasks: {
    states: ['list', 'output', 'stopping'],
    load: async () => (await import('./tasks')).TasksScene,
  },
};
