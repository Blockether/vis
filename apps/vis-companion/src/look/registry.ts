import { createElement, type ReactNode } from 'react';
import { FilePanelScene } from './file-panel';
import { ImageViewerScene } from './image-viewer';
import { RunCasesScene } from './run-cases';
import { SessionsLiveScene } from './sessions-live';

export type Scene = { states: readonly string[]; render: (state: string, ready: () => void) => ReactNode };
export const SCENES: Record<string, Scene> = {
  FilePanel: {
    states: ['code', 'preview', 'links'],
    render: (state, ready) => createElement(FilePanelScene, { state, ready }),
  },
  ImageViewer: {
    states: ['gallery', 'edit'],
    render: (state, ready) => createElement(ImageViewerScene, { state, ready }),
  },
  SessionsLive: {
    states: ['menu', 'select', 'actions', 'shift'],
    render: (state, ready) => createElement(SessionsLiveScene, { state, ready }),
  },
  RunCases: {
    states: ['closed', 'open', 'live'],
    render: (state, ready) => createElement(RunCasesScene, { state, ready }),
  },
};
