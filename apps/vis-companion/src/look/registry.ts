import { createElement, type ReactNode } from 'react';
import { FilePanelScene } from './file-panel';
import { RunCasesScene } from './run-cases';

export type Scene = { states: readonly string[]; render: (state: string, ready: () => void) => ReactNode };
export const SCENES: Record<string, Scene> = {
  FilePanel: {
    states: ['code', 'links'],
    render: (state, ready) => createElement(FilePanelScene, { state, ready }),
  },
  RunCases: {
    states: ['closed', 'open', 'live'],
    render: (state, ready) => createElement(RunCasesScene, { state, ready }),
  },
};
