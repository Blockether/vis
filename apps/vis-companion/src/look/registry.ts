import { createElement, type ReactNode } from 'react';
import { RunCasesScene } from './run-cases';

export type Scene = { states: readonly string[]; render: (state: string, ready: () => void) => ReactNode };
export const SCENES: Record<string, Scene> = {
  RunCases: {
    states: ['closed', 'open', 'live'],
    render: (state, ready) => createElement(RunCasesScene, { state, ready }),
  },
};
