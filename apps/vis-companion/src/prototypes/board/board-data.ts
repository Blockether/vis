import type { WireApp } from '../../dev/story-apps';
import type { BoardColumn, BoardEpic, BoardIssue, BoardPerson } from '../../lib/board';
import app from './board-app.json';

/**
 * The picture that the Board extension sends today. `packages/vis-board` made it
 * from two sample projects, so the prototype and the product show the same data.
 */
export const BOARD_APP = app as unknown as WireApp;

type WireBoard = { columns: BoardColumn[]; people: BoardPerson[]; epics: BoardEpic[]; issues: BoardIssue[] };
const board = BOARD_APP.nodes.find((node) => node.type === 'board') as unknown as WireBoard;

export const { columns, people, epics, issues } = board;

/** The projects of the sample, with the key prefix of their issues. */
export const projects = [
  { id: 'vis', name: 'vis', prefix: 'VIS-' },
  { id: 'vis-companion', name: 'vis-companion', prefix: 'VISC-' },
];

export const labels = [...new Set(issues.flatMap((issue) => issue.labels ?? []))].sort();
