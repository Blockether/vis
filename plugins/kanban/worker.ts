import type { KanbanBoard, KanbanRequest } from './contract.ts';
import { reduce } from './server.ts';

/** Agent tools and human actions share one ordered stream of board revisions. */
export function worker(board: KanbanBoard, request: KanbanRequest): KanbanBoard {
  if (new Set(board.cards.map(card => card.id)).size !== board.cards.length) {
    throw new Error('Card ids must be unique.');
  }
  return request.kind === 'read' ? board : reduce(board, request);
}
