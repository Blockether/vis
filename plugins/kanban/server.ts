import { defineServer } from 'vis-sdk-ts/plugin';
import { isBoard, isInvocation, maxCards, type KanbanAction, type KanbanBoard, type KanbanCard } from './contract.ts';

export function initial(): KanbanBoard {
  return {
    revision: 0,
    cards: [
      { id: 'launch', title: 'Plan the launch', column: 'todo' },
      { id: 'design', title: 'Review the design', column: 'doing' },
    ],
  };
}

/** A revision identifies both the commit and any card created by it. */
export function reduce(board: KanbanBoard, action: KanbanAction): KanbanBoard {
  const revision = board.revision + 1;
  const cards = board.cards.slice();
  if (action.kind === 'add') {
    if (cards.length >= maxCards) throw new Error('This board is full.');
    const card: KanbanCard = { id: 'task-' + revision, title: action.title.trim(), column: 'todo' };
    if (cards.some(item => item.id === card.id)) throw new Error('Duplicate card id.');
    cards.push(card);
  } else {
    const index = cards.findIndex(item => item.id === action.id);
    if (index < 0) throw new Error('This task no longer exists.');
    switch (action.kind) {
      case 'delete': cards.splice(index, 1); break;
      case 'edit': cards[index] = { ...cards[index], title: action.title.trim() }; break;
      case 'move': cards[index] = { ...cards[index], column: action.column }; break;
    }
  }
  return { revision, cards };
}

export default defineServer({
  initial, isState: isBoard, isInvocation,
  handle(board, request) {
    if (new Set(board.cards.map(card => card.id)).size !== board.cards.length) {
      throw new Error('Card ids must be unique.');
    }
    return request.kind === 'read' ? board : reduce(board, request);
  },
});
