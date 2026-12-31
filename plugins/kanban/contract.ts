// Generated from contract.json by sdk/build.mjs. Do not edit.
export type KanbanColumn = "todo" | "doing" | "done";
export type KanbanId = string;
export type KanbanTitle = string;
export type KanbanCard = { id: KanbanId; title: KanbanTitle; column: KanbanColumn; };
export type KanbanBoard = { revision: number; cards: Array<KanbanCard>; };
export type KanbanAction = { kind: "add"; title: KanbanTitle; } | { kind: "move"; id: KanbanId; column: KanbanColumn; } | { kind: "edit"; id: KanbanId; title: KanbanTitle; } | { kind: "delete"; id: KanbanId; };
export type KanbanRequest = { kind: "read"; } | KanbanAction;
export type KanbanInvocation = { id: "kanban"; sid?: string; state: KanbanBoard | null; request: KanbanRequest; };

export const manifest = {
  "id": "kanban",
  "title": "Kanban",
  "description": "Organize tasks on a shared board. Move cards from To do to In progress and Done.",
  "version": "1.0.0",
  "icon": "kanban",
  "surfaces": [
    "sidebar",
    "fullscreen"
  ],
  "actions": [
    {
      "kind": "read",
      "params": [],
      "description": "Read the current Kanban board with card ids and revision."
    },
    {
      "kind": "add",
      "params": [
        "title"
      ],
      "description": "Add a new task to To do."
    },
    {
      "kind": "move",
      "params": [
        "id",
        "column"
      ],
      "description": "Move a card by id to todo, doing or done."
    },
    {
      "kind": "edit",
      "params": [
        "id",
        "title"
      ],
      "description": "Rename a card by id."
    },
    {
      "kind": "delete",
      "params": [
        "id"
      ],
      "description": "Delete one card by id."
    }
  ]
} as const;
export const columns = ["todo","doing","done"] as const;
export const maxIdLength = 64;
export const maxTitleLength = 200;
export const maxCards = 500;

export interface KanbanViewProps {
  state: KanbanBoard;
  dispatch(action: KanbanAction): Promise<void>;
  busy: boolean;
}

export function isColumn(value: unknown): value is KanbanColumn {
  return (value === "todo" || value === "doing" || value === "done");
}

export function isId(value: unknown): value is KanbanId {
  return typeof value === 'string' && [...value].length >= 1 && [...value].length <= 64 && /^[a-zA-Z0-9_-]+$/u.test(value);
}

export function isTitle(value: unknown): value is KanbanTitle {
  return typeof value === 'string' && [...value].length >= 1 && [...value].length <= 200 && /\S/u.test(value);
}

export function isCard(value: unknown): value is KanbanCard {
  return typeof value === 'object' && value !== null && !Array.isArray(value) &&
    Object.keys(value).length === 3 &&
    'id' in value && isId(value.id) &&
    'title' in value && isTitle(value.title) &&
    'column' in value && isColumn(value.column);
}

export function isBoard(value: unknown): value is KanbanBoard {
  return typeof value === 'object' && value !== null && !Array.isArray(value) &&
    Object.keys(value).length === 2 &&
    'revision' in value && typeof value.revision === 'number' && Number.isSafeInteger(value.revision) && value.revision >= 0 && value.revision <= 9007199254740991 &&
    'cards' in value && Array.isArray(value.cards) && value.cards.length <= 500 && value.cards.every(item => isCard(item));
}

export function isAction(value: unknown): value is KanbanAction {
  return [typeof value === 'object' && value !== null && !Array.isArray(value) &&
    Object.keys(value).length === 2 &&
    'kind' in value && value.kind === "add" &&
    'title' in value && isTitle(value.title),
    typeof value === 'object' && value !== null && !Array.isArray(value) &&
    Object.keys(value).length === 3 &&
    'kind' in value && value.kind === "move" &&
    'id' in value && isId(value.id) &&
    'column' in value && isColumn(value.column),
    typeof value === 'object' && value !== null && !Array.isArray(value) &&
    Object.keys(value).length === 3 &&
    'kind' in value && value.kind === "edit" &&
    'id' in value && isId(value.id) &&
    'title' in value && isTitle(value.title),
    typeof value === 'object' && value !== null && !Array.isArray(value) &&
    Object.keys(value).length === 2 &&
    'kind' in value && value.kind === "delete" &&
    'id' in value && isId(value.id)].filter(Boolean).length === 1;
}

export function isRequest(value: unknown): value is KanbanRequest {
  return [typeof value === 'object' && value !== null && !Array.isArray(value) &&
    Object.keys(value).length === 1 &&
    'kind' in value && value.kind === "read",
    isAction(value)].filter(Boolean).length === 1;
}

export function isInvocation(value: unknown): value is KanbanInvocation {
  return typeof value === 'object' && value !== null && !Array.isArray(value) &&
    Object.keys(value).length === 3 + Number('sid' in value) &&
    'id' in value && value.id === "kanban" &&
    (!('sid' in value) || typeof value.sid === 'string' && [...value.sid].length >= 1 && [...value.sid].length <= 128) &&
    'state' in value && (isBoard(value.state) || value.state === null) &&
    'request' in value && isRequest(value.request);
}
