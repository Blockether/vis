// Generated from contract.json by sdk/build.mjs. Do not edit.
export type TweetsId = string;
export type TweetsText = string;
export type TweetsDraft = { id: TweetsId; version: TweetsId; text: TweetsText; };
export type TweetsState = { revision: number; drafts: Array<TweetsDraft>; };
export type TweetsAction = { kind: "add"; text: TweetsText; } | { kind: "edit"; id: TweetsId; version: TweetsId; text: TweetsText; } | { kind: "delete"; id: TweetsId; version: TweetsId; };
export type TweetsRequest = { kind: "read"; } | TweetsAction;
export type TweetsInvocation = { id: "tweets"; state: TweetsState | null; request: TweetsRequest; };

export const manifest = {
  "id": "tweets",
  "title": "Tweets",
  "description": "Write, preview and save tweet drafts. Only you can open a draft in X.",
  "version": "1.0.0",
  "icon": "notes",
  "surfaces": [
    "sidebar",
    "fullscreen"
  ],
  "actions": [
    {
      "kind": "read",
      "params": [],
      "description": "Read saved tweet drafts with their ids and versions. Unsaved text stays in the editor."
    },
    {
      "kind": "add",
      "params": [
        "text"
      ],
      "description": "Save a tweet draft. This never publishes a post."
    },
    {
      "kind": "edit",
      "params": [
        "id",
        "version",
        "text"
      ],
      "description": "Update a saved draft using its id and version from read."
    },
    {
      "kind": "delete",
      "params": [
        "id",
        "version"
      ],
      "description": "Delete one saved draft using its id and version from read."
    }
  ]
} as const;
export const maxIdLength = 16;
export const maxTextLength = 4000;
export const maxDrafts = 40;

export interface TweetsViewProps {
  state: TweetsState;
  dispatch(action: TweetsAction): Promise<void>;
  busy: boolean;
}

export function isId(value: unknown): value is TweetsId {
  return typeof value === 'string' && [...value].length <= 16 && /^[1-9][0-9]*$/u.test(value);
}

export function isText(value: unknown): value is TweetsText {
  return typeof value === 'string' && [...value].length <= 4000 && /\S/u.test(value);
}

export function isDraft(value: unknown): value is TweetsDraft {
  return typeof value === 'object' && value !== null && !Array.isArray(value) &&
    Object.keys(value).length === 3 &&
    'id' in value && isId(value.id) &&
    'version' in value && isId(value.version) &&
    'text' in value && isText(value.text);
}

export function isState(value: unknown): value is TweetsState {
  return typeof value === 'object' && value !== null && !Array.isArray(value) &&
    Object.keys(value).length === 2 &&
    'revision' in value && typeof value.revision === 'number' && Number.isSafeInteger(value.revision) && value.revision >= 0 && value.revision <= 9007199254740991 &&
    'drafts' in value && Array.isArray(value.drafts) && value.drafts.length <= 40 && value.drafts.every(item => isDraft(item));
}

export function isAction(value: unknown): value is TweetsAction {
  return [typeof value === 'object' && value !== null && !Array.isArray(value) &&
    Object.keys(value).length === 2 &&
    'kind' in value && value.kind === "add" &&
    'text' in value && isText(value.text),
    typeof value === 'object' && value !== null && !Array.isArray(value) &&
    Object.keys(value).length === 4 &&
    'kind' in value && value.kind === "edit" &&
    'id' in value && isId(value.id) &&
    'version' in value && isId(value.version) &&
    'text' in value && isText(value.text),
    typeof value === 'object' && value !== null && !Array.isArray(value) &&
    Object.keys(value).length === 3 &&
    'kind' in value && value.kind === "delete" &&
    'id' in value && isId(value.id) &&
    'version' in value && isId(value.version)].filter(Boolean).length === 1;
}

export function isRequest(value: unknown): value is TweetsRequest {
  return [typeof value === 'object' && value !== null && !Array.isArray(value) &&
    Object.keys(value).length === 1 &&
    'kind' in value && value.kind === "read",
    isAction(value)].filter(Boolean).length === 1;
}

export function isInvocation(value: unknown): value is TweetsInvocation {
  return typeof value === 'object' && value !== null && !Array.isArray(value) &&
    Object.keys(value).length === 3 &&
    'id' in value && value.id === "tweets" &&
    'state' in value && (isState(value.state) || value.state === null) &&
    'request' in value && isRequest(value.request);
}
