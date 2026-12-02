/**
 * The live capability of a View: a non-blocking semantic picture driven by patches.
 * Shared `view.open`, `view.patch`, and `view.close` frames carry `kind: 'live'`;
 * this module owns the closed document vocabulary and its pure materializer.
 */

import type { SseEvent } from './types';
import { isViewTone, validCodeLines, validCompareRows, validTally, type CodeLines, type CompareRow, type TallyDetail, type ViewTone } from './view-detail';
import viewSchema from '../../../../packages/vis-contract/resources/vis-contract/schema/view.json';

import type { ActivityProjection, ActivityRow } from './activity';
import {
  VIEW_CLOSE_EVENT,
  VIEW_OPEN_EVENT,
  VIEW_PATCH_EVENT,
  VIEW_SHORTCUT_LABEL_MAX,
  VIEW_SHORTCUT_NAMED_KEYS,
  VIEW_SHORTCUTS_MAX,
  APP_ICONS,
  appIconName,
  viewButtonVariant,
  viewCommandIcon,
  isViewContainerType,
  viewFlexLayout,
  viewGridLayout,
  viewKind,
} from './view';
import type { AppIconName, ViewAnchor, ViewButtonVariant, ViewCommandIcon, ViewFlexLayout, ViewGridLayout } from './view';
import { axisLabel, axisMarks } from './time-axis';
import { appSurfacesFromWire, type AppSurfaces } from './app-surfaces';
import {
  mergeSceneObjects,
  sceneColor,
  sceneMeshFromWire,
  SCENE_DEFAULTS,
  type LiveSceneMesh,
  type LiveSceneObject,
} from './scene';
import { BOARD_KINDS, BOARD_PRIORITIES, boardGroup, type BoardColumn, type BoardEpic, type BoardGroup, type BoardIssue, type BoardPerson } from './board';
import { CANVAS_MAX_ZOOM } from './canvas';
import {
  CANVAS_DEFAULT_FLOW,
  CANVAS_DEFAULT_PATTERN,
  canvasAnimation,
  canvasColor,
  canvasEdgeAnimation,
  canvasEndMark,
  canvasFill,
  canvasFlowSetting,
  canvasKind,
  canvasLine,
  canvasMediaKind,
  canvasPattern,
  canvasPictureFit,
  canvasRoute,
  canvasShape,
  canvasSize,
  canvasStartMark,
  type CanvasAnimation,
  type CanvasColor,
  type CanvasEdgeAnimation,
  type CanvasFill,
  type CanvasFlowSetting,
  type CanvasKind,
  type CanvasLine,
  type CanvasMark,
  type CanvasMediaKind,
  type CanvasPattern,
  type CanvasPictureFit,
  type CanvasRoute,
  type CanvasShape,
  type CanvasSize,
} from './canvas-vocabulary';
import {
  HUMAN_INPUT_FIELD_TYPES,
  humanInputFieldFromWire,
  type HumanInputField,
} from './human-input';

/** What a view can be MADE of (`view.spec/live-node-types`). CLOSED. */
export const LIVE_NODE_TYPES = [
  'status',
  'progress',
  'stat',
  'tally',
  'compare',
  'steps',
  'timeline',
  'badge',
  'list',
  'chart',
  'log',
  'table',
  'link',
  'paragraph',
  'heading',
  'code',
  'spinner',
  'button',
  'divider',
  'card',
  'diff',
  'thread',
  'scene',
  'canvas',
  'board',
  'image',
  'media',
] as const;

/** The inputs a live view can hold: the form's own input types. */
export const LIVE_INPUT_TYPES = HUMAN_INPUT_FIELD_TYPES;

/** How a surface COLOURS one line, row, step or stat (`live-tones`). CLOSED. */
export const LIVE_TONES = viewSchema.$defs.tone.enum as readonly ViewTone[];

/**
 * Everything a patch can do to a view (`live-ops`). CLOSED.
 *
 * Most address ONE node by id: `set-value` puts an input's value in place, the
 * value the engine answers each accepted `change` and `submit` with. `add-node`
 * and `remove-node` change the view's SHAPE. There is no seventh: protocol 7 took Activity off the Live View rail
 * and gave it to the form that produced it, so a view no longer carries a
 * projection for a patch to replace.
 */
export const LIVE_OPS = [
  'set',
  'set-value',
  'append',
  'remove',
  'clear',
  'replace',
  'add-node',
  'remove-node',
  'thread',
  'submission',
  'shortcuts',
  'agent-note',
  'log',
] as const;

/** The picture formats an `image` node carries (`picture.media_type`). CLOSED. */
export const LIVE_IMAGE_MEDIA = ['image/png', 'image/jpeg', 'image/gif', 'image/webp'] as const;

const MEDIA_FIELDS = viewSchema.$defs.media.properties;
const MEDIA_URL = viewSchema.$defs.canvas_media.properties.url;
const MEDIA_URL_PATTERN = new RegExp(MEDIA_URL.pattern);

/** How serious one app log entry is (`log_level`), least serious first. CLOSED. */
export const LIVE_LOG_LEVELS = ['debug', 'info', 'warn', 'error'] as const;

/** An app keeps at most this many log entries (`live_view.log.maxItems`). */
export const LIVE_APP_LOG_MAX = 200;

/** The longest log message and detail in code points (`log_entry`). */
export const LIVE_LOG_MESSAGE_MAX = 2000;
export const LIVE_LOG_DETAIL_MAX = 16000;

/** Where a view stands (`view.spec/placements`). CLOSED. An `attachment` is an app. */
export const LIVE_PLACEMENTS = ['inline', 'panel', 'attachment'] as const;

/** The media type of the transcript row that lists an app attachment. */
export const APP_ATTACHMENT_MEDIA = 'application/vnd.vis.app+json';

/** The delivery stages of one Send, in order (`submission_status`). CLOSED. */
export const LIVE_SUBMISSION_STATUSES = [
  'accepted',
  'delivered',
  'processing',
  'answered',
  'failed',
] as const;

/** An app holds at most this many receipts (`live_view.submissions.maxItems`). */
export const LIVE_SUBMISSIONS_MAX = 50;

/** The longest message or draft text (`message.body.maxLength`). */
export const LIVE_MESSAGE_CHARS = 20000;

/** What a link POINTS AT (`live-link-targets`). CLOSED. */
export const LIVE_LINK_TARGETS = ['attachment', 'path', 'url'] as const;

/** How a column's cells sit under their header (`live-aligns`). CLOSED. */
export const LIVE_ALIGNS = ['left', 'right'] as const;

/** The paint order a table can declare (`live-orders`). CLOSED. */
export const LIVE_ORDERS = ['insertion', 'newest-first'] as const;

/** Which way a `{by: …}` order runs (`live-sort-dirs`). CLOSED. */
export const LIVE_SORT_DIRS = ['asc', 'desc'] as const;

/** The window a log declares when the wire leaves it out; a panel keeps every line. */
export const LIVE_LOG_WINDOW = 2000;
/** A table holds this many rows. */
export const LIVE_TABLE_MAX_ROWS = 5000;

/**
 * The most characters a stop note carries (`note-chars`). The engine cuts a
 * longer one rather than refusing the stop, so the field stops growing here for
 * the same reason: a comment the human cannot see the end of would be a comment
 * the model reads differently than they wrote it.
 */
export const LIVE_NOTE_CHARS = 500;

export type LiveNodeType = (typeof LIVE_NODE_TYPES)[number];
export type LiveInputType = (typeof LIVE_INPUT_TYPES)[number];
export type LiveTone = ViewTone;
export type LivePlacement = (typeof LIVE_PLACEMENTS)[number];
export type LiveLinkTarget = (typeof LIVE_LINK_TARGETS)[number];
export type LiveAlign = (typeof LIVE_ALIGNS)[number];
export type LiveSortDir = (typeof LIVE_SORT_DIRS)[number];
export type LiveSubmissionStatus = (typeof LIVE_SUBMISSION_STATUSES)[number];
export type LiveImageMedia = (typeof LIVE_IMAGE_MEDIA)[number];
export type LiveLogLevel = (typeof LIVE_LOG_LEVELS)[number];

/** `insertion`, `newest-first`, or one DECLARED column, ties kept in insertion order. */
export type LiveOrder = (typeof LIVE_ORDERS)[number] | { by: string; dir?: LiveSortDir };

interface LiveNodeBase {
  id: string;
  is_growing?: boolean;
  /** Absent on a bare status line: the sentence is its own label. */
  label?: string;
}

/** One line that REPLACES itself — what the run is doing right now. */
export interface LiveStatusNode extends LiveNodeBase {
  type: 'status';
  text: string;
  detail?: string;
  tone: LiveTone;
}

/** A fraction, or a count with no known end (`value`, else `done` of `total`). */
export interface LiveProgressNode extends LiveNodeBase {
  type: 'progress';
  value?: number;
  done?: number;
  total?: number;
}

export interface LiveStat {
  id: string;
  label: string;
  value_text: string;
  tone: LiveTone;
}

/** A strip of counters that keep their slot as their numbers move. */
export interface LiveStatNode extends LiveNodeBase {
  type: 'stat';
  stats: LiveStat[];
}

export interface LiveStep {
  id: string;
  label: string;
  tone: LiveTone;
  detail?: string;
  value?: string | number | null;
}

/** A known list of phases, each carrying its own tone. */
export interface LiveStepsNode extends LiveNodeBase {
  type: 'steps';
  steps: LiveStep[];
}

/** One bar of a timeline. Times are epoch ms; a lane without `end` still runs. */
export interface LiveLane {
  id: string;
  label: string;
  tone: LiveTone;
  start: number;
  detail?: string;
  end?: number;
}

/** Parallel work on ONE shared time scale: each lane starts where it started. */
export interface LiveTimelineNode extends LiveNodeBase {
  type: 'timeline';
  lanes: LiveLane[];
}

export interface LiveBadge {
  id: string;
  label: string;
  tone: LiveTone;
}

/** Short labels side by side, each with its own tone. */
export interface LiveBadgeNode extends LiveNodeBase {
  type: 'badge';
  badges: LiveBadge[];
}

export interface LiveListItem {
  id: string;
  text: string;
  tone: LiveTone;
  detail?: string;
}

/** Items one below the other: bullets, or numbers when `is_ordered`. */
export interface LiveListNode extends LiveNodeBase {
  type: 'list';
  is_ordered: boolean;
  items: LiveListItem[];
}

/** How a chart draws its series (`view.json` `chart_kind`). CLOSED. */
export const LIVE_CHART_KINDS = ['bar', 'line'] as const;
export type LiveChartKind = (typeof LIVE_CHART_KINDS)[number];

export interface LiveChartSeries {
  id: string;
  label: string;
  tone: LiveTone;
  values: number[];
}

/** Numbers as bars or lines: each series holds one value for each category. */
export interface LiveChartNode extends LiveNodeBase {
  type: 'chart';
  kind: LiveChartKind;
  categories?: string[];
  series: LiveChartSeries[];
}

/** Output as it arrives. `lines` is what this panel holds of the `total_lines` recorded. */
export interface LiveLogNode extends LiveNodeBase {
  type: 'log';
  lines: string[];
  window_lines: number;
  total_lines: number;
  /** Semantic tones aligned with `lines`; null/absent entries are plain. */
  line_tones?: (LiveTone | null)[];
  default_expanded?: boolean;
}

export interface LiveColumn {
  id: string;
  label: string;
  align: LiveAlign;
}

export interface LiveRow {
  id: string;
  cells: string[];
  tone: LiveTone;
  /** The id of the GROUP this row hangs under; an id nobody declared is a group of its own. */
  parent?: string;
}

/**
 * A group the table DECLARED: the fold its rows hang under, the order it paints
 * in, the label its head wears and the tone that says a leg failed before anybody
 * opens it. `is_open` is an initial hint — the reader's own hand wins after that.
 */
export interface LiveGroup {
  id: string;
  label?: string;
  tone?: LiveTone;
  order?: number;
  is_open?: boolean;
}

/** Rows keyed by id: an update lands in the slot the eye left it in. */
export interface LiveTableNode extends LiveNodeBase {
  type: 'table';
  columns: LiveColumn[];
  rows: LiveRow[];
  max_rows: number;
  order: LiveOrder;
  is_selectable: boolean;
  selected_ids: string[];
  groups: LiveGroup[];
}

export interface LiveLink {
  id: string;
  label: string;
  target: string;
  target_kind: LiveLinkTarget;
  tone?: LiveTone;
}

/** Where the work ALSO lives: a run page, a report, an attachment. */
export interface LiveLinkNode extends LiveNodeBase {
  type: 'link';
  links: LiveLink[];
}

export interface LiveParagraphNode extends LiveNodeBase {
  type: 'paragraph';
  text: string;
}
export interface LiveHeadingNode extends LiveNodeBase {
  type: 'heading';
  text: string;
  level: 1 | 2 | 3 | 4 | 5 | 6;
}
export interface LiveTallyNode extends LiveNodeBase, TallyDetail {
  type: 'tally';
}

export interface LiveCompareNode extends LiveNodeBase {
  type: 'compare';
  rows: CompareRow[];
}

export interface LiveCodeNode extends LiveNodeBase, CodeLines {
  type: 'code';
  text: string;
  language?: string;
}
export type LiveSpinnerVariant = 'braille' | 'dots' | 'line' | 'pulse';
export interface LiveSpinnerNode extends LiveNodeBase {
  type: 'spinner';
  text: string;
  variant: LiveSpinnerVariant;
  is_active: boolean;
}
export interface LiveButtonNode extends LiveNodeBase {
  type: 'button';
  label: string;
  /** `activate` sends one click; `submit` sends the inputs of the nearest container. */
  action: 'activate' | 'submit';
  /** The rank of the action. Only one primary action stands in a container. */
  variant: ViewButtonVariant;
  is_disabled: boolean;
  /** The key of an app of the same owner that a press shows. */
  reveals?: string;
  /** A picture for the label. The label stays the accessible name. */
  icon?: ViewCommandIcon;
  /** The current choice in a menu, or the pressed state outside a menu. */
  is_selected?: boolean;
  clicks: number;
}

/** A choice tile: a title, optional text and meta line, and a click count. */
export interface LiveCardNode extends LiveNodeBase {
  type: 'card';
  title: string;
  text?: string;
  meta?: string;
  tone?: LiveTone;
  is_selectable: boolean;
  /** The key of an app of the same owner that an activation shows. */
  reveals?: string;
  clicks: number;
}

/**
 * A form input inside a live view. `field` is the form's own field; `value` is
 * the current value, absent for a secret, which only says `is_set`.
 */
export interface LiveInputNode extends LiveNodeBase {
  type: LiveInputType;
  field: HumanInputField;
  value?: unknown;
  is_set?: boolean;
}

interface LiveBranch extends LiveNodeBase {
  children: LiveNode[];
}

export type LiveContainerNode = LiveBranch & (
  | ({ type: 'flex' } & ViewFlexLayout)
  | ({ type: 'grid' } & ViewGridLayout)
  | { type: 'section'; description?: string; icon?: ViewCommandIcon }
  | { type: 'collapsible'; label: string; description?: string; icon?: ViewCommandIcon; default_expanded?: boolean }
  | { type: 'dialog'; label: string; description?: string; is_open: boolean }
);

export interface LiveMenuNode extends LiveBranch {
  type: 'menu';
  label: string;
  icon?: ViewCommandIcon;
}

export function isLiveContainer(node: LiveNode): node is LiveContainerNode {
  return isViewContainerType(node.type);
}

/** Who wrote a message. The host sets it; a client never sends it. */
export interface LiveAuthor {
  kind: 'human' | 'agent' | 'extension';
  name?: string;
}

/** One posted message of a thread, with a stable id from the host. */
export interface LiveMessage {
  id: string;
  author: LiveAuthor;
  body: string;
  created_at: number;
  submission_id?: string;
}

/** A discussion. `draft` is the saved, unsent text of the human. */
export interface LiveThread {
  id: string;
  anchor?: ViewAnchor;
  /** The canvas item that the thread belongs to. Only a thread of a canvas has it. */
  item_id?: string;
  messages: LiveMessage[];
  draft?: string;
  is_resolved?: boolean;
}

export interface LiveDiffPreview {
  path: string;
  node: LiveImageNode | LiveMediaNode;
}

/** A unified diff with its revisions and the threads anchored to its lines. */
export interface LiveDiffNode extends LiveNodeBase {
  type: 'diff';
  patch: string;
  old_revision?: string;
  new_revision?: string;
  threads: LiveThread[];
  previews?: LiveDiffPreview[];
  /** The toolbar: buttons, menus and toggles. */
  children?: LiveNode[];
}

/** A 3D world that the owner describes as data (`view.json` `scene`). */
export interface LiveSceneNode extends LiveNodeBase {
  type: 'scene';
  width: number;
  height: number;
  background: string;
  fov: number;
  is_wrapping: boolean;
  tick_ms: number;
  meshes: LiveSceneMesh[];
  objects: LiveSceneObject[];
}

/** An arrow that ends at the card which holds it (`view.json` `canvas_edge`). */
export interface LiveCanvasEdge {
  from: string;
  label?: string;
  /** Absent on a plain arrow. `idle` is an arrow that waits. */
  tone?: LiveTone;
  is_active: boolean;
  route: CanvasRoute;
  /** `none` draws nothing: the arrow only orders the items. */
  line: CanvasLine;
  color?: CanvasColor;
  start_mark: CanvasMark;
  end_mark: CanvasMark;
  /** How the arrow moves while `is_active` is true. */
  animation: CanvasEdgeAnimation;
}

/** The picture of a canvas item (`view.json` `canvas_picture`). */
export interface LiveCanvasPicture extends LivePicture {
  alt: string;
  fit: CanvasPictureFit;
}

/** A video or a sound of a canvas item. Nothing loads before the person starts it. */
export interface LiveCanvasMedia {
  kind: CanvasMediaKind;
  url: string;
  alt: string;
}

/** One item of a canvas (`view.json` `canvas_card`). `kind` says what it is. */
export interface LiveCanvasCard {
  id: string;
  title: string;
  text?: string;
  meta?: string;
  /** Absent on a plain card. `idle` is a card that waits. */
  tone?: LiveTone;
  badges: string[];
  column?: number;
  row?: number;
  edges: LiveCanvasEdge[];
  kind: CanvasKind;
  /** The outline of an item of kind `shape`. */
  shape: CanvasShape;
  color?: CanvasColor;
  fill: CanvasFill;
  border: CanvasLine;
  size: CanvasSize;
  icon?: AppIconName;
  picture?: LiveCanvasPicture;
  media?: LiveCanvasMedia;
  /** A line under the item, outside its border. */
  caption?: string;
  /** From 0 to 1. Absent shows no bar. */
  progress?: number;
  animation?: CanvasAnimation;
  /** The id of the frame that holds the item. */
  parent?: string;
}

/** A board of cards and arrows. The owner moves its camera with `zoom` and `focus`. */
export interface LiveCanvasNode extends LiveNodeBase {
  type: 'canvas';
  /** 0 fits the focus in the surface. */
  zoom: number;
  /** The id of the card in the centre. An empty string is the whole board. */
  focus: string;
  is_locked: boolean;
  is_selectable: boolean;
  selected_ids: string[];
  /** The direction of the steps. `auto` follows the width of the surface. */
  flow: CanvasFlowSetting;
  /** The texture of the board behind the items. */
  pattern: CanvasPattern;
  cards: LiveCanvasCard[];
  /** The discussions on the items. Each names its item with `item_id`. */
  threads: LiveThread[];
}

export interface LiveBoardNode extends LiveNodeBase {
  type: 'board';
  is_editable: boolean;
  is_selectable: boolean;
  selected_ids: string[];
  columns: BoardColumn[];
  people: BoardPerson[];
  epics: BoardEpic[];
  issues: BoardIssue[];
  /** The field that puts the issues in lanes. The owner chooses which issues show. */
  group_by: BoardGroup;
}

/** One picture as base64 data (`view.json` `picture`). */
export interface LivePicture {
  media_type: LiveImageMedia;
  /** The picture as base64. Absent in a picture that only states its facts. */
  data?: string;
  /** The size of the picture in bytes, when the host states it instead of the data. */
  bytes?: number;
  width?: number;
  height?: number;
}

/** A single version of a sound or video (`view.json` `media`). */
export type LiveMediaSource =
  | { url: string; media_type?: string }
  | { data: string; media_type: string }
  | { bytes: number; media_type: string };

/** With `before`, the surface shows the old and new versions. */
export type LiveMediaNode = LiveNodeBase & LiveMediaSource & {
  type: 'media';
  kind: CanvasMediaKind;
  alt: string;
  before?: LiveMediaSource;
};

/** A picture. With `before`, the surface compares the old picture with the new one. */
export interface LiveImageNode extends LiveNodeBase, LivePicture {
  type: 'image';
  alt: string;
  before?: LivePicture;
}

/** One entry of the debug log of an app (`log_entry`). */
export interface LiveLogEntry {
  seq: number;
  at: number;
  level: LiveLogLevel;
  source: 'app' | 'host';
  message: string;
  detail?: string;
}

/** One thread as a node of its own. The node id is the thread id. */
export interface LiveThreadNode extends LiveNodeBase {
  type: 'thread';
  anchor?: ViewAnchor;
  messages: LiveMessage[];
  draft?: string;
  is_resolved?: boolean;
}

/** The host receipt of one Send. */
export interface LiveSubmission {
  id: string;
  idempotency_key: string;
  node_id?: string;
  status: LiveSubmissionStatus;
  created_at: number;
  updated_at: number;
  revision?: string;
  note?: string;
  comments?: { node_id: string; thread_id: string; message_id: string; item_id?: string; body: string }[];
}

/** A static thematic break spanning its allocated content width. */
export interface LiveDividerNode extends LiveNodeBase {
  type: 'divider';
  label?: never;
}

/** Every node that PAINTS — what an op may name and what a surface draws. */
export type LiveLeafNode =
  | LiveStatusNode
  | LiveProgressNode
  | LiveStatNode
  | LiveStepsNode
  | LiveTimelineNode
  | LiveBadgeNode
  | LiveListNode
  | LiveChartNode
  | LiveLogNode
  | LiveTableNode
  | LiveLinkNode
  | LiveParagraphNode
  | LiveHeadingNode
  | LiveTallyNode
  | LiveCompareNode
  | LiveCodeNode
  | LiveSpinnerNode
  | LiveButtonNode
  | LiveCardNode
  | LiveInputNode
  | LiveDividerNode
  | LiveDiffNode
  | LiveThreadNode
  | LiveSceneNode
  | LiveCanvasNode
  | LiveBoardNode
  | LiveImageNode
  | LiveMediaNode;

/** A node either paints something, or arranges the nodes it holds. */
export type LiveNode = LiveLeafNode | LiveContainerNode | LiveMenuNode;

/** Trusted engine identity of the operation that opened a live view. */
export interface LiveViewOwner {
  invocation_id: string;
  activity_id?: string;
}

export function liveOwnerFromWire(value: unknown): LiveViewOwner | undefined {
  const owner = record(value);
  const invocation = owner && optionalText(owner.invocation_id);
  if (!invocation) return undefined;
  return { invocation_id: invocation, activity_id: optionalText(owner?.activity_id) };
}

/** Match the original source, never merged row ids or the most recent operation. */
export function liveOwnerMatches(
  owner: LiveViewOwner | undefined,
  activity: ActivityProjection | undefined,
): boolean {
  if (!owner || !activity) return false;
  if (owner.activity_id && owner.activity_id === activity.history?.id) return true;
  const contains = (rows: ActivityRow[]): boolean =>
    rows.some((row) => row.id === owner.invocation_id || contains(row.children ?? []));
  return contains(activity.rows);
}

export interface LiveView {
  id: string;
  title: string;
  description?: string;
  nodes: LiveNode[];
  /** The last patch this picture has folded in. */
  seq: number;
  created_at?: number;
  source?: string;
  owner?: LiveViewOwner;
  /** `inline` in the transcript, `panel` beside it, or `attachment` for an app. */
  placement?: LivePlacement;
  /** The newest Send receipts of an app, oldest first. */
  submissions?: LiveSubmission[];
  /** The owner archived this app. It keeps its state. */
  is_archived?: boolean;
  /** The owner closed this app. It keeps its last state and takes no actions. */
  is_closed?: boolean;
  /**
   * The host's `is_stale`: the saved picture of an owned view whose extension is
   * not loaded. It is kept apart from `is_stale`, which asks for a re-read.
   */
  is_disconnected?: boolean;
  /** A `connect` action brings the owner of this disconnected app back. */
  is_reconnectable?: boolean;
  /** The session that shows the view. */
  session_id?: string;
  /** The extension that owns a panel view. */
  extension?: string;
  /** The owner's own stable name for the view. */
  key?: string;
  /** `global` for an app that belongs to no session. Absent: a session app. */
  scope?: 'global';
  /** A global app that does not come back after a gateway restart. Absent: it comes back. */
  is_persistent?: false;
  /** Local reconnect marker, never sent on the wire. */
  is_stale?: boolean;
  /** The keys an app binds, in the order the owner declared them. */
  shortcuts?: LiveShortcut[];
  /** The ids of the top nodes that the app header shows, in order. The body does not show them. */
  header?: string[];
  /** Where an app shows, after the person's settings. Absent: the schema defaults. */
  surfaces?: AppSurfaces;
  /** The id prefix of this app's own settings. */
  settings_key?: string;
  /** The app icon from the shared catalog. */
  icon?: AppIconName;
  /** The newest debug log entries of an app, oldest first. */
  log?: readonly LiveLogEntry[];
  /**
   * The entry of an app in a list (view.json `live_view_summary`): the app without
   * its nodes, log and Send receipts. The opened app reads its own body.
   */
  is_summary?: true;
  /** The saved drafts of a list entry: the comments that the next message of the session adds. */
  drafts?: LiveDraft[];
}

/** One saved draft of an app (view.json `draft_entry`). */
export interface LiveDraft {
  node_id: string;
  thread_id: string;
  body: string;
  anchor?: ViewAnchor;
  /** The canvas item of the thread. */
  item_id?: string;
  /** The messages of the thread, when the draft adds a finding. */
  quote?: string;
}

/**
 * The named keys an app can bind (`shortcut_key`). Any other key is ONE printable
 * ASCII character, `!` to `~`, compared case-sensitively. Escape and Tab never
 * bind: they close the app and move focus.
 */
export const LIVE_SHORTCUT_NAMED_KEYS = VIEW_SHORTCUT_NAMED_KEYS;

/** The most keys one app binds. */
export const LIVE_SHORTCUTS_MAX = VIEW_SHORTCUTS_MAX;

/**
 * One key that an app binds. A key with `node_id` presses that node. A key with
 * `action` goes to the owner as `{action: "shortcut", key}`.
 */
export interface LiveShortcut {
  key: string;
  label?: string;
  action?: string;
  node_id?: string;
}

/** True when `key` is a key that an app can bind. */
export function isLiveShortcutKey(key: string): boolean {
  if (LIVE_SHORTCUT_NAMED_KEYS.includes(key)) return true;
  if (key.length !== 1) return false;
  const code = key.charCodeAt(0);
  return code >= 0x21 && code <= 0x7e;
}

function nonBlank(value: unknown): string | undefined {
  const one = optionalText(value);
  return one && one.trim() !== '' ? one : undefined;
}

function shortcutFromWire(raw: Record<string, unknown>): LiveShortcut | null {
  const key = text(raw.key);
  if (!isLiveShortcutKey(key)) return null;
  const label = optionalText(raw.label)?.trim().slice(0, VIEW_SHORTCUT_LABEL_MAX);
  const action = nonBlank(raw.action);
  const nodeId = nonBlank(raw.node_id);
  // A shortcut has exactly one target: an owner action or a node to press.
  if (Boolean(action) === Boolean(nodeId)) return null;
  return {
    key,
    ...(label ? { label } : {}),
    ...(action ? { action } : {}),
    ...(nodeId ? { node_id: nodeId } : {}),
  };
}

/** The bindings read from the wire: valid keys only, the first of a repeated key, at most the bound. */
export function liveShortcutsFromWire(raw: unknown): LiveShortcut[] {
  const seen = new Set<string>();
  const kept: LiveShortcut[] = [];
  for (const one of keyed(raw, shortcutFromWire)) {
    if (seen.has(one.key) || kept.length >= LIVE_SHORTCUTS_MAX) continue;
    seen.add(one.key);
    kept.push(one);
  }
  return kept;
}

/**
 * One page of a log node's RECORD, as `GET …/views/live/:view/log?node=…` answers
 * it. A panel reads the pages that came before the lines it was sent, so what it
 * shows is the whole log; search answers from the same route.
 */
export interface LiveLogPage {
  node_id: string;
  from: number;
  lines: string[];
  total: number;
  /** Total matching lines; `from` is the zero-based offset within those matches. */
  matched: number;
  /** Original, one-based line numbers corresponding to `lines`. */
  line_numbers: number[];
  line_tones?: (LiveTone | null)[];
}

function record(value: unknown): Record<string, unknown> | null {
  return value !== null && typeof value === 'object' && !Array.isArray(value)
    ? (value as Record<string, unknown>)
    : null;
}

function text(value: unknown): string {
  return typeof value === 'string' ? value : '';
}

function optionalText(value: unknown): string | undefined {
  const trimmed = text(value).trim();
  return trimmed === '' ? undefined : trimmed;
}

function optionalNumber(value: unknown): number | undefined {
  return typeof value === 'number' && Number.isFinite(value) ? value : undefined;
}

function count(value: unknown, fallback: number): number {
  const given = optionalNumber(value);
  return given === undefined ? fallback : Math.max(0, Math.trunc(given));
}

function rows(value: unknown): Record<string, unknown>[] {
  if (!Array.isArray(value)) return [];
  return value.map(record).filter((row): row is Record<string, unknown> => row !== null);
}

function lines(value: unknown): string[] {
  return Array.isArray(value) ? value.map((line) => text(line)) : [];
}

/** Distinct selected ids which still name a row or a card, in the engine's order. */
function selectedIds(value: unknown, items: { id: string }[]): string[] {
  const existing = new Set(items.map((item) => item.id));
  const seen = new Set<string>();
  return (Array.isArray(value) ? value : [])
    .map(text)
    .filter((id) => id !== '' && existing.has(id) && !seen.has(id) && Boolean(seen.add(id)));
}

/** An unknown tone paints as `idle` rather than as nothing: the LINE still matters. */
function tone(value: unknown): LiveTone {
  const name = text(value);
  return isViewTone(name) ? name : 'idle';
}

function align(value: unknown): LiveAlign {
  return text(value) === 'right' ? 'right' : 'left';
}

function linkTarget(value: unknown): LiveLinkTarget {
  const name = text(value);
  return (LIVE_LINK_TARGETS as readonly string[]).includes(name)
    ? (name as LiveLinkTarget)
    : 'path';
}

function order(value: unknown): LiveOrder {
  const name = text(value);
  if ((LIVE_ORDERS as readonly string[]).includes(name)) return name as LiveOrder;
  const sorted = record(value);
  const by = sorted ? optionalText(sorted.by) : undefined;
  if (!by) return 'insertion';
  const dir = text(sorted?.dir) === 'desc' ? 'desc' : 'asc';
  return { by, dir };
}

function statFromWire(raw: Record<string, unknown>): LiveStat | null {
  const id = text(raw.id);
  if (id === '') return null;
  return {
    id,
    label: text(raw.label) || id,
    value_text: text(raw.value_text),
    tone: tone(raw.tone),
  };
}

function stepFromWire(raw: Record<string, unknown>): LiveStep | null {
  const id = text(raw.id);
  if (id === '') return null;
  return {
    id,
    label: text(raw.label) || id,
    tone: tone(raw.tone),
    detail: optionalText(raw.detail),
    value: typeof raw.value === 'number' ? raw.value : optionalText(raw.value),
  };
}

/** A time on the wire: a whole, non-negative epoch ms. */
function epochMs(value: unknown): number | undefined {
  return Number.isInteger(value) && (value as number) >= 0 ? (value as number) : undefined;
}

/** A lane without a start, or one that ends before it starts, has no place on the scale. */
function laneFromWire(raw: Record<string, unknown>): LiveLane | null {
  const id = text(raw.id);
  const start = epochMs(raw.start);
  const end = epochMs(raw.end);
  if (id === '' || start === undefined || (end !== undefined && end < start)) return null;
  return {
    id,
    label: text(raw.label) || id,
    tone: tone(raw.tone),
    start,
    detail: optionalText(raw.detail),
    ...(end === undefined ? {} : { end }),
  };
}

function badgeFromWire(raw: Record<string, unknown>): LiveBadge | null {
  const id = text(raw.id);
  if (id === '') return null;
  return { id, label: text(raw.label) || id, tone: tone(raw.tone) };
}

function listItemFromWire(raw: Record<string, unknown>): LiveListItem | null {
  const id = text(raw.id);
  if (id === '') return null;
  return { id, text: text(raw.text), tone: tone(raw.tone), detail: optionalText(raw.detail) };
}

function boardColor(raw: unknown): string | undefined {
  return /^#[\da-f]{6}$/i.test(text(raw)) ? text(raw) : undefined;
}

function boardColumnFromWire(raw: Record<string, unknown>): BoardColumn | null {
  const id = optionalText(raw.id);
  const title = optionalText(raw.title);
  if (!id || !title) return null;
  return { id, title, tone: tone(raw.tone), limit: optionalNumber(raw.limit), is_done: raw.is_done === true };
}

function boardPersonFromWire(raw: Record<string, unknown>): BoardPerson | null {
  const id = optionalText(raw.id);
  const name = optionalText(raw.name);
  return id && name ? { id, name, color: boardColor(raw.color) } : null;
}

function boardEpicFromWire(raw: Record<string, unknown>): BoardEpic | null {
  const id = optionalText(raw.id);
  const title = optionalText(raw.title);
  return id && title ? { id, title, color: boardColor(raw.color) } : null;
}

function boardIssueFromWire(raw: Record<string, unknown>): BoardIssue | null {
  const id = optionalText(raw.id);
  const title = optionalText(raw.title);
  const column = optionalText(raw.column);
  if (!id || !title || !column) return null;
  return {
    id, title, column, key: optionalText(raw.key), rank: optionalNumber(raw.rank),
    kind: BOARD_KINDS.find((kind) => kind === raw.kind),
    priority: BOARD_PRIORITIES.find((priority) => priority === raw.priority),
    assignee: optionalText(raw.assignee), epic: optionalText(raw.epic), points: optionalNumber(raw.points),
    labels: lines(raw.labels).filter(Boolean), text: text(raw.text),
    due: /^\d{4}-\d{2}-\d{2}$/.test(text(raw.due)) ? text(raw.due) : undefined,
    is_flagged: raw.is_flagged === true, subtasks_done: optionalNumber(raw.subtasks_done),
    subtasks_total: optionalNumber(raw.subtasks_total), updated_at: optionalNumber(raw.updated_at),
  };
}

function boardSelection(raw: unknown, issues: BoardIssue[], isSelectable: boolean) {
  return isSelectable ? selectedIds(raw, issues).slice(0, 1) : [];
}

function canvasEdgeFromWire(raw: Record<string, unknown>): LiveCanvasEdge | null {
  const from = text(raw.from);
  if (from === '') return null;
  const label = optionalText(raw.label);
  return {
    from,
    ...(label ? { label } : {}),
    ...(raw.tone === undefined ? {} : { tone: tone(raw.tone) }),
    is_active: raw.is_active === true,
    route: canvasRoute(raw.route),
    line: canvasLine(raw.line),
    ...optional('color', canvasColor(raw.color)),
    start_mark: canvasStartMark(raw.start_mark),
    end_mark: canvasEndMark(raw.end_mark),
    animation: canvasEdgeAnimation(raw.animation),
  };
}

/** `{ [key]: value }`, or nothing for an absent value. */
function optional<K extends string, V>(key: K, value: V | undefined): { [P in K]?: V } {
  return (value === undefined ? {} : { [key]: value }) as { [P in K]?: V };
}

/** A saved picture with no alt text still shows with a basic label. */
function canvasPictureFromWire(raw: unknown): LiveCanvasPicture | undefined {
  const picture = pictureFromWire(raw);
  if (!picture) return undefined;
  const fields = record(raw);
  return { ...picture, alt: optionalText(fields?.alt) ?? 'Picture', fit: canvasPictureFit(fields?.fit) };
}

/** The media of a canvas item, or nothing without a kind, a web address and an alt text. */
function canvasMediaFromWire(raw: unknown): LiveCanvasMedia | undefined {
  const media = record(raw);
  const kind = canvasMediaKind(media?.kind);
  const url = text(media?.url).trim();
  const alt = optionalText(media?.alt);
  if (kind === undefined || alt === undefined || !/^https?:\/\/\S+$/.test(url)) return undefined;
  return { kind, url, alt };
}

function canvasCardFromWire(raw: Record<string, unknown>): LiveCanvasCard | null {
  const id = text(raw.id);
  if (id === '') return null;
  const column = optionalNumber(raw.column);
  const row = optionalNumber(raw.row);
  const progress = optionalNumber(raw.progress);
  const parent = text(raw.parent);
  return {
    id,
    title: text(raw.title) || id,
    text: optionalText(raw.text),
    meta: optionalText(raw.meta),
    ...(raw.tone === undefined ? {} : { tone: tone(raw.tone) }),
    badges: lines(raw.badges).filter((badge) => badge.trim() !== ''),
    ...(column === undefined ? {} : { column }),
    ...(row === undefined ? {} : { row }),
    edges: keyed(raw.edges, canvasEdgeFromWire),
    kind: canvasKind(raw.kind),
    shape: canvasShape(raw.shape),
    ...optional('color', canvasColor(raw.color)),
    fill: canvasFill(raw.fill),
    border: canvasLine(raw.border),
    size: canvasSize(raw.size),
    ...((APP_ICONS as readonly unknown[]).includes(raw.icon)
      ? { icon: raw.icon as AppIconName }
      : {}),
    ...optional('picture', canvasPictureFromWire(raw.picture)),
    ...optional('media', canvasMediaFromWire(raw.media)),
    ...optional('caption', optionalText(raw.caption)),
    ...(progress === undefined ? {} : { progress: Math.min(1, Math.max(0, progress)) }),
    ...optional('animation', canvasAnimation(raw.animation)),
    // An item cannot stand in itself.
    ...(parent === '' || parent === id ? {} : { parent }),
  };
}

function chartKind(value: unknown): LiveChartKind {
  return text(value) === 'line' ? 'line' : 'bar';
}

/** A value that is not a finite number has no place on the scale. */
function chartSeriesFromWire(raw: Record<string, unknown>): LiveChartSeries | null {
  const id = text(raw.id);
  if (id === '') return null;
  return {
    id,
    label: text(raw.label) || id,
    tone: tone(raw.tone),
    values: (Array.isArray(raw.values) ? raw.values : []).filter(
      (value): value is number => typeof value === 'number' && Number.isFinite(value),
    ),
  };
}

function chartCategories(value: unknown): string[] | undefined {
  return Array.isArray(value) ? value.map((category) => text(category)) : undefined;
}

function columnFromWire(raw: Record<string, unknown>): LiveColumn | null {
  const id = text(raw.id);
  if (id === '') return null;
  return { id, label: text(raw.label) || id, align: align(raw.align) };
}

function rowFromWire(raw: Record<string, unknown>): LiveRow | null {
  const id = text(raw.id);
  if (id === '') return null;
  return {
    id,
    cells: Array.isArray(raw.cells) ? raw.cells.map((cell) => text(cell)) : [],
    tone: tone(raw.tone),
    parent: optionalText(raw.parent),
  };
}

function groupFromWire(raw: Record<string, unknown>): LiveGroup | null {
  const id = text(raw.id);
  if (id === '') return null;
  const label = optionalText(raw.label);
  const given = optionalNumber(raw.order);
  // Only what was DECLARED is written down: an absent key must stay absent, so a
  // later declaration can merge into this one instead of erasing it.
  return {
    id,
    ...(label === undefined ? {} : { label }),
    ...(raw.tone === undefined ? {} : { tone: tone(raw.tone) }),
    ...(given === undefined ? {} : { order: Math.trunc(given) }),
    ...(raw.is_open === undefined ? {} : { is_open: raw.is_open === true }),
  };
}

function linkFromWire(raw: Record<string, unknown>): LiveLink | null {
  const id = text(raw.id);
  const target = text(raw.target);
  if (id === '' || target === '') return null;
  return {
    id,
    label: text(raw.label) || target,
    target,
    target_kind: linkTarget(raw.target_kind),
    tone: raw.tone === undefined ? undefined : tone(raw.tone),
  };
}

function anchorFromWire(value: unknown): ViewAnchor | undefined {
  const raw = record(value);
  const path = raw ? optionalText(raw.path) : undefined;
  const line = raw ? optionalNumber(raw.line) : undefined;
  if (!raw || !path || line === undefined || line < 1) return undefined;
  if (raw.side !== 'old' && raw.side !== 'new') return undefined;
  const start = optionalNumber(raw.start_line);
  const startSide = raw.start_side === 'old' || raw.start_side === 'new' ? raw.start_side : raw.side;
  const isRange = start !== undefined && start >= 1 && (startSide !== raw.side || start < line);
  return {
    path,
    side: raw.side,
    ...(isRange && startSide !== raw.side ? { start_side: startSide } : {}),
    ...(isRange ? { start_line: Math.trunc(start) } : {}),
    line: Math.trunc(line),
  };
}

function authorFromWire(value: unknown): LiveAuthor {
  const raw = record(value);
  const kind = raw?.kind === 'agent' || raw?.kind === 'extension' ? raw.kind : 'human';
  const name = optionalText(raw?.name);
  return name ? { kind, name } : { kind };
}

function messageFromWire(raw: Record<string, unknown>): LiveMessage | null {
  const id = text(raw.id);
  const body = text(raw.body);
  if (id === '' || body === '') return null;
  const submission = optionalText(raw.submission_id);
  return {
    id,
    author: authorFromWire(raw.author),
    body,
    created_at: count(raw.created_at, 0),
    ...(submission ? { submission_id: submission } : {}),
  };
}

// Java Character.isWhitespace, as used by the app contract and the SDK.
const NON_BLANK_DRAFT_CHAR = /[^\x09-\x0d\x1c-\x20\u1680\u2000-\u2006\u2008-\u200a\u2028\u2029\u205f\u3000]/u;

/** True when a draft holds only the characters that the app contract counts as blank. */
export function isBlankDraft(text: string): boolean {
  return !NON_BLANK_DRAFT_CHAR.test(text);
}

/**
 * A saved draft. Blank text is no draft, except on a thread with messages: there
 * an empty draft adds the messages to the next message of the session without a note.
 */
function draftFromWire(value: unknown, hasMessages: boolean): string | undefined {
  if (typeof value !== 'string') return undefined;
  if (!isBlankDraft(value)) return value;
  return hasMessages ? '' : undefined;
}

/** The thread fields that a thread node and a diff thread share. */
function threadPartsFromWire(raw: Record<string, unknown>): Omit<LiveThread, 'id'> {
  const anchor = anchorFromWire(raw.anchor);
  const itemId = text(raw.item_id);
  const messages = keyed(raw.messages, messageFromWire);
  const draft = draftFromWire(raw.draft, messages.length > 0);
  return {
    ...(anchor ? { anchor } : {}),
    ...(itemId === '' ? {} : { item_id: itemId }),
    messages,
    ...(draft === undefined ? {} : { draft }),
    ...(raw.is_resolved === undefined ? {} : { is_resolved: raw.is_resolved === true }),
  };
}

function threadFromWire(raw: Record<string, unknown>): LiveThread | null {
  const id = text(raw.id);
  if (id === '') return null;
  return { id, ...threadPartsFromWire(raw) };
}

/** One Send receipt read from the wire, or null when it has no id or no known stage. */
export function submissionFromWire(raw: Record<string, unknown>): LiveSubmission | null {
  const id = text(raw.id);
  const status = text(raw.status);
  if (id === '' || !(LIVE_SUBMISSION_STATUSES as readonly string[]).includes(status)) return null;
  const nodeId = optionalText(raw.node_id);
  const revision = optionalText(raw.revision);
  const note = optionalText(raw.note);
  const comments = rows(raw.comments)
    .map((comment) => ({
      node_id: text(comment.node_id),
      thread_id: text(comment.thread_id),
      message_id: text(comment.message_id),
      ...optional('item_id', text(comment.item_id) || undefined),
      body: text(comment.body),
    }))
    .filter((comment) => comment.thread_id !== '' && comment.body !== '');
  const created = count(raw.created_at, 0);
  return {
    id,
    idempotency_key: text(raw.idempotency_key),
    status: status as LiveSubmissionStatus,
    created_at: created,
    updated_at: count(raw.updated_at, created),
    ...(nodeId ? { node_id: nodeId } : {}),
    ...(revision ? { revision } : {}),
    ...(note ? { note } : {}),
    ...(comments.length > 0 ? { comments } : {}),
  };
}

/**
 * `submission` folded into the receipts by id (`app/upsert-submission`). Past the
 * bound the oldest settled receipt goes first, then the oldest receipt.
 */
export function upsertSubmission(
  receipts: readonly LiveSubmission[],
  submission: LiveSubmission,
): LiveSubmission[] {
  const at = receipts.findIndex((one) => one.id === submission.id);
  const all = receipts.slice();
  if (at >= 0) all[at] = submission;
  else all.push(submission);
  while (all.length > LIVE_SUBMISSIONS_MAX) {
    const settled = all.findIndex((one) => one.status === 'answered' || one.status === 'failed');
    all.splice(settled >= 0 ? settled : 0, 1);
  }
  return all;
}

/** One picture read from the wire, or null without a known format. */
function pictureFromWire(raw: unknown): LivePicture | null {
  const picture = record(raw);
  if (!picture) return null;
  const media = text(picture.media_type);
  const data = text(picture.data);
  if (!(LIVE_IMAGE_MEDIA as readonly string[]).includes(media)) return null;
  const width = optionalNumber(picture.width);
  const height = optionalNumber(picture.height);
  const bytes = optionalNumber(picture.bytes);
  return {
    media_type: media as LiveImageMedia,
    ...(data === '' ? {} : { data }),
    ...(bytes !== undefined && bytes >= 0 ? { bytes } : {}),
    ...(width && width > 0 ? { width } : {}),
    ...(height && height > 0 ? { height } : {}),
  };
}

/** One version, playable or reduced to facts by the host. */
function mediaFromWire(raw: unknown, kind: CanvasMediaKind): LiveMediaSource | undefined {
  const source = record(raw);
  if (!source) return undefined;
  const mediaType = text(source.media_type);
  const url = text(source.url);
  const data = text(source.data);
  if (mediaType && (!MEDIA_FIELDS.media_type.enum.includes(mediaType) || !mediaType.startsWith(`${kind}/`))) {
    return undefined;
  }
  if (url) {
    if (data || url.length > MEDIA_URL.maxLength || !MEDIA_URL_PATTERN.test(url)) return undefined;
    return { url, ...optional('media_type', mediaType || undefined) };
  }
  if (!mediaType) return undefined;
  if (data && data.length <= MEDIA_FIELDS.data.maxLength) return { data, media_type: mediaType };
  const bytes = optionalNumber(source.bytes);
  if (!data && bytes !== undefined && Number.isInteger(bytes) && bytes >= MEDIA_FIELDS.bytes.minimum) {
    return { bytes, media_type: mediaType };
  }
  return undefined;
}

/** One log entry read from the wire, or null when a required key is wrong. */
export function logEntryFromWire(raw: Record<string, unknown>): LiveLogEntry | null {
  const level = text(raw.level);
  const message = text(raw.message);
  const seq = count(raw.seq, 0);
  if (seq < 1 || message === '' || !(LIVE_LOG_LEVELS as readonly string[]).includes(level)) {
    return null;
  }
  const detail = text(raw.detail).trim() === '' ? undefined : text(raw.detail);
  return {
    seq,
    at: count(raw.at, 0),
    level: level as LiveLogLevel,
    source: raw.source === 'host' ? 'host' : 'app',
    message,
    ...(detail ? { detail } : {}),
  };
}

/**
 * The `log` op appended to an app log (`app/append-log`). The new entry takes
 * the next seq, and only the newest `LIVE_APP_LOG_MAX` entries stay. The host
 * stamps `at` and `source`; `now` stands in for an op without `at`. An op without
 * a known level or a message leaves the log as it was.
 */
export function appendLog(
  log: readonly LiveLogEntry[],
  op: Record<string, unknown>,
  now: number,
): readonly LiveLogEntry[] {
  const last = log.length > 0 ? log[log.length - 1].seq : 0;
  const entry = logEntryFromWire({ ...cutLogTexts(op), seq: last + 1, at: op.at ?? now });
  if (!entry) return log;
  const all = [...log, entry];
  return all.length > LIVE_APP_LOG_MAX ? all.slice(all.length - LIVE_APP_LOG_MAX) : all;
}

/** `text` cut to `limit` code points, the last one an ellipsis. */
function clipMessage(text: string, limit: number): string {
  const points = Array.from(text);
  return points.length <= limit ? text : `${points.slice(0, limit - 1).join('')}…`;
}

/** The line that marks the cut middle of a long detail. */
const DETAIL_GAP = '\n…\n';

/** `text` cut to `limit` code points; a long text keeps its start and its end. */
function clipDetail(text: string, limit: number): string {
  const points = Array.from(text);
  if (points.length <= limit) return text;
  const kept = limit - Array.from(DETAIL_GAP).length;
  const start = Math.floor(kept / 2);
  return `${points.slice(0, start).join('')}${DETAIL_GAP}${points.slice(points.length - (kept - start)).join('')}`;
}

/**
 * A log op with its texts inside the schema bounds (`app/cut-log-texts`). The
 * message is trimmed and cut at its end. A long detail loses its middle.
 */
function cutLogTexts(op: Record<string, unknown>): Record<string, unknown> {
  const { message, detail } = op;
  return {
    ...op,
    ...(typeof message === 'string'
      ? { message: clipMessage(message.trim(), LIVE_LOG_MESSAGE_MAX) }
      : {}),
    ...(typeof detail === 'string' ? { detail: clipDetail(detail, LIVE_LOG_DETAIL_MAX) } : {}),
  };
}

/** The threads a node holds: every thread of a diff or a canvas, or the thread node itself. */
export function liveThreads(node: LiveNode): LiveThread[] {
  if (node.type === 'diff' || node.type === 'canvas') return node.threads;
  if (node.type === 'thread') {
    return [
      {
        id: node.id,
        messages: node.messages,
        ...(node.anchor ? { anchor: node.anchor } : {}),
        ...(node.draft === undefined ? {} : { draft: node.draft }),
        ...(node.is_resolved === undefined ? {} : { is_resolved: node.is_resolved }),
      },
    ];
  }
  return [];
}

/** `thread` upserted into a diff or a canvas by id, or put in place of a thread node's thread. */
function upsertThread(node: LiveLeafNode, thread: LiveThread): LiveNode {
  if (node.type === 'diff') {
    return { ...node, threads: upsert(node.threads, [thread]) };
  }
  if (node.type === 'canvas') {
    // A canvas thread without its item has no place on the board.
    return thread.item_id ? { ...node, threads: upsert(node.threads, [thread]) } : node;
  }
  if (node.type === 'thread' && node.id === thread.id) {
    const { id: _id, ...parts } = thread;
    void _id;
    return {
      id: node.id,
      type: 'thread',
      ...(node.label ? { label: node.label } : {}),
      ...parts,
    };
  }
  return node;
}

function keyed<T>(value: unknown, parse: (raw: Record<string, unknown>) => T | null): T[] {
  return rows(value)
    .map(parse)
    .filter((item): item is T => item !== null);
}

/**
 * One node, or `null` when the app cannot paint it: an unknown type is a NEWER
 * engine talking to an older phone, and half a node is worse than none.
 */
function liveNodeFromWire(raw: unknown): LiveNode | null {
  const node = record(raw);
  if (!node) return null;
  const id = text(node.id);
  const type = text(node.type);
  if (id === '') return null;
  // What every node carries whatever it paints: its address and its heading.
  const label = optionalText(node.label);
  const base = { id, label, ...(node.is_growing === true ? { is_growing: true } : {}) };
  if (isViewContainerType(type) || type === 'menu') {
    const nested = liveNodesFromWire(node.children);
    const children = type === 'menu' ? nested.filter(isMenuItem) : nested;
    if (children.length === 0) return null;
    const branch = { ...base, children };
    const description = optionalText(node.description);
    switch (type) {
      case 'flex': return { ...branch, type, ...viewFlexLayout(node) };
      case 'grid': return { ...branch, type, ...viewGridLayout(node) };
      case 'section': return { ...branch, type, description, ...viewCommandIcon(node.icon) };
      case 'collapsible':
        return label ? { ...branch, type, label, description, ...viewCommandIcon(node.icon), default_expanded: node.default_expanded === true } : null;
      case 'dialog': return label ? { ...branch, type, label, description, is_open: node.is_open === true } : null;
      case 'menu': return label ? { ...branch, type, label, ...viewCommandIcon(node.icon) } : null;
    }
  }
  if ((LIVE_INPUT_TYPES as readonly string[]).includes(type)) {
    const field = humanInputFieldFromWire(node);
    if (!field) return null;
    return {
      ...base,
      label: field.label,
      type: field.type as LiveInputType,
      field,
      ...('value' in node ? { value: node.value } : {}),
      ...(node.is_set === undefined ? {} : { is_set: node.is_set === true }),
    };
  }
  if (!(LIVE_NODE_TYPES as readonly string[]).includes(type)) return null;
  switch (type as LiveNodeType) {
    case 'divider':
      return { id, type: 'divider', ...(base.is_growing ? { is_growing: true } : {}) };
    case 'paragraph':
      return { ...base, type: 'paragraph', text: text(node.text) };
    case 'heading':
      return {
        ...base,
        type: 'heading',
        text: text(node.text),
        level: Math.min(6, Math.max(1, count(node.level, 2))) as LiveHeadingNode['level'],
      };
    case 'tally':
      return validTally(node) ? { ...base, type: 'tally', segments: node.segments,
        ...(node.total === undefined ? {} : { total: node.total }) } : null;
    case 'compare':
      return validCompareRows(node.rows) ? { ...base, type: 'compare', rows: node.rows } : null;
    case 'code':
      if (!validCodeLines(node)) return null;
      return {
        ...base,
        type: 'code',
        text: text(node.text),
        language: optionalText(node.language),
        ...(node.start_line === undefined ? {} : { start_line: node.start_line }),
        ...(node.marks === undefined ? {} : { marks: node.marks }),
      };
    case 'spinner':
      return {
        ...base,
        type: 'spinner',
        text: text(node.text) || 'Working',
        variant: (['braille', 'dots', 'line', 'pulse'].includes(text(node.variant))
          ? node.variant
          : 'braille') as LiveSpinnerVariant,
        is_active: node.is_active !== false,
      };
    case 'button':
      return {
        ...base,
        type: 'button',
        label: base.label || id,
        action: node.action === 'submit' ? 'submit' : 'activate',
        variant: viewButtonVariant(node.variant),
        is_disabled: node.is_disabled === true,
        ...reveals(node.reveals),
        ...viewCommandIcon(node.icon),
        ...(typeof node.is_selected === 'boolean' ? { is_selected: node.is_selected } : {}),
        clicks: count(node.clicks, 0),
      };
    case 'status':
      return {
        ...base,
        type: 'status',
        text: text(node.text),
        detail: optionalText(node.detail),
        tone: tone(node.tone),
      };
    case 'progress':
      return {
        ...base,
        type: 'progress',
        value: optionalNumber(node.value),
        done: optionalNumber(node.done),
        total: optionalNumber(node.total),
      };
    case 'stat':
      return { ...base, type: 'stat', stats: keyed(node.stats, statFromWire) };
    case 'steps':
      return { ...base, type: 'steps', steps: keyed(node.steps, stepFromWire) };
    case 'timeline':
      return { ...base, type: 'timeline', lanes: keyed(node.lanes, laneFromWire) };
    case 'badge':
      return { ...base, type: 'badge', badges: keyed(node.badges, badgeFromWire) };
    case 'list':
      return {
        ...base,
        type: 'list',
        is_ordered: node.is_ordered === true,
        items: keyed(node.items, listItemFromWire),
      };
    case 'chart': {
      const categories = chartCategories(node.categories);
      return {
        ...base,
        type: 'chart',
        kind: chartKind(node.kind),
        ...(categories ? { categories } : {}),
        series: keyed(node.series, chartSeriesFromWire),
      };
    }
    case 'log':
      return {
        ...base,
        type: 'log',
        lines: lines(node.lines),
        ...(Array.isArray(node.line_tones)
          ? {
              line_tones: node.line_tones.map((value) => (value == null ? null : tone(value))),
            }
          : {}),
        window_lines: count(node.window_lines, LIVE_LOG_WINDOW),
        total_lines: count(node.total_lines, lines(node.lines).length),
        ...(node.default_expanded === undefined
          ? {}
          : { default_expanded: node.default_expanded === true }),
      };
    case 'table': {
      const tableRows = keyed(node.rows, rowFromWire);
      const isSelectable = node.is_selectable === true;
      return {
        ...base,
        type: 'table',
        columns: keyed(node.columns, columnFromWire),
        rows: tableRows,
        groups: keyed(node.groups, groupFromWire),
        max_rows: count(node.max_rows, LIVE_TABLE_MAX_ROWS),
        order: order(node.order),
        is_selectable: isSelectable,
        selected_ids: isSelectable ? selectedIds(node.selected_ids, tableRows) : [],
      };
    }
    case 'link':
      return { ...base, type: 'link', links: keyed(node.links, linkFromWire) };
    case 'card':
      return {
        ...base,
        type: 'card',
        title: text(node.title) || id,
        text: optionalText(node.text),
        meta: optionalText(node.meta),
        ...(node.tone === undefined ? {} : { tone: tone(node.tone) }),
        is_selectable: node.is_selectable === true,
        ...reveals(node.reveals),
        clicks: count(node.clicks, 0),
      };
    case 'diff': {
      const oldRevision = optionalText(node.old_revision);
      const newRevision = optionalText(node.new_revision);
      return {
        ...base,
        type: 'diff',
        patch: text(node.patch),
        ...(oldRevision ? { old_revision: oldRevision } : {}),
        ...(newRevision ? { new_revision: newRevision } : {}),
        threads: keyed(node.threads, threadFromWire),
        ...optional('previews', Array.isArray(node.previews) ? diffPreviewsFromWire(node.previews) : undefined),
        ...diffToolbarFromWire(node.children),
      };
    }
    case 'thread':
      return { ...base, type: 'thread', ...threadPartsFromWire(node) };
    case 'media': {
      const kind = canvasMediaKind(node.kind);
      const alt = optionalText(node.alt);
      if (!kind || !alt) return null;
      const source = mediaFromWire(node, kind);
      if (!source) return null;
      return { ...base, type: 'media', kind, alt, ...source, ...optional('before', mediaFromWire(node.before, kind)) };
    }
    case 'image': {
      const picture = pictureFromWire(node);
      const alt = text(node.alt).trim();
      if (!picture || alt === '') return null;
      const before = pictureFromWire(node.before);
      return { ...base, type: 'image', alt, ...picture, ...(before ? { before } : {}) };
    }
    case 'scene': {
      const width = optionalNumber(node.width);
      const height = optionalNumber(node.height);
      if (!width || !height || width <= 0 || height <= 0) return null;
      return {
        ...base,
        type: 'scene',
        width,
        height,
        ...sceneSettings(node, {
          background: SCENE_DEFAULTS.background,
          fov: SCENE_DEFAULTS.fov,
          is_wrapping: SCENE_DEFAULTS.is_wrapping,
          tick_ms: SCENE_DEFAULTS.tick_ms,
        }),
        meshes: keyed(node.meshes, sceneMeshFromWire),
        objects: mergeSceneObjects([], node.objects),
      };
    }
    case 'board': {
      const issues = upsert([], keyed(node.issues, boardIssueFromWire));
      const isSelectable = node.is_selectable === true;
      return {
        ...base, type: 'board', is_editable: node.is_editable === true, is_selectable: isSelectable,
        selected_ids: boardSelection(node.selected_ids, issues, isSelectable), issues,
        columns: upsert([], keyed(node.columns, boardColumnFromWire)),
        people: upsert([], keyed(node.people, boardPersonFromWire)),
        epics: upsert([], keyed(node.epics, boardEpicFromWire)),
        group_by: boardGroup(node.group_by),
      };
    }
    case 'canvas': {
      const cards = upsert([], keyed(node.cards, canvasCardFromWire));
      const isSelectable = node.is_selectable === true;
      return {
        ...base,
        type: 'canvas',
        ...canvasSettings(node, {
          zoom: 0,
          focus: '',
          is_locked: false,
          flow: CANVAS_DEFAULT_FLOW,
          pattern: CANVAS_DEFAULT_PATTERN,
        }),
        is_selectable: isSelectable,
        selected_ids: isSelectable ? selectedIds(node.selected_ids, cards) : [],
        cards,
        threads: keyed(node.threads, threadFromWire).filter((thread) => thread.item_id !== undefined),
      };
    }
  }
}

type CanvasSettings = Pick<LiveCanvasNode, 'zoom' | 'focus' | 'is_locked' | 'flow' | 'pattern'>;

/** The camera and board keys of a canvas that `raw` carries, the others from `held`. */
function canvasSettings(raw: Record<string, unknown>, held: CanvasSettings): CanvasSettings {
  const zoom = optionalNumber(raw.zoom);
  return {
    zoom: zoom !== undefined && zoom >= 0 ? Math.min(CANVAS_MAX_ZOOM, zoom) : held.zoom,
    focus: typeof raw.focus === 'string' ? raw.focus : held.focus,
    is_locked: typeof raw.is_locked === 'boolean' ? raw.is_locked : held.is_locked,
    flow: canvasFlowSetting(raw.flow) ?? held.flow,
    pattern: canvasPattern(raw.pattern) ?? held.pattern,
  };
}

type SceneSettings = Pick<LiveSceneNode, 'background' | 'fov' | 'is_wrapping' | 'tick_ms'>;

/** The settable keys of a scene that `raw` carries, the others from `held`. */
function sceneSettings(raw: Record<string, unknown>, held: SceneSettings): SceneSettings {
  const fov = optionalNumber(raw.fov);
  const tick = optionalNumber(raw.tick_ms);
  return {
    background: sceneColor(raw.background, held.background),
    fov: fov !== undefined && fov >= 0 && fov <= 120 ? fov : held.fov,
    is_wrapping: typeof raw.is_wrapping === 'boolean' ? raw.is_wrapping : held.is_wrapping,
    tick_ms: tick !== undefined && tick >= 0 ? Math.min(2000, Math.round(tick)) : held.tick_ms,
  };
}

function isMenuItem(node: LiveNode): boolean {
  return node.type === 'button' || node.type === 'menu' || node.type === 'divider';
}

/** Read the commands in the diff toolbar. */
function diffToolbarFromWire(raw: unknown): { children?: LiveNode[] } {
  const children = liveNodesFromWire(raw).filter(
    (node) => node.type === 'button' || node.type === 'menu' || node.type === 'toggle',
  );
  return children.length > 0 ? { children } : {};
}

/** The media of a diff file, not part of the view's node tree. */
function diffPreviewsFromWire(raw: unknown): LiveDiffPreview[] {
  return keyed(raw, (preview) => {
    const path = text(preview.path);
    const rawNode = record(preview.node);
    if (!path.trim() || (rawNode?.type !== 'image' && rawNode?.type !== 'media')) return null;
    const node = liveNodeFromWire(rawNode);
    return node?.type === 'image' || node?.type === 'media' ? { path, node } : null;
  });
}

/** The `reveals` key of a card or a button, absent when blank. */
function reveals(raw: unknown): { reveals?: string } {
  const key = text(raw).trim();
  return key ? { reveals: key } : {};
}

/** The children of a container, menu, or diff toolbar. */
export function nestedLiveNodes(node: LiveNode): LiveNode[] {
  return 'children' in node ? node.children ?? [] : [];
}

function withNestedNodes(node: LiveNode, children: LiveNode[]): LiveNode {
  return 'children' in node ? { ...node, children } : node;
}

function liveNodesFromWire(raw: unknown): LiveNode[] {
  return (Array.isArray(raw) ? raw : [])
    .map(liveNodeFromWire)
    .filter((node): node is LiveNode => node !== null);
}
/** One view, or `null` when its current closed contract cannot be painted. */
export function liveViewFromWire(raw: unknown): LiveView | null {
  const view = record(raw);
  if (!view) return null;
  const id = text(view.id);
  const title = text(view.title).trim();
  if (id === '' || title === '') return null;

  // Protocol 7 emits no classified view and no `activity` key on one. A frame
  // still carrying either is an OLDER gateway's shape reaching a client that
  // cannot paint it, and the compatibility gate has already refused that
  // gateway — so this is a contract violation, not a variant to tolerate.
  if (view.classification !== undefined || view.activity !== undefined) return null;

  const isSummary = view.is_summary === true;
  const nodes = isSummary ? [] : liveNodesFromWire(view.nodes);
  if (!isSummary && nodes.length === 0) return null;

  return {
    id,
    title,
    description: optionalText(view.description),
    nodes,
    seq: count(view.seq, 0),
    created_at: optionalNumber(view.created_at),
    source: optionalText(view.source),
    owner: liveOwnerFromWire(view.owner),
    placement: (LIVE_PLACEMENTS as readonly unknown[]).includes(view.placement)
      ? (view.placement as LivePlacement)
      : 'inline',
    session_id: optionalText(view.session_id),
    extension: optionalText(view.extension),
    key: optionalText(view.key),
    ...(view.scope === 'global' ? { scope: 'global' as const } : {}),
    ...(view.is_persistent === false ? { is_persistent: false as const } : {}),
    ...(Array.isArray(view.submissions)
      ? { submissions: keyed(view.submissions, submissionFromWire) }
      : {}),
    ...(view.is_archived === true ? { is_archived: true } : {}),
    ...(view.is_closed === true ? { is_closed: true } : {}),
    ...(view.is_stale === true ? { is_disconnected: true } : {}),
    ...(view.is_reconnectable === true ? { is_reconnectable: true } : {}),
    ...(Array.isArray(view.shortcuts) ? { shortcuts: liveShortcutsFromWire(view.shortcuts) } : {}),
    ...(Array.isArray(view.header) ? { header: view.header.filter((id): id is string => typeof id === 'string') } : {}),
    ...(view.surfaces === undefined ? {} : { surfaces: appSurfacesFromWire(view.surfaces) }),
    ...(view.icon === undefined ? {} : { icon: appIconName(view.icon) }),
    ...(typeof view.settings_key === 'string' ? { settings_key: view.settings_key } : {}),
    ...(Array.isArray(view.log) ? { log: keyed(view.log, logEntryFromWire) } : {}),
    ...(isSummary ? { is_summary: true as const } : {}),
    ...(isSummary && Array.isArray(view.drafts) ? { drafts: draftsFromWire(view.drafts) } : {}),
  };
}

function draftsFromWire(raw: unknown[]): LiveDraft[] {
  return rows(raw).flatMap((entry) => {
    const nodeId = text(entry.node_id);
    const threadId = text(entry.thread_id);
    if (nodeId === '' || threadId === '' || typeof entry.body !== 'string') return [];
    const anchor = anchorFromWire(entry.anchor);
    const itemId = text(entry.item_id);
    const quote = optionalText(entry.quote);
    return [
      {
        node_id: nodeId,
        thread_id: threadId,
        body: entry.body,
        ...(anchor ? { anchor } : {}),
        ...(itemId === '' ? {} : { item_id: itemId }),
        ...(quote ? { quote } : {}),
      },
    ];
  });
}

/** The saved drafts of the thread nodes in `nodes`, in reading order (`app/drafts`). */
export function liveDrafts(nodes: readonly LiveNode[]): LiveDraft[] {
  return nodes.flatMap((node): LiveDraft[] => [
    ...(node.type === 'diff' || node.type === 'canvas' ? threadDrafts(node.id, node.threads) : []),
    ...(node.type === 'thread' ? threadDrafts(node.id, [node]) : []),
    ...liveDrafts(nestedLiveNodes(node)),
  ]);
}

function threadDrafts(nodeId: string, threads: readonly (LiveThread | LiveThreadNode)[]): LiveDraft[] {
  return threads.flatMap((thread) =>
    thread.draft === undefined
      ? []
      : [
          {
            node_id: nodeId,
            thread_id: thread.id,
            body: thread.draft,
            ...(thread.anchor ? { anchor: thread.anchor } : {}),
            ...('item_id' in thread && thread.item_id ? { item_id: thread.item_id } : {}),
            ...(thread.messages.length
              ? { quote: thread.messages.map((message) => message.body).join('\n\n') }
              : {}),
          },
        ],
  );
}

/** The drafts of `view`: those of its list entry, or those of its nodes. */
export function viewDrafts(view: LiveView): LiveDraft[] {
  return view.is_summary ? (view.drafts ?? []) : liveDrafts(view.nodes);
}

/**
 * The list entry of an app: `view` without its body. A list shows the name, the
 * icon and the state of an app, and a large body costs each list that holds it.
 * A view that is no app stays whole, because a transcript shows it in place.
 */
export function appSummary(view: LiveView): LiveView {
  if (view.placement !== 'attachment' || view.is_summary) return view;
  const { log: _log, submissions: _submissions, ...entry } = view;
  return { ...entry, nodes: [], is_summary: true, drafts: liveDrafts(view.nodes) };
}

/** Every view the snapshot holds, oldest first, unpaintable ones dropped. */
export function liveViewsFromWire(raw: unknown): LiveView[] {
  return Array.isArray(raw)
    ? raw.map(liveViewFromWire).filter((view): view is LiveView => view !== null)
    : [];
}

/**
 * `incoming` merged into `existing` BY ID (`live/upsert`): an id already there
 * is REPLACED IN PLACE so the row keeps its slot, an unseen id joins the end.
 */
function upsert<T extends { id: string }>(existing: T[], incoming: T[]): T[] {
  if (incoming.length === 0) return existing;
  const merged = existing.slice();
  const at = new Map(existing.map((item, index) => [item.id, index]));
  for (const item of incoming) {
    const index = at.get(item.id);
    if (index === undefined) {
      at.set(item.id, merged.length);
      merged.push(item);
    } else {
      merged[index] = item;
    }
  }
  return merged;
}

/** Where one lane stands on the shared scale: fractions of the axis from 0 to 1. */
export interface LiveLaneBar {
  id: string;
  left: number;
  width: number;
  /** How long the lane ran, or runs, in ms. */
  duration: number;
  isRunning: boolean;
}

/** The value scale of a chart and how many categories its series fill. */
export interface LiveChartScale {
  low: number;
  high: number;
  slots: number;
}

/**
 * One scale for every series of a chart. A bar chart always holds zero, so the
 * length of a bar is its value. A line chart runs from its least to its greatest value.
 */
export function chartScale(kind: LiveChartKind, series: readonly LiveChartSeries[]): LiveChartScale {
  const values = series.flatMap((one) => one.values);
  const slots = series.reduce((most, one) => Math.max(most, one.values.length), 0);
  if (values.length === 0) return { low: 0, high: 0, slots };
  const least = Math.min(...values);
  const greatest = Math.max(...values);
  return kind === 'bar'
    ? { low: Math.min(0, least), high: Math.max(0, greatest), slots }
    : { low: least, high: greatest, slots };
}

/** Where `value` stands on `scale`, from 0 (low) to 1 (high). A flat scale stands in the middle. */
export function chartFraction(scale: LiveChartScale, value: number): number {
  return scale.high > scale.low ? (value - scale.low) / (scale.high - scale.low) : 0.5;
}

/** The bars of a timeline and the round marks of its axis, all on one scale. */
export interface LiveTimelineGeometry {
  /** The length of the axis in ms: the earliest start to the latest end, or to now. */
  total: number;
  /** A lane still runs, so the picture moves with the clock. */
  isRunning: boolean;
  bars: LiveLaneBar[];
  marks: { at: number; left: number; label: string }[];
}

/**
 * The clock of a timeline that no longer moves: the latest time it holds. A settled
 * view draws a lane that never ended up to here, so a receipt never ticks.
 */
export function timelineStill(lanes: readonly LiveLane[]): number {
  return lanes.reduce((latest, lane) => Math.max(latest, lane.end ?? lane.start), 0);
}

/**
 * Every lane on ONE scale (`timeline`): the axis runs from the earliest start to the
 * latest end, and to `now` while a lane runs. A running lane ends at `now`, never
 * before its own start, so a clock behind the producer draws no negative bar.
 */
export function timelineGeometry(lanes: readonly LiveLane[], now: number): LiveTimelineGeometry {
  if (lanes.length === 0) return { total: 0, isRunning: false, bars: [], marks: [] };
  const isRunning = lanes.some((lane) => lane.end === undefined);
  const endOf = (lane: LiveLane) => lane.end ?? Math.max(lane.start, now);
  const from = Math.min(...lanes.map((lane) => lane.start));
  const to = Math.max(...lanes.map(endOf));
  const total = to - from;
  const share = (at: number) => (total > 0 ? (at - from) / total : 0);
  return {
    total,
    isRunning,
    bars: lanes.map((lane) => ({
      id: lane.id,
      left: share(lane.start),
      width: share(endOf(lane)) - share(lane.start),
      duration: endOf(lane) - lane.start,
      isRunning: lane.end === undefined,
    })),
    marks:
      total > 0
        ? axisMarks(total).map((at) => ({ at, left: at / total, label: axisLabel(at) }))
        : [],
  };
}

/**
 * A group is a DECLARATION, so a second one MERGES into the first: re-toning a
 * group mid-run must not drop the label it was declared with. Rows replace in
 * place (`upsert`); declarations accumulate.
 */
function mergedGroups(existing: LiveGroup[], incoming: LiveGroup[]): LiveGroup[] {
  if (incoming.length === 0) return existing;
  const merged = existing.slice();
  const at = new Map(existing.map((group, index) => [group.id, index]));
  for (const group of incoming) {
    const index = at.get(group.id);
    if (index === undefined) {
      at.set(group.id, merged.length);
      merged.push(group);
    } else {
      merged[index] = { ...merged[index], ...group };
    }
  }
  return merged;
}

function withoutIds<T extends { id: string }>(existing: T[], ids: unknown): T[] {
  const dropped = new Set(Array.isArray(ids) ? ids.map((id) => text(id)) : []);
  if (dropped.size === 0) return existing;
  return existing.filter((item) => !dropped.has(item.id));
}

/** The key an `append` fills for this node type (`live/appendable-key`). */
function appendKey(
  node: LiveNode,
):
  | 'lines'
  | 'rows'
  | 'stats'
  | 'steps'
  | 'lanes'
  | 'badges'
  | 'items'
  | 'series'
  | 'links'
  | 'objects'
  | 'cards'
  | 'issues'
  | null {
  switch (node.type) {
    case 'log':
      return 'lines';
    case 'table':
      return 'rows';
    case 'stat':
      return 'stats';
    case 'steps':
      return 'steps';
    case 'timeline':
      return 'lanes';
    case 'badge':
      return 'badges';
    case 'list':
      return 'items';
    case 'chart':
      return 'series';
    case 'link':
      return 'links';
    case 'scene':
      return 'objects';
    case 'canvas':
      return 'cards';
    case 'board':
      return 'issues';
    default:
      return null;
  }
}

function setBranch(node: LiveContainerNode | LiveMenuNode, op: Record<string, unknown>): LiveNode {
  if (node.type === 'flex' || node.type === 'grid') return node;
  const label = 'label' in op ? optionalText(op.label) : node.label;
  if (node.type === 'menu') return { ...node, label: label ?? node.label };
  const description = 'description' in op ? optionalText(op.description) : node.description;
  if (node.type === 'section') return { ...node, label, description };
  const heading = label ?? node.label;
  if (node.type === 'dialog') {
    return { ...node, label: heading, description, is_open: typeof op.is_open === 'boolean' ? op.is_open : node.is_open };
  }
  return { ...node, label: heading, description };
}

/** `set` MERGES the keys it carries onto the node (`live/apply-set`). */
function applySet(node: LiveLeafNode, op: Record<string, unknown>): LiveNode {
  switch (node.type) {
    case 'divider':
      return node;
    case 'paragraph':
    case 'heading':
    case 'tally':
    case 'compare':
    case 'code':
    case 'spinner':
    case 'button':
    case 'card':
    case 'image':
      return liveNodeFromWire({ ...node, ...op }) ?? node;
    case 'media':
      return 'label' in op ? { ...node, label: optionalText(op.label) } : node;
    case 'status':
      return {
        ...node,
        label: 'label' in op ? optionalText(op.label) : node.label,
        text: 'text' in op ? text(op.text) : node.text,
        detail: 'detail' in op ? optionalText(op.detail) : node.detail,
        tone: 'tone' in op ? tone(op.tone) : node.tone,
      };
    case 'progress':
      return {
        ...node,
        label: 'label' in op ? optionalText(op.label) : node.label,
        value: 'value' in op ? optionalNumber(op.value) : node.value,
        done: 'done' in op ? optionalNumber(op.done) : node.done,
        total: 'total' in op ? optionalNumber(op.total) : node.total,
      };
    case 'stat':
      return {
        ...node,
        label: 'label' in op ? optionalText(op.label) : node.label,
        stats: 'stats' in op ? keyed(op.stats, statFromWire) : node.stats,
      };
    case 'steps':
      return {
        ...node,
        label: 'label' in op ? optionalText(op.label) : node.label,
        steps: 'steps' in op ? keyed(op.steps, stepFromWire) : node.steps,
      };
    case 'timeline':
      return {
        ...node,
        label: 'label' in op ? optionalText(op.label) : node.label,
        lanes: 'lanes' in op ? keyed(op.lanes, laneFromWire) : node.lanes,
      };
    case 'badge':
      return {
        ...node,
        label: 'label' in op ? optionalText(op.label) : node.label,
        badges: 'badges' in op ? keyed(op.badges, badgeFromWire) : node.badges,
      };
    case 'list':
      return {
        ...node,
        label: 'label' in op ? optionalText(op.label) : node.label,
        is_ordered: 'is_ordered' in op ? op.is_ordered === true : node.is_ordered,
        items: 'items' in op ? keyed(op.items, listItemFromWire) : node.items,
      };
    case 'chart':
      return {
        ...node,
        label: 'label' in op ? optionalText(op.label) : node.label,
        kind: 'kind' in op ? chartKind(op.kind) : node.kind,
        categories: 'categories' in op ? chartCategories(op.categories) : node.categories,
        series: 'series' in op ? keyed(op.series, chartSeriesFromWire) : node.series,
      };
    case 'table':
      return {
        ...node,
        label: 'label' in op ? optionalText(op.label) : node.label,
        selected_ids:
          'selected_ids' in op && node.is_selectable
            ? selectedIds(op.selected_ids, node.rows)
            : node.selected_ids,
      };
    case 'link':
      return {
        ...node,
        label: 'label' in op ? optionalText(op.label) : node.label,
        links: 'links' in op ? keyed(op.links, linkFromWire) : node.links,
      };
    case 'diff':
      return {
        ...node,
        label: 'label' in op ? optionalText(op.label) : node.label,
        patch: 'patch' in op ? text(op.patch) : node.patch,
        old_revision: 'old_revision' in op ? optionalText(op.old_revision) : node.old_revision,
        new_revision: 'new_revision' in op ? optionalText(op.new_revision) : node.new_revision,
        previews: 'previews' in op ? diffPreviewsFromWire(op.previews) : node.previews,
      };
    case 'thread':
      return 'label' in op ? { ...node, label: optionalText(op.label) } : node;
    case 'scene':
      return {
        ...node,
        label: 'label' in op ? optionalText(op.label) : node.label,
        ...sceneSettings(op, node),
      };
    case 'board': {
      const isSelectable = typeof op.is_selectable === 'boolean' ? op.is_selectable : node.is_selectable;
      return {
        ...node, label: 'label' in op ? optionalText(op.label) : node.label,
        is_selectable: isSelectable,
        is_editable: typeof op.is_editable === 'boolean' ? op.is_editable : node.is_editable,
        selected_ids: boardSelection('selected_ids' in op ? op.selected_ids : node.selected_ids, node.issues, isSelectable),
        columns: 'columns' in op ? upsert([], keyed(op.columns, boardColumnFromWire)) : node.columns,
        people: 'people' in op ? upsert([], keyed(op.people, boardPersonFromWire)) : node.people,
        epics: 'epics' in op ? upsert([], keyed(op.epics, boardEpicFromWire)) : node.epics,
        group_by: 'group_by' in op ? boardGroup(op.group_by) : node.group_by,
      };
    }
    case 'canvas': {
      const isSelectable =
        typeof op.is_selectable === 'boolean' ? op.is_selectable : node.is_selectable;
      return {
        ...node,
        label: 'label' in op ? optionalText(op.label) : node.label,
        ...canvasSettings(op, node),
        is_selectable: isSelectable,
        selected_ids: !isSelectable
          ? []
          : 'selected_ids' in op
            ? selectedIds(op.selected_ids, node.cards)
            : node.selected_ids,
      };
    }
    default:
      if ('field' in node) {
        return {
          ...node,
          ...('value' in op ? { value: op.value } : {}),
          ...('is_set' in op ? { is_set: op.is_set === true } : {}),
          ...(node.type === 'toggle' && typeof op.label === 'string' ? { label: op.label, field: { ...node.field, label: op.label } } : {}),
        };
      }
      return 'label' in op ? { ...node, label: optionalText(op.label) } : node;
  }
}

/**
 * `append` (`live/apply-append`). A log keeps EVERY line it is handed: a live view
 * shows the whole log, never a tail of it, and `window_lines` stays what the MODEL
 * reads of it. `total_lines` still counts the record, so a panel that joined late
 * knows how much came before the lines it was sent. Every other node upserts by id.
 */
function applyAppend(node: LiveLeafNode, op: Record<string, unknown>): LiveNode {
  const key = appendKey(node);
  if (!key) return node;
  if (node.type === 'log') {
    const arriving = lines(op.lines);
    if (arriving.length === 0) return node;
    return {
      ...node,
      lines: node.lines.concat(arriving),
      total_lines: node.total_lines + arriving.length,
      ...(node.line_tones || op.tone != null
        ? {
            line_tones: [
              ...(node.line_tones ?? node.lines.map(() => null)),
              ...arriving.map(() => (op.tone == null ? null : tone(op.tone))),
            ],
          }
        : {}),
    };
  }
  switch (node.type) {
    case 'table':
      return {
        ...node,
        rows: upsert(node.rows, keyed(op.rows, rowFromWire)),
        ...('groups' in op
          ? { groups: mergedGroups(node.groups, keyed(op.groups, groupFromWire)) }
          : {}),
      };
    case 'stat':
      return {
        ...node,
        stats: upsert(node.stats, keyed(op.stats, statFromWire)),
      };
    case 'steps':
      return {
        ...node,
        steps: upsert(node.steps, keyed(op.steps, stepFromWire)),
      };
    case 'timeline':
      return {
        ...node,
        lanes: upsert(node.lanes, keyed(op.lanes, laneFromWire)),
      };
    case 'badge':
      return { ...node, badges: upsert(node.badges, keyed(op.badges, badgeFromWire)) };
    case 'list':
      return { ...node, items: upsert(node.items, keyed(op.items, listItemFromWire)) };
    case 'chart':
      return { ...node, series: upsert(node.series, keyed(op.series, chartSeriesFromWire)) };
    case 'link':
      return {
        ...node,
        links: upsert(node.links, keyed(op.links, linkFromWire)),
      };
    case 'scene':
      // Meshes land first, so one append can carry a mesh and its objects. An
      // object change merges onto the object: a tick sends only what moved.
      return {
        ...node,
        meshes: upsert(node.meshes, keyed(op.meshes, sceneMeshFromWire)),
        objects: mergeSceneObjects(node.objects, op.objects),
      };
    case 'canvas':
      return { ...node, cards: upsert(node.cards, keyed(op.cards, canvasCardFromWire)) };
    case 'board':
      return { ...node, issues: upsert(node.issues, keyed(op.issues, boardIssueFromWire)) };
    default:
      return node;
  }
}

function applyRemove(node: LiveLeafNode, op: Record<string, unknown>): LiveNode {
  switch (node.type) {
    case 'table': {
      const tableRows = withoutIds(node.rows, op.item_ids);
      return {
        ...node,
        rows: tableRows,
        selected_ids: selectedIds(node.selected_ids, tableRows),
      };
    }
    case 'stat':
      return { ...node, stats: withoutIds(node.stats, op.item_ids) };
    case 'steps':
      return { ...node, steps: withoutIds(node.steps, op.item_ids) };
    case 'timeline':
      return { ...node, lanes: withoutIds(node.lanes, op.item_ids) };
    case 'badge':
      return { ...node, badges: withoutIds(node.badges, op.item_ids) };
    case 'list':
      return { ...node, items: withoutIds(node.items, op.item_ids) };
    case 'chart':
      return { ...node, series: withoutIds(node.series, op.item_ids) };
    case 'link':
      return { ...node, links: withoutIds(node.links, op.item_ids) };
    case 'diff':
      return { ...node, threads: withoutIds(node.threads, op.item_ids) };
    case 'scene':
      return { ...node, objects: withoutIds(node.objects, op.item_ids) };
    case 'board': {
      const issues = withoutIds(node.issues, op.item_ids);
      return { ...node, issues, selected_ids: boardSelection(node.selected_ids, issues, node.is_selectable) };
    }
    case 'canvas': {
      // An id names an item or a thread, and a removed item takes its threads with it.
      const gone = new Set(lines(op.item_ids));
      const cards = withoutIds(node.cards, op.item_ids);
      const threads = node.threads.filter(
        (thread) => !gone.has(thread.id) && !gone.has(thread.item_id ?? ''),
      );
      return { ...node, cards, threads, selected_ids: selectedIds(node.selected_ids, cards) };
    }
    default:
      return node;
  }
}

/**
 * `clear` empties a log's WINDOW and starts its record over (`live/apply-clear`):
 * `live-sink/log-range` folds a `clear` to nothing, so a kept `total_lines` would
 * offer earlier lines the gateway can no longer serve.
 */
function applyClear(node: LiveLeafNode): LiveNode {
  switch (node.type) {
    case 'log':
      return { ...node, lines: [], line_tones: undefined, total_lines: 0 };
    case 'table':
      return { ...node, rows: [], selected_ids: [] };
    case 'stat':
      return { ...node, stats: [] };
    case 'steps':
      return { ...node, steps: [] };
    case 'timeline':
      return { ...node, lanes: [] };
    case 'badge':
      return { ...node, badges: [] };
    case 'list':
      return { ...node, items: [] };
    case 'chart':
      return { ...node, series: [] };
    case 'link':
      return { ...node, links: [] };
    case 'scene':
      return { ...node, objects: [] };
    case 'canvas':
      return { ...node, cards: [], threads: [], selected_ids: [] };
    case 'board':
      return { ...node, issues: [], selected_ids: [] };
    default:
      return node;
  }
}

/**
 * `replace` makes the op's rows the whole table (`live/apply-replace`). A selected
 * row that comes back stays selected, and a row that is gone loses its selection.
 */
function applyReplace(node: LiveLeafNode, op: Record<string, unknown>): LiveNode {
  if (node.type === 'board') {
    const issues = upsert([], keyed(op.issues, boardIssueFromWire));
    return { ...node, issues, selected_ids: boardSelection(node.selected_ids, issues, node.is_selectable) };
  }
  if (node.type !== 'table') return node;
  const tableRows = upsert([], keyed(op.rows, rowFromWire));
  return { ...node, rows: tableRows, selected_ids: selectedIds(node.selected_ids, tableRows) };
}

/** `thread` puts one whole thread in place (`app/upsert-thread`). */
function applyThread(node: LiveLeafNode, op: Record<string, unknown>): LiveNode {
  const raw = record(op.thread);
  const thread = raw ? threadFromWire(raw) : null;
  return thread ? upsertThread(node, thread) : node;
}

/** Every id in the tree, groups included (`live/node-ids`). */
function treeIds(nodes: LiveNode[]): string[] {
  return nodes.flatMap((node) => [node.id, ...treeIds(nestedLiveNodes(node))]);
}

/**
 * The tree with the node this op names rewritten wherever it stands, or the SAME
 * array when nothing matched — a frame naming a node that is gone must leave the
 * picture, and React's identity with it, exactly where it was (`live/node-path`).
 */
function mapNode(nodes: LiveNode[], id: string, rewrite: (node: LiveNode) => LiveNode): LiveNode[] {
  let changed = false;
  const next = nodes.map((node) => {
    if (node.id === id) {
      const patched = rewrite(node);
      changed = changed || patched !== node;
      return patched;
    }
    const nested = nestedLiveNodes(node);
    const children = mapNode(nested, id, rewrite);
    if (children === nested) return node;
    changed = true;
    return withNestedNodes(node, children);
  });
  return changed ? next : nodes;
}

/**
 * A new node lands in the list its `after` sibling lives in, so a run grows a
 * row by naming what the newcomer stands beside (`live/apply-add-node`); `null`
 * when no such sibling exists anywhere in the tree.
 */
function insertAfter(nodes: LiveNode[], after: string, node: LiveNode): LiveNode[] | null {
  const at = nodes.findIndex((existing) => existing.id === after);
  if (at >= 0) {
    const next = nodes.slice();
    next.splice(at + 1, 0, node);
    return next;
  }
  for (let index = 0; index < nodes.length; index += 1) {
    const child = nodes[index];
    const children = insertAfter(nestedLiveNodes(child), after, node);
    if (!children) continue;
    const next = nodes.slice();
    next[index] = withNestedNodes(child, children);
    return next;
  }
  return null;
}

/** Dropping a container also removes its children (`live/apply-remove-node`). */
function dropNode(nodes: LiveNode[], id: string): LiveNode[] {
  const kept = nodes.filter((node) => node.id !== id);
  if (kept.length !== nodes.length) return kept;
  let changed = false;
  const next = nodes.map((node) => {
    const nested = nestedLiveNodes(node);
    const children = dropNode(nested, id);
    if (children === nested) return node;
    changed = true;
    return withNestedNodes(node, children);
  });
  return changed ? next : nodes;
}

/** The secret inputs: the host keeps no value of theirs, only `is_set`. */
const LIVE_SECRET_TYPES: readonly LiveInputType[] = ['password', 'otp'];

/** True when the host never holds or sends the value of this input. */
export function isLiveSecretInput(node: LiveInputNode): boolean {
  return LIVE_SECRET_TYPES.includes(node.type);
}

/** True when `value` fits the domain of `node` (`spec/value-in-domain?`). */
function inLiveInputDomain(node: LiveInputNode, value: unknown): boolean {
  const options = (node.field.options ?? []).map((option) => option.value);
  switch (node.type) {
    case 'checkbox':
      return typeof value === 'boolean';
    case 'range':
      return typeof value === 'number' && Number.isFinite(value);
    case 'select':
    case 'toggle':
      return node.field.is_multiple
        ? Array.isArray(value) && new Set(value).size === value.length &&
          value.every((item) => typeof item === 'string' && (options.length === 0 || options.includes(item)))
        : typeof value === 'string' && (options.length === 0 || options.includes(value));
    default:
      return typeof value === 'string';
  }
}

/**
 * `set-value` (`live/apply-set-value`): the input with its new value, or without
 * one when the value is `null`. A secret input, a node that is no input and a
 * value outside the input's domain leave the node as it was.
 */
function applySetValue(node: LiveLeafNode, op: Record<string, unknown>): LiveNode {
  if (!isLiveInputNode(node) || isLiveSecretInput(node) || !('value' in op)) return node;
  if (op.value === null) {
    if (!('value' in node)) return node;
    const { value: _cleared, ...rest } = node;
    return rest;
  }
  return inLiveInputDomain(node, op.value) ? { ...node, value: op.value } : node;
}

function applyOp(view: LiveView, raw: unknown): LiveView {
  const op = record(raw);
  if (!op) return view;
  const name = text(op.op);
  if (name === 'submission') {
    const raw = record(op.submission);
    const submission = raw ? submissionFromWire(raw) : null;
    if (!submission) return view;
    return { ...view, submissions: upsertSubmission(view.submissions ?? [], submission) };
  }
  if (name === 'shortcuts') {
    // The op REPLACES every binding; an empty list clears them.
    return { ...view, shortcuts: liveShortcutsFromWire(op.shortcuts) };
  }
  if (name === 'log') {
    const held = view.log ?? [];
    const log = appendLog(held, op, Date.now());
    return log === held ? view : { ...view, log };
  }
  if (name === 'agent-note') {
    // The note is for the model. The Companion paints nothing for it.
    return view;
  }
  if (name === 'add-node') {
    const node = liveNodeFromWire(op.node_spec);
    if (!node) return view;
    // Ids are unique across the whole TREE, so a newcomer carrying an id the
    // view already knows — its own children included — is refused, not merged.
    const taken = new Set(treeIds(view.nodes));
    if (treeIds([node]).some((id) => taken.has(id))) return view;
    const after = optionalText(op.after);
    const grown = after ? insertAfter(view.nodes, after, node) : null;
    return { ...view, nodes: grown ?? [...view.nodes, node] };
  }
  const nodeId = text(op.node_id);
  if (nodeId === '') return view;
  if (name === 'remove-node') {
    const kept = dropNode(view.nodes, nodeId);
    return kept === view.nodes ? view : { ...view, nodes: kept };
  }
  const nodes = mapNode(view.nodes, nodeId, (node) => {
    if (isLiveContainer(node) || node.type === 'menu') return name === 'set' ? setBranch(node, op) : node;
    switch (name) {
      case 'set':
        return applySet(node, op);
      case 'set-value':
        return applySetValue(node, op);
      case 'append':
        return applyAppend(node, op);
      case 'remove':
        return applyRemove(node, op);
      case 'clear':
        return applyClear(node);
      case 'replace':
        return applyReplace(node, op);
      case 'thread':
        return applyThread(node, op);
      default:
        return node;
    }
  });
  return nodes === view.nodes ? view : { ...view, nodes };
}

/** The node with `id` anywhere in the tree of `nodes`. */
export function findLiveNode(nodes: readonly LiveNode[], id: string): LiveNode | undefined {
  for (const node of nodes) {
    if (node.id === id) return node;
    const found = findLiveNode(nestedLiveNodes(node), id);
    if (found) return found;
  }
  return undefined;
}

/** The hash that the gateway gives for the base string of a splice (view.json `patch_splice`). */
function stringHash(value: string): number {
  let hash = 0;
  for (let at = 0; at < value.length; at += 1) hash = (Math.imul(31, hash) + value.charCodeAt(at)) | 0;
  return hash;
}

/** `base` after `edits` (view.json `string_edit`), or `null` when they do not fit it. */
function editedString(base: string, edits: unknown): string | null {
  if (!Array.isArray(edits)) return null;
  const parts: string[] = [];
  let at = 0;
  for (const raw of edits) {
    const edit = record(raw);
    if (!edit || typeof edit.insert !== 'string') return null;
    const { start, delete: removed } = edit;
    if (!Number.isInteger(start) || !Number.isInteger(removed)) return null;
    const from = start as number;
    const to = from + (removed as number);
    if (from < at || to < from || to > base.length) return null;
    parts.push(base.slice(at, from), edit.insert);
    at = to;
  }
  parts.push(base.slice(at));
  return parts.join('');
}

/** The node specs of `spec` and of its `children`, as wire records. */
function specNodes(spec: Record<string, unknown> | null): Record<string, unknown>[] {
  return spec ? [spec, ...rows(spec.children).flatMap((child) => specNodes(child))] : [];
}

/** Node spec `spec` with `value` at `key` in its node `id`. */
function specWithKey(
  spec: Record<string, unknown>,
  id: string,
  key: string,
  value: string,
): Record<string, unknown> {
  if (spec.id === id) return { ...spec, [key]: value };
  if (!Array.isArray(spec.children)) return spec;
  return {
    ...spec,
    children: spec.children.map((child) => {
      const nested = record(child);
      return nested ? specWithKey(nested, id, key, value) : child;
    }),
  };
}

/**
 * The operations of a frame with each spliced string in its operation (view.json
 * `patch_splice`, the rule of `resolved-delta` in the contract). The base of a
 * splice is the value that an earlier operation of the frame gave the node, else
 * the value that `view` holds. `null` when a splice does not fit: the reader then
 * takes the whole view.
 */
function splicedOps(view: LiveView, ops: readonly unknown[], splices: readonly unknown[]): unknown[] | null {
  const known = new Map<string, unknown>();
  const fresh = new Set<string>();
  const slot = (id: string, key: string) => `${id}\u0000${key}`;
  const resolved: unknown[] = [];
  for (const [index, raw] of ops.entries()) {
    let op = record(raw);
    for (const item of splices) {
      const splice = record(item);
      if (!op || splice?.op_index !== index) continue;
      const key = text(splice.key);
      const id = text(splice.node_id ?? op.node_id);
      const held = fresh.has(id)
        ? undefined
        : (findLiveNode(view.nodes, id) as unknown as Record<string, unknown> | undefined)?.[key];
      const base = known.has(slot(id, key)) ? known.get(slot(id, key)) : held;
      if (key === '' || typeof base !== 'string' || stringHash(base) !== splice.base_hash) return null;
      const value = editedString(base, splice.edits);
      if (value === null) return null;
      const spec = record(op.node_spec);
      op = op.op === 'add-node' && spec ? { ...op, node_spec: specWithKey(spec, id, key, value) } : { ...op, [key]: value };
    }
    const added = op?.op === 'add-node' ? specNodes(record(op.node_spec)) : [];
    for (const node of added) {
      const id = text(node.id);
      fresh.add(id);
      for (const [key, value] of Object.entries(node)) if (key !== 'children') known.set(slot(id, key), value);
    }
    if (op?.op === 'set') {
      for (const [key, value] of Object.entries(op)) {
        if (key !== 'op' && key !== 'node_id') known.set(slot(text(op.node_id), key), value);
      }
    }
    resolved.push(op ?? raw);
  }
  return resolved;
}

/**
 * One patch folded into the view it names (`live/apply-patch`).
 *
 * The gateway COALESCES patches on a tick, so a frame states the range it
 * stands for: `first_seq` is the earliest patch it carries and `seq` the
 * latest. A frame whose `seq` does not advance is a replay — the journal is
 * re-read on every reconnect — and is dropped. A frame whose `first_seq` skips
 * past what this picture has seen means frames were LOST, so the view is marked
 * stale for the section to re-read the snapshot rather than paint a hole.
 *
 * A list entry of an app has no body, and a patch changes nothing that a list
 * shows: it stays as it is. An elided frame (`is_elided`) says that the gateway
 * left out a large patch: a view that is behind `last_seq` is stale.
 *
 * A frame from a read with `since` (view.json `view_delta`) has `splices`: long
 * strings as edits of the strings that this view holds. A splice that does not
 * fit the view makes it stale.
 */
export function applyLivePatch(view: LiveView, frame: unknown): LiveView {
  const envelope = record(frame);
  if (view.is_summary) return touchesDrafts(view, envelope) ? { ...view, is_stale: true } : view;
  if (envelope?.is_elided === true) {
    return count(envelope.last_seq, 0) > view.seq ? { ...view, is_stale: true } : view;
  }
  const patch = record(envelope?.patch);
  if (!patch) return view;
  const seq = count(patch.seq, 0);
  if (seq <= view.seq) return view;
  const firstSeq = count(envelope?.first_seq, seq);
  // A gap lost operations. An overlap would apply some operations twice.
  if (firstSeq !== view.seq + 1) return { ...view, is_stale: true };
  const ops = Array.isArray(patch.ops) ? patch.ops : [];
  const splices = Array.isArray(envelope?.splices) ? envelope.splices : [];
  const resolved = splices.length ? splicedOps(view, ops, splices) : ops;
  if (resolved === null) return { ...view, is_stale: true };
  return { ...resolved.reduce<LiveView>(applyOp, view), seq };
}

/** The ops that can change the drafts of an app. */
const DRAFT_OPS = new Set(['thread', 'remove', 'remove-node', 'replace', 'clear', 'add-node']);

/** True when a patch can change the drafts that the list entry `view` holds. */
function touchesDrafts(view: LiveView, envelope: Record<string, unknown> | null): boolean {
  if (envelope?.is_elided === true) return (view.drafts?.length ?? 0) > 0;
  const ops = Array.isArray(record(envelope?.patch)?.ops) ? (record(envelope?.patch)?.ops as unknown[]) : [];
  const held = new Set((view.drafts ?? []).map((draft) => draft.node_id));
  return ops.some((raw) => {
    const op = record(raw);
    const name = text(op?.op);
    return name === 'thread' || (DRAFT_OPS.has(name) && held.has(text(op?.node_id)));
  });
}

/** Where `view` stands. A view without a placement is inline. */
export function livePlacement(view: Pick<LiveView, 'placement'>): LivePlacement {
  return view.placement ?? 'inline';
}

/** True when `node` is a form input inside a live view. */
export function isLiveInputNode(node: LiveNode): node is LiveInputNode {
  return (LIVE_INPUT_TYPES as readonly string[]).includes(node.type);
}

/** Every input of `nodes` in reading order. */
export function liveInputNodes(nodes: readonly LiveNode[]): LiveInputNode[] {
  return nodes.flatMap((node) =>
    isLiveInputNode(node) ? [node] : liveInputNodes(nestedLiveNodes(node)),
  );
}

/** True for lifecycle events owned by the live capability. */
export function isLiveViewEvent(event: SseEvent): boolean {
  return (
    viewKind(event) === 'live' &&
    (event.type === VIEW_OPEN_EVENT ||
      event.type === VIEW_PATCH_EVENT ||
      event.type === VIEW_CLOSE_EVENT)
  );
}

/**
 * Fold one session event into the views on screen.
 *
 * A repeated `open` REPLACES its view instead of stacking a second copy, and a
 * close DROPS its view: nothing survives its own close frame. The list identity
 * is preserved when nothing changed so the section does not remount under the
 * operator's finger.
 *
 * A close does NOT have to carry that picture. The patch stream already ends on
 * it — every one of a real session's closes was verified byte-identical to the
 * state `open` + patches produce — so a gateway that omits `result.view` settles
 * exactly the same view for a fraction of the bytes. One that still sends it is
 * still obeyed: it stays authoritative, which is what keeps this readable by an
 * older gateway and by the NDJSON record, where the close frame is the only
 * place the finished picture is written down.
 */
export function applyLiveViewEvent(views: LiveView[], event: SseEvent): LiveView[] {
  if (event.type === VIEW_CLOSE_EVENT) {
    const viewId = text(event.view_id);
    if (viewId === '') return views;
    const at = views.findIndex((view) => view.id === viewId);
    if (at < 0) return views;
    // A closed view is GONE. Protocol 7 has no classified Activity view to keep
    // as a settled record here — the form that produced the work carries its own
    // terminal snapshot, so nothing survives its own close frame any more.
    const kept = views.filter((view) => view.id !== viewId);
    return kept.length === views.length ? views : kept;
  }
  if (event.type === VIEW_OPEN_EVENT) {
    const opened = liveViewFromWire(event.view);
    if (!opened) return views;
    // The list keeps only the entry of an app. The opened app reads its own body.
    const view = appSummary(opened);
    const current = views;
    const at = current.findIndex((open) => open.id === view.id);
    if (at < 0) return [...current, view];
    const merged = current.slice();
    merged[at] = view;
    return merged;
  }
  if (event.type !== VIEW_PATCH_EVENT) return views;
  const viewId = text(event.view_id);
  const at = views.findIndex((view) => view.id === viewId);
  if (at < 0) return views;
  const patched = applyLivePatch(views[at], event);
  if (patched === views[at]) return views;
  const merged = views.slice();
  merged[at] = patched;
  return merged;
}

/** The views whose picture is behind — the section re-reads the snapshot for these. */
export function staleLiveViews(views: LiveView[]): LiveView[] {
  return views.filter((view) => view.is_stale === true);
}

/**
 * The RECORD of one settled view, folded back into the picture it ended on.
 *
 * What durably outlives a closed view is the NDJSON the engine appended while it
 * ran (`view.sink`): the declared view, one line per ACCEPTED patch,
 * and the verdict that sealed it. Folding those lines here is the same reduction
 * `applyLiveViewEvent` runs over the stream, run over a file instead — which is
 * what lets an artifact opened months later paint the run without the gateway
 * ever having held a frame of it.
 *
 * The trailer's own picture WINS when it carries one: that is the state the model
 * was handed on the close, so the app shows exactly it rather than its own replay.
 * An unreadable line ENDS the fold instead of voiding it — a run killed mid-write
 * still shows everything it managed to record.
 */
export interface LiveSelectionSnapshot {
  node_id: string;
  selected_ids: string[];
  view: LiveView;
}

export interface LiveRecord {
  view: LiveView;
  /** How it ended, in the engine's own word — `completed`, `interrupted`, `failed`. */
  reason?: string;
  /** Whether it reached its own end rather than being stopped or failing. */
  is_completed?: boolean;
  /** The comment the human left with a stop, when they left one. */
  note?: string;
  /** Finished pictures explicitly sealed for rows of a selectable table. */
  selection_snapshots?: LiveSelectionSnapshot[];
  /** When the record was sealed, epoch ms. */
  ended_at?: number;
}

/** A verdict carries only mutable presentation fields; restore declaration identity. */
function recordedViewFromWire(raw: unknown, declared: LiveView | null): LiveView | null {
  const partial = record(raw);
  if (!partial) return null;
  if (!declared) return liveViewFromWire(partial);
  return liveViewFromWire({
    ...declared,
    ...partial,
    id: declared.id,
  });
}

/** Restore separate ids after reading the old part of a record. */
function migrateCanvasIds(view: LiveView): LiveView {
  const aliases = new Map<string, string>();
  const key = (node: string, thread: string, item?: string) => JSON.stringify([node, thread, item]);
  // Match Clojure str/trim: Java Character.isWhitespace at the ends.
  const trimId = (id: string) =>
    id.replace(/^[\x09-\x0d\x1c-\x20\u1680\u2000-\u2006\u2008-\u200a\u2028\u2029\u205f\u3000]+|[\x09-\x0d\x1c-\x20\u1680\u2000-\u2006\u2008-\u200a\u2028\u2029\u205f\u3000]+$/gu, '');
  const migrate = (node: LiveNode): LiveNode => {
    if (isLiveContainer(node)) return { ...node, children: node.children.map(migrate) };
    if (node.type !== 'canvas' || node.cards.length === 0 || node.threads.length === 0) return node;
    const cards = new Set(node.cards.map(({ id }) => trimId(id)));
    const held = new Set([...cards, ...node.threads.map(({ id }) => trimId(id))]);
    const threads = node.threads.map((thread) => {
      const base = trimId(thread.id);
      if (!cards.has(base)) return thread;
      let suffix = 1;
      while (held.has(`${base}-${suffix}`)) suffix += 1;
      const id = `${base}-${suffix}`;
      held.add(id);
      aliases.set(key(node.id, thread.id, thread.item_id), id);
      return { ...thread, id };
    });
    return { ...node, threads };
  };
  const nodes = view.nodes.map(migrate);
  if (aliases.size === 0) return view;
  const submissions = view.submissions?.map((receipt) => receipt.comments ? {
    ...receipt,
    comments: receipt.comments.map((comment) => {
      const id = aliases.get(key(comment.node_id, comment.thread_id, comment.item_id));
      return id === undefined ? comment : { ...comment, thread_id: id };
    }),
  } : receipt);
  return { ...view, nodes, seq: view.seq + 1, ...(submissions ? { submissions } : {}) };
}

/** The NDJSON record of one view, or `null` when not one line of it is paintable. */
export function liveRecordFromText(source: string): LiveRecord | null {
  let view: LiveView | null = null;
  let sealed: Omit<LiveRecord, 'view'> = {};
  let hasSeparateCanvasIds = false;
  for (const line of source.split('\n')) {
    if (line.trim() === '') continue;
    let parsed: unknown;
    try {
      parsed = JSON.parse(line);
    } catch {
      break;
    }
    const frame = record(parsed);
    if (!frame) break;
    const kind = text(frame.kind);
    if (kind === 'open') {
      view = liveViewFromWire(frame.view) ?? view;
      hasSeparateCanvasIds = false;
    } else if (kind === 'patch' && view) {
      if (!hasSeparateCanvasIds && frame.has_separate_canvas_ids === true) {
        view = migrateCanvasIds(view);
        hasSeparateCanvasIds = true;
      }
      view = applyLivePatch(view, frame);
    } else if (kind === 'close') {
      const result = record(frame.result);
      if (!result) continue;
      // The verdict states the reason; `is_completed` is the engine's own answer
      // to "did it finish", and a stop carries the note the human typed into it.
      view = recordedViewFromWire(result.view, view) ?? view;
      const selectionSnapshots = Array.isArray(result.selection_snapshots)
        ? result.selection_snapshots
            .map(record)
            .filter((snapshot): snapshot is Record<string, unknown> => snapshot !== null)
            .map((snapshot) => {
              const snapshotView = liveViewFromWire(snapshot.view);
              const nodeId = text(snapshot.node_id);
              const ids = Array.isArray(snapshot.selected_ids)
                ? snapshot.selected_ids.map(text).filter((id) => id !== '')
                : [];
              return snapshotView && nodeId && ids.length > 0
                ? { node_id: nodeId, selected_ids: ids, view: snapshotView }
                : null;
            })
            .filter((snapshot): snapshot is LiveSelectionSnapshot => snapshot !== null)
        : [];
      sealed = {
        reason: optionalText(result.reason),
        is_completed: result.is_completed === true,
        note: optionalText(result.note),
        selection_snapshots: selectionSnapshots,
        ended_at: optionalNumber(frame.at),
      };
    }
  }
  return view ? { view: migrateCanvasIds(view), ...sealed } : null;
}
/**
 * How far a progress has come, as a fraction of one (`live/fraction`): its
 * declared `value`, or what `done` of `total` works out to. `null` is
 * INDETERMINATE — started, size unknown — which is the honest picture while a
 * job queues, and it is why a bar is not always the answer.
 */
export function liveFraction(node: LiveProgressNode): number | null {
  if (node.value !== undefined) return node.value;
  if (node.done !== undefined && node.total !== undefined && node.total > 0) {
    return node.done / node.total;
  }
  return null;
}

/** A fraction as whole percent — the ONE rounding every surface shows (`live/percent`). */
export function livePercent(value: number): number {
  return Math.round(100 * value);
}

function numericColumn(values: string[]): boolean {
  const given = values.filter((value) => value.trim() !== '');
  return given.length > 0 && given.every((value) => Number.isFinite(Number(value)));
}

function cellAt(columns: LiveColumn[], row: LiveRow, columnId: string): string {
  const at = columns.findIndex((column) => column.id === columnId);
  return at < 0 ? '' : (row.cells[at] ?? '');
}

/**
 * A table's rows in the order it DECLARED (`live/ordered-rows`) — applied at
 * paint time, never by re-sorting the record, so a row keeps the identity the
 * eye is following. Blanks sort last whichever way the order runs, and ties
 * keep insertion order, so the terminal and the phone agree row for row.
 */
export function orderedRows(node: LiveTableNode): LiveRow[] {
  if (node.order === 'newest-first') return node.rows.slice().reverse();
  if (node.order === 'insertion' || typeof node.order === 'string') return node.rows;
  const { by, dir } = node.order;
  const numeric = numericColumn(node.rows.map((row) => cellAt(node.columns, row, by)));
  const keyOf = (row: LiveRow): string | number | null => {
    const cell = cellAt(node.columns, row, by);
    if (cell.trim() === '') return null;
    return numeric ? Number(cell) : cell.toLowerCase();
  };
  const descending = dir === 'desc';
  return node.rows.slice().sort((a, b) => {
    const ka = keyOf(a);
    const kb = keyOf(b);
    if (ka === null && kb === null) return 0;
    if (ka === null) return 1;
    if (kb === null) return -1;
    const compared = ka < kb ? -1 : ka > kb ? 1 : 0;
    return descending ? -compared : compared;
  });
}
