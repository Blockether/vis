/**
 * ACTIVITY — WHAT ONE FORM DID, as data.
 *
 * A form's execution leaves two different traces, and this module owns the
 * second one. `result` and `stdout` are what the block RETURNED and PRINTED,
 * read by the model; Activity is the bounded, human-facing chronology of the
 * tool calls that produced them, and never enters the model's context.
 *
 * It is NOT a Live View. Protocol 8 stopped shipping it as a classified view
 * addressed from a distance by an anchor. Protocol 9 gives both running and settled
 * revisions the one `block.activity` event type; the settled revision is durable. It
 * is parsed here and painted by `ActivityPanel` —
 * the Live View rail shares some body components, but not the Activity lifecycle.
 *
 * History-backed snapshots are bounded windows, not complete histories. Their
 * durable identity and cursor let the clients retrieve every retained operation.
 */
import type { LiveBadge, LiveStep } from './live-view';
import { isViewTone, tallySum, validCodeLines, validCompareRows, validTally, type CodeLines, type CompareRow, type TallyDetail } from './view-detail';
import activitySchema from '../../../../contract/schema/activity.json';

const RESOURCE_LIMIT = activitySchema.$defs.row.properties.resources.maxItems;
const HANDLE_LIMIT = activitySchema.$defs.handle_id;
const CONTENT_SHAPES = activitySchema.$defs.content.items.oneOf;
const activitySteps = CONTENT_SHAPES.find((shape) => shape.properties.type.const === 'steps')?.properties.steps;
const activityBadges = CONTENT_SHAPES.find((shape) => shape.properties.type.const === 'badge')?.properties.badges;
if (!activitySteps || !activityBadges) throw new Error('The activity schema needs steps and badges.');
const CONTENT_LIMITS = { steps: activitySteps, badge: activityBadges };
type TerminalSchema = {
  properties: {
    command: { maxItems: number; items: { maxLength: number } };
    lines: { maxItems: number; items: { properties: { text: { maxLength: number } } } };
  };
};
const TERMINAL_LIMIT = (
  CONTENT_SHAPES as unknown as Array<{
    properties: { type: { const?: string } };
  }>
).find((shape) => shape.properties.type.const === 'terminal') as unknown as TerminalSchema;

type RowSchema = {
  properties: Record<string, { items?: { $ref: string } }>;
  required: string[];
};

function rowSchema(depth: number): RowSchema | null {
  const definitions = activitySchema.$defs as unknown as Record<string, RowSchema>;
  let shape = definitions.row;
  for (let level = 0; level < depth; level++) {
    const ref = shape.properties.children?.items?.$ref;
    if (!ref) return null;
    shape = definitions[ref.slice('#/$defs/'.length)];
  }
  return shape;
}

export type OperationGroup = {
  id: string;
  label: string;
  rows: ActivityRow[];
  /** Language tool rows of one kind share one group across languages. */
  language?: LanguageKind;
};

/** The presenters of language tools (`rs.check`, `py.format`) that group across languages. */
const LANGUAGE_GROUPS = { tests: 'Tests', lint: 'Checks', format: 'Format', repl: 'REPL' } as const;
export type LanguageKind = keyof typeof LANGUAGE_GROUPS;

/** The language word of a test operation: rs.run_tests -> RUST. */
const TEST_LANGUAGES: Readonly<Record<string, string>> = {
  rs: 'RUST',
  js: 'JS',
  clj: 'CLOJURE',
};

/** The group of a language tool row: `<language>.<tool>` with a language presenter. */
export function languageKind(row: ActivityRow): LanguageKind | undefined {
  return Object.hasOwn(LANGUAGE_GROUPS, row.presenter) && /^[a-z0-9]+\.[a-z_]+$/.test(row.operation)
    ? (row.presenter as LanguageKind)
    : undefined;
}

/** A language test tool run, such as js.run_tests. */
export function isTestRun(row: ActivityRow): boolean {
  return languageKind(row) === 'tests';
}

const LANGUAGE_NAMES = new Map([
  ['rs', 'Rust'], ['clj', 'Clojure'], ['js', 'JavaScript'], ['py', 'Python'],
]);

function languageName(row: ActivityRow): string | undefined {
  return LANGUAGE_NAMES.get(row.operation.split('.')[0]);
}

export function testLanguage(row: ActivityRow): string | undefined {
  return isTestRun(row) ? languageName(row) : undefined;
}

const LANGUAGE_WORK: Partial<Record<LanguageKind, string>> = { lint: 'Linting', format: 'Formatting' };

/** The language and target of a check or format, unless its receipt has its own title. */
function workTarget(row: ActivityRow): string | undefined {
  const language = languageName(row);
  const title = row.presentation?.headline.trim();
  if (!language || !title || title === row.operation) return language;
  return title.startsWith(row.operation + ' · ') ? language + title.slice(row.operation.length) : undefined;
}

const workNames = new Intl.ListFormat('en');

/** Names a check or format by its work: `Linting Rust`. Rows of the same kind in `peers` share the title. */
export function workTitle(row: ActivityRow, peers: readonly ActivityRow[] = [row]): string | undefined {
  const kind = languageKind(row);
  const work = kind && LANGUAGE_WORK[kind];
  if (!work || !workTarget(row)) return undefined;
  const targets = peers
    .filter((peer) => languageKind(peer) === kind)
    .map(workTarget)
    .filter((target): target is string => Boolean(target));
  return `${work} ${workNames.format(new Set(targets))}`;
}

/** Older test receipts used the operation as the whole title or its prefix. */
export function testTitle(row: ActivityRow): string | undefined {
  const language = testLanguage(row);
  if (!language) return undefined;
  const title = row.presentation?.headline.trim();
  if (!title || title === row.operation) return language;
  if (title.startsWith(row.operation + ' · ')) return language + title.slice(row.operation.length);
  return title;
}

function languageLabel(kind: LanguageKind, rows: readonly ActivityRow[]): string {
  const languages = [
    ...new Set(
      rows.map((row) => {
        const prefix = row.operation.split('.')[0];
        return TEST_LANGUAGES[prefix] ?? prefix.toUpperCase();
      }),
    ),
  ];
  return `${LANGUAGE_GROUPS[kind]} (${languages.join(', ')})`;
}

export type ArgumentGroup = Pick<OperationGroup, 'id' | 'rows'>;

function firstInvocationId(row: ActivityRow): string {
  return (row.children?.length && (row.handle_id !== undefined || row.presenter === 'shell' || row.operation === 'bash')
    ? row.children[0]
    : row
  ).id;
}

// Live rows usually arrive in order. Only copy and sort a reordered receipt.
function inSequence(rows: readonly ActivityRow[]): readonly ActivityRow[] {
  for (let i = 1; i < rows.length; i++) {
    if (rows[i].sequence < rows[i - 1].sequence) {
      return [...rows].sort((a, b) => a.sequence - b.sequence);
    }
  }
  return rows;
}

/** Exact operation/argument pairs, within one block. Unknown keys never collapse. */
export function argumentGroups(rows: readonly ActivityRow[], mode: 'all' | 'adjacent' = 'all'): ArgumentGroup[] {
  const groups: ArgumentGroup[] = [];
  const byArguments = new Map<string, ArgumentGroup>();
  for (const row of inSequence(rows)) {
    const key = row.argument_key ? JSON.stringify([row.operation, row.argument_key]) : undefined;
    if (mode === 'adjacent' && (!key || !byArguments.has(key))) byArguments.clear();
    const existing = key === undefined ? undefined : byArguments.get(key);
    if (existing) existing.rows.push(row);
    else {
      const group = { id: firstInvocationId(row), rows: [row] };
      groups.push(group);
      if (key !== undefined) byArguments.set(key, group);
    }
  }
  return groups;
}

/**
 * Group operations in invocation order, preserving Shell evidence and identity.
 * A read of or an input to a command is a row of that command, so each row of the Shell
 * presenter is in the group of `shell`; other rows group by exact operation.
 * Canonical labels win; otherwise use the first nonblank presentation headline,
 * falling back to the operation name when no member has one.
 */
export function operationGroups(rows: readonly ActivityRow[], mode: 'all' | 'adjacent' = 'all'): OperationGroup[] {
  const labels: Readonly<Record<string, string>> =
    activitySchema.$defs.row.properties.operation['x-vis-group-labels'];
  const groups: [string, ActivityRow[]][] = [];
  const byOperation = new Map<string, ActivityRow[]>();
  for (const row of inSequence(rows)) {
    const operation =
      row.presenter === 'shell' ? 'shell' : (languageKind(row) ?? row.operation);
    const members = byOperation.get(operation);
    if (members) members.push(row);
    else {
      const rows = [row];
      groups.push([operation, rows]);
      if (mode === 'adjacent') byOperation.clear();
      byOperation.set(operation, rows);
    }
  }
  return groups.map(([operation, members]) => Object.hasOwn(LANGUAGE_GROUPS, operation) ? {
    id: firstInvocationId(members[0]),
    label: languageLabel(operation as LanguageKind, members),
    rows: members,
    language: operation as LanguageKind,
  } : ({
    id: firstInvocationId(members[0]),
    label: Object.hasOwn(labels, operation)
      ? labels[operation]
      : (members.find((row) => optionalText(row.presentation?.headline))?.presentation?.headline ??
        operation),
    rows: members,
  }));
}
function record(value: unknown): Record<string, unknown> | null {
  return value !== null && typeof value === 'object' && !Array.isArray(value)
    ? (value as Record<string, unknown>)
    : null;
}

function hasExactKeys(
  value: Record<string, unknown>,
  required: readonly string[],
  optional: readonly string[] = [],
): boolean {
  const allowed = new Set([...required, ...optional]);
  return (
    required.every((key) => Object.prototype.hasOwnProperty.call(value, key)) &&
    Object.keys(value).every((key) => allowed.has(key))
  );
}

function text(value: unknown): string {
  return typeof value === 'string' ? value : '';
}

function optionalText(value: unknown): string | undefined {
  return typeof value === 'string' && value.trim() !== '' ? value : undefined;
}

export const ACTIVITY_PRESENTERS = activitySchema.$defs.presenter.enum as readonly ActivityPresenter[];
export const ACTIVITY_SIGNALS = activitySchema.$defs.signal.enum as readonly ActivitySignal[];
export const ACTIVITY_STATES = activitySchema.$defs.state.enum as readonly ActivityState[];
/** A check's own outcome, which can fail inside a call that itself succeeded. */
export const ACTIVITY_VERDICTS = activitySchema.$defs.verdict.enum as readonly ActivityVerdict[];
/**
 * How a row's own words are to be READ. Absent means literal: a path, a glob or a command
 * must never be re-read as markup, so the engine DECLARES the format per field and the
 * renderer never guesses it from the characters.
 */
export const ACTIVITY_TEXT_FORMATS = activitySchema.$defs.text_format
  .enum as readonly ActivityTextFormat[];

export type ActivityPresenter =
  | 'generic'
  | 'shell'
  | 'tests'
  | 'patch'
  | 'observation'
  | 'lint'
  | 'repl'
  | 'format'
  | 'list';
export type ActivityTextFormat = 'inline' | 'markdown';
export type ActivitySignal = 'generic' | 'observation' | 'mutation' | 'verification' | 'external';
export type ActivityState = 'idle' | 'running' | 'succeeded' | 'failed' | 'cancelled';
export type ActivityVerdict = 'passed' | 'failed';

export interface ActivityResource {
  type: string;
  id: string;
}

export interface ActivityTextEvidence {
  kind: 'arguments' | 'result' | 'error';
  text: string;
}

export interface ActivityDiffLine {
  kind: 'header' | 'hunk' | 'context' | 'addition' | 'deletion';
  text: string;
  is_redacted?: true;
}

export interface ActivityDiffEvidence {
  kind: 'diff';
  text: string;
  lines: ActivityDiffLine[];
  additions: number;
  deletions: number;
  modifications: number;
  is_truncated: boolean;
  is_redacted: boolean;
}

export type ActivityEvidence = ActivityTextEvidence | ActivityDiffEvidence;

export type ActivityContent =
  | { type: 'heading' | 'text' | 'markdown'; text: string }
  | ({ type: 'code'; text: string; language?: string } & CodeLines)
  | { type: 'diff'; text: string; language?: string }
  | ({ type: 'tally' } & TallyDetail)
  | { type: 'compare'; rows: CompareRow[] }
  | { type: 'steps'; steps: Array<Omit<LiveStep, 'value'> & { value?: number | null }> }
  | { type: 'badge'; badges: Array<Omit<LiveBadge, 'tone'> & Partial<Pick<LiveBadge, 'tone'>>> }
  | { type: 'table'; columns: string[]; rows: string[][]; paths?: string[] }
  | {
      type: 'image' | 'video' | 'audio' | 'file';
      attachment_id: string;
      label: string;
    }
  | { type: 'progress'; label: string; value?: number; total?: number }
  | {
      type: 'terminal';
      command: string[];
      lines: ActivityTerminalLine[];
      omitted_lines?: number;
      exit?: number;
    };

export interface ActivityTerminalLine {
  text: string;
  stream: 'stdout' | 'stderr';
}

function validTerminalLine(value: unknown): boolean {
  const line = record(value);
  return (
    !!line &&
    hasExactKeys(line, ['text', 'stream']) &&
    typeof line.text === 'string' &&
    [...line.text].length <= TERMINAL_LIMIT.properties.lines.items.properties.text.maxLength &&
    !/[\u0000-\u0008\u000a-\u001f\u007f\u2028\u2029]/.test(line.text) &&
    (line.stream === 'stdout' || line.stream === 'stderr')
  );
}

function validTerminal(b: Record<string, unknown>): boolean {
  const { command, lines } = TERMINAL_LIMIT.properties;
  return (
    hasExactKeys(b, ['type', 'command', 'lines'], ['omitted_lines', 'exit']) &&
    Array.isArray(b.command) &&
    b.command.length > 0 &&
    b.command.length <= command.maxItems &&
    b.command.every(
      (stage) =>
        typeof stage === 'string' && stage !== '' && [...stage].length <= command.items.maxLength,
    ) &&
    Array.isArray(b.lines) &&
    b.lines.length <= lines.maxItems &&
    b.lines.every(validTerminalLine) &&
    (b.omitted_lines === undefined ||
      (Number.isInteger(b.omitted_lines) && (b.omitted_lines as number) >= 0)) &&
    (b.exit === undefined || Number.isInteger(b.exit))
  );
}

/** Closed, lossless content grammar shared with activity.json. Never accept markup as HTML. */
function activityContentFromWire(value: unknown): ActivityContent[] | null {
  if (!Array.isArray(value)) return null;
  const string = (v: unknown, max = 256): v is string =>
    typeof v === 'string' && [...v].length <= max;
  for (const item of value) {
    const b = record(item);
    if (!b) return null;
    switch (b.type) {
      case 'heading':
      case 'text':
      case 'markdown':
        if (!hasExactKeys(b, ['type', 'text']) || typeof b.text !== 'string') return null;
        break;
      case 'tally':
        if (!hasExactKeys(b, ['type', 'segments'], ['total']) || !validTally(b)) return null;
        break;
      case 'compare':
        if (!hasExactKeys(b, ['type', 'rows']) || !validCompareRows(b.rows)) return null;
        break;
      case 'steps':
      case 'badge': {
        const steps = b.type === 'steps';
        const key = steps ? 'steps' : 'badges';
        const items = b[key];
        const { minItems, maxItems } = CONTENT_LIMITS[b.type];
        if (!hasExactKeys(b, ['type', key]) || !Array.isArray(items) ||
          items.length < minItems || items.length > maxItems) return null;
        if (!items.every((item) => {
          const detail = record(item);
          const nonblank = (v: unknown) => typeof v === 'string' && v.trim() !== '';
          return detail && hasExactKeys(detail, steps ? ['id', 'label', 'tone'] : ['id', 'label'],
            steps ? ['detail', 'value'] : ['tone']) && nonblank(detail.id) && nonblank(detail.label) &&
            ((detail.tone === undefined && !steps) || isViewTone(detail.tone)) &&
            (detail.detail === undefined || nonblank(detail.detail)) &&
            (detail.value == null || (typeof detail.value === 'number' && detail.value >= 0 && detail.value <= 1));
        })) return null;
        break;
      }
      case 'code':
      case 'diff':
        if (
          !hasExactKeys(b, ['type', 'text'], b.type === 'code' ? ['language', 'start_line', 'marks'] : ['language']) ||
          (b.type === 'code' && !validCodeLines(b)) ||
          typeof b.text !== 'string' ||
          (b.language !== undefined && !string(b.language))
        )
          return null;
        break;
      case 'table':
        if (
          !hasExactKeys(b, ['type', 'columns', 'rows'], ['paths']) ||
          !Array.isArray(b.columns) ||
          !b.columns.length ||
          !b.columns.every((c) => typeof c === 'string') ||
          !Array.isArray(b.rows)
        )
          return null;
        {
          const width = b.columns.length;
          if (
            !b.rows.every(
              (row) =>
                Array.isArray(row) &&
                row.length === width &&
                row.every((c) => typeof c === 'string'),
            )
          )
            return null;
          if (
            b.paths !== undefined &&
            (!Array.isArray(b.paths) ||
              b.paths.length !== b.rows.length ||
              !b.paths.every((p) => typeof p === 'string'))
          )
            return null;
        }
        break;
      case 'image':
      case 'video':
      case 'audio':
      case 'file':
        if (
          !hasExactKeys(b, ['type', 'attachment_id', 'label']) ||
          !string(b.attachment_id) ||
          !b.attachment_id.trim() ||
          !string(b.label)
        )
          return null;
        break;
      case 'progress':
        if (!hasExactKeys(b, ['type', 'label'], ['value', 'total']) || !string(b.label))
          return null;
        if (b.value !== undefined || b.total !== undefined) {
          if (
            typeof b.value !== 'number' ||
            !Number.isFinite(b.value) ||
            typeof b.total !== 'number' ||
            !Number.isFinite(b.total) ||
            b.value < 0 ||
            b.total <= 0 ||
            b.value > b.total
          )
            return null;
        }
        break;
      case 'terminal':
        if (!validTerminal(b)) return null;
        break;
      default:
        return null;
    }
  }
  return value as ActivityContent[];
}

export interface ActivitySection {
  headline: string;
  trail?: string[];
  summary: string;
  summary_format?: ActivityTextFormat;
  content: ActivityContent[];
}

export interface ActivityPresentation extends ActivitySection {
  sections?: ActivitySection[];
  handle_id?: string;
  verdict?: ActivityVerdict;
  /** One line that says what the work produced, shown after the headline. */
  outcome?: string;
  /** Quiet context, such as a working directory and an exit code. */
  aside?: string;
}

function validHandleId(value: unknown): value is string {
  if (typeof value !== 'string' || value.trim() === '') return false;
  return (
    Array.from(value).length <= HANDLE_LIMIT.maxLength &&
    new TextEncoder().encode(value).length <= HANDLE_LIMIT['x-vis-max-bytes'] &&
    !/[\x00-\x1f\x7f\u2028\u2029]/u.test(value)
  );
}

const singleLine = (value: unknown): value is string =>
  typeof value === 'string' && !/[\u0000-\u001f\u007f\u2028\u2029]/.test(value);

function activityPresentationFromWire(value: unknown): ActivityPresentation | null {
  const raw = record(value);
  if (
    !raw ||
    (raw.handle_id !== undefined && !validHandleId(raw.handle_id)) ||
    (raw.verdict !== undefined && !activityEnum(raw.verdict, ACTIVITY_VERDICTS)) ||
    (raw.outcome !== undefined && !singleLine(raw.outcome)) ||
    (raw.aside !== undefined && (!singleLine(raw.aside) || !raw.aside))
  ) return null;
  const sections = raw.sections === undefined ? [] : raw.sections;
  if (!Array.isArray(sections)) return null;
  for (const candidate of [raw, ...sections]) {
    const section = record(candidate);
    if (!section || !singleLine(section.headline) || !section.headline || !singleLine(section.summary) ||
        (section.trail !== undefined && (!Array.isArray(section.trail) ||
          !section.trail.every((name) => singleLine(name) && name.length > 0))) ||
        (section.summary_format !== undefined &&
          !ACTIVITY_TEXT_FORMATS.includes(section.summary_format as ActivityTextFormat)) ||
        !activityContentFromWire(section.content)) return null;
  }
  return value as ActivityPresentation;
}

export interface ActivityRow {
  id: string;
  sequence: number;
  operation: string;
  presenter: ActivityPresenter;
  signal: ActivitySignal;
  state: ActivityState;
  summary: string;
  summary_format?: ActivityTextFormat;
  argument_key?: string;
  handle_id?: string;
  read_key?: string;
  group_token?: string;
  duration_ms?: number;
  result_summary?: string;
  result_format?: ActivityTextFormat;
  error_summary?: string;
  resources: ActivityResource[];
  evidence: ActivityEvidence[];
  children?: ActivityRow[];
  is_truncated?: boolean;
  fallback?: { headline: string; object?: string };
  presentation?: ActivityPresentation;
}

export interface ActivityHistory {
  id: string;
  revision: number;
  total: number;
  after: number;
  next_after: number | null;
}

/** One form's current window, or a complete inline historical receipt. */
export interface ActivityProjection {
  history?: ActivityHistory;
  state: ActivityState;
  counts: Record<'running' | 'succeeded' | 'failed' | 'cancelled', number>;
  rows: ActivityRow[];
}

/** Merge display receipts without replacing their source histories or mutating wire data. */
export function mergeActivity(activities: readonly ActivityProjection[]): ActivityProjection {
  // Scope even the first receipt: appending another form must not change its row IDs.
  const counts = { running: 0, succeeded: 0, failed: 0, cancelled: 0 };
  const rows: ActivityRow[] = [];
  const scopedRow = (row: ActivityRow, scope: number, sequence = row.sequence): ActivityRow => ({
    ...row,
    id: `${scope}:${row.id}`,
    sequence,
    ...(row.children ? { children: row.children.map((child) => scopedRow(child, scope)) } : {}),
  });
  activities.forEach((activity, index) => {
    for (const key of Object.keys(counts) as Array<keyof typeof counts>)
      counts[key] += activity.counts[key];
    for (const row of inSequence(activity.rows)) {
      rows.push(scopedRow(row, index, rows.length));
    }
  });
  const state =
    (['running', 'failed', 'cancelled', 'succeeded'] as const).find((state) =>
      activities.some((activity) => activity.state === state),
    ) ?? 'idle';
  return { state, counts, rows };
}

/** Calls that succeeded but whose check failed, such as a test run with failures. */
export function failedVerdicts(activity: ActivityProjection): number {
  const count = (rows: readonly ActivityRow[]): number =>
    rows.reduce(
      (total, row) =>
        total +
        (row.state === 'succeeded' && row.presentation?.verdict === 'failed' ? 1 : 0) +
        count(row.children ?? []),
      0,
    );
  return count(activity.rows);
}

/**
 * Close every invocation a snapshot still reports running, as the engine's
 * `settle-running` does when the enclosing evaluation ends. A snapshot taken before
 * that settlement can outlive its form, and a finished step must not count work
 * that nothing is doing any more. Returns the same object when nothing is running.
 */
export function settleActivity(
  activity: ActivityProjection,
  outcome: 'failed' | 'cancelled',
): ActivityProjection {
  const running = activity.counts.running;
  if (running === 0) return activity;
  const settleRow = (row: ActivityRow): ActivityRow => {
    const next = { ...row, ...(row.children ? { children: row.children.map(settleRow) } : {}) };
    if (row.state !== 'running') return next;
    // This local repair has no terminal receipt. Do not present an old running headline.
    delete next.fallback;
    return { ...next, state: outcome };
  };
  return {
    ...activity,
    state: outcome,
    counts: { ...activity.counts, running: 0, [outcome]: activity.counts[outcome] + running },
    rows: activity.rows.map(settleRow),
  };
}

/** Text as a failure comparison sees it: no truncation marker, no path directories, one space. */
function errorComparable(text: string): string {
  return text
    .replace(/\n… truncated\s*$/, '')
    .replace(/\S*\//g, '')
    .replace(/\s+/g, ' ')
    .trim();
}

/**
 * A failed step's content without the blocks that only repeat its error (#376). The error
 * box already shows that text, so a text, code or markdown block contained in it is
 * dropped, and so is a heading left with nothing under it. The engine shortens paths in
 * the error, not in the authored content, so path directories do not count.
 */
export function activityContentWithoutError(
  content: ActivityContent[],
  error: string | undefined,
): ActivityContent[] {
  const said = errorComparable(error ?? '');
  if (!said) return content;
  const repeats = (block: ActivityContent) => {
    if (!['text', 'code', 'markdown'].includes(block.type) || !('text' in block)) return false;
    const text = errorComparable(block.text);
    return text !== '' && said.includes(text);
  };
  const dropped = new Set(content.flatMap((block, index) => (repeats(block) ? [index] : [])));
  if (dropped.size === 0) return content;
  const orphan = (index: number) => {
    const next = content.findIndex((block, at) => at > index && block.type === 'heading');
    const under = Array.from(
      { length: (next === -1 ? content.length : next) - index - 1 },
      (_, offset) => index + 1 + offset,
    );
    return under.length > 0 && under.every((at) => dropped.has(at));
  };
  return content.filter(
    (block, index) => !dropped.has(index) && !(block.type === 'heading' && orphan(index)),
  );
}

/** Copy retained invocations, not the visible grouping or viewport. Never include identity keys. */
export function activityCopyText(activity: ActivityProjection): string {
  const contentText = (block: ActivityContent): string => {
    if ('text' in block) return block.text;
    if (block.type === 'tally') {
      // Copy every count, also a zero, as the engine does (activity-copy.json).
      const counts = block.segments.map(({ count, label }) => `${count} ${label}`).join(' · ');
      return block.total === undefined ? counts : `${counts} (${tallySum(block.segments)} of ${block.total})`;
    }
    if (block.type === 'compare') return block.rows.map((row) => `${row.label}: ${row.text}`).join('\n');
    if (block.type === 'steps') return block.steps.map((step) =>
      `${step.label}: ${step.tone}${step.detail ? ` · ${step.detail}` : ''}`).join('\n');
    if (block.type === 'badge') return block.badges.map((badge) => badge.label).join(' · ');
    if (block.type === 'table')
      return [block.columns, ...block.rows].map((row) => row.join('\t')).join('\n');
    if (block.type === 'terminal')
      return [
        `$ ${block.command.join(' ')}`,
        ...(block.omitted_lines ? [`… ${block.omitted_lines} earlier lines`] : []),
        ...block.lines.map((line) => line.text),
      ].join('\n');
    if (block.type === 'progress')
      return `${block.label}${block.value === undefined ? '' : `: ${block.value}/${block.total}`}`;
    return `${block.type}: ${block.label} (${block.attachment_id})`;
  };
  const rowText = (row: ActivityRow, depth: number): string => {
    const indent = '  '.repeat(depth);
    const lines = [
      `${indent}${row.operation} [${row.state}]${row.duration_ms === undefined ? '' : ` (${row.duration_ms}ms)`}`,
    ];
    const add = (text?: string) => {
      if (text?.trim()) lines.push(...text.split('\n').map((line) => `${indent}  ${line}`));
    };
    add(row.summary);
    if (row.result_summary) add(`Result: ${row.result_summary}`);
    if (row.error_summary) add(`Error: ${row.error_summary}`);
    for (const resource of row.resources) add(`${resource.type}: ${resource.id}`);
    for (const evidence of row.evidence) {
      const parts = [`${evidence.kind}:\n${evidence.text}`];
      if (evidence.kind === 'diff') {
        for (const line of evidence.lines)
          parts.push(
            `${line.kind === 'addition' ? '+' : line.kind === 'deletion' ? '-' : line.kind === 'context' ? ' ' : ''}${line.text}`,
          );
        if (evidence.is_truncated) parts.push('Diff truncated');
        if (evidence.is_redacted) parts.push('Diff redacted');
      }
      add(parts.join('\n'));
    }
    if (row.presentation) {
      const sections: Array<ActivitySection & Pick<ActivityPresentation, 'aside' | 'outcome'>> = [
        row.presentation,
        ...(row.presentation.sections ?? []),
      ];
      for (const section of sections) {
        add([...(section.trail ?? []), section.headline].join(' › '));
        add(section.summary);
        add(section.aside);
        if (section.outcome) add(`→ ${section.outcome}`);
        section.content.forEach((block) => add(contentText(block)));
      }
    }
    if (row.is_truncated) add('Details truncated');
    for (const child of inSequence(row.children ?? []))
      lines.push('', rowText(child, depth + 1));
    return lines.join('\n');
  };
  const blocks = [
    'ACTIVITY',
    ...inSequence(activity.rows).map((row) => rowText(row, 0)),
  ];
  return blocks.join('\n\n');
}

/** Join gateway exports in form order. Format complete receipts locally if export is unavailable. */
export async function activityHistoryCopyText(
  activities: readonly ActivityProjection[],
  exportText: ((id: string, revision: number, signal: AbortSignal) => Promise<string>) | undefined,
  signal: AbortSignal,
): Promise<string> {
  const sections = ['ACTIVITY'];
  const append = async (activity: ActivityProjection) => {
    signal.throwIfAborted();
    const history = activity.history;
    const missing = history && (history.after > 0 || history.next_after !== null);
    let text: string | undefined;
    if (history && exportText) {
      try {
        text = await exportText(history.id, history.revision, signal);
      } catch (cause) {
        signal.throwIfAborted();
        if (missing) throw cause;
      }
    } else if (missing) {
      throw new Error('Reconnect to copy the complete activity history.');
    }
    // Each export includes its own header. Keep one header for the whole band.
    sections.push((text ?? activityCopyText(activity)).slice('ACTIVITY'.length));
  };
  // Read one export at a time. Stop on failure without starting later transfers.
  let pending = Promise.resolve();
  for (const activity of activities) pending = pending.then(() => append(activity));
  await pending;
  signal.throwIfAborted();
  return sections.join('');
}

function activityEnum<T extends string>(value: unknown, values: readonly T[]): T | null {
  const candidate = text(value);
  return values.includes(candidate as T) ? (candidate as T) : null;
}

function activityCount(value: unknown): number | null {
  return typeof value === 'number' && Number.isInteger(value) && value >= 0 ? value : null;
}

function activityResourceFromWire(value: unknown): ActivityResource | null {
  const raw = record(value);
  if (!raw || !hasExactKeys(raw, ['type', 'id'])) return null;
  const type = optionalText(raw.type);
  const id = optionalText(raw.id);
  return type && id ? { type, id } : null;
}

function activityEvidenceFromWire(value: unknown): ActivityEvidence | null {
  const raw = record(value);
  if (!raw) return null;
  const kind = activityEnum(raw.kind, ['arguments', 'result', 'error', 'diff'] as const);
  if (!kind || typeof raw.text !== 'string') return null;
  const evidenceText = raw.text;
  if (kind !== 'diff') {
    return hasExactKeys(raw, ['kind', 'text']) ? { kind, text: evidenceText } : null;
  }
  if (
    !hasExactKeys(raw, [
      'kind',
      'text',
      'lines',
      'additions',
      'deletions',
      'modifications',
      'is_truncated',
      'is_redacted',
    ])
  ) {
    return null;
  }

  const rawLines = Array.isArray(raw.lines) ? raw.lines : null;
  const additions = activityCount(raw.additions);
  const deletions = activityCount(raw.deletions);
  const modifications = activityCount(raw.modifications);
  if (
    !rawLines ||
    additions === null ||
    deletions === null ||
    modifications === null ||
    typeof raw.is_truncated !== 'boolean' ||
    typeof raw.is_redacted !== 'boolean'
  )
    return null;
  const parsedLines = rawLines.map((line): ActivityDiffLine | null => {
    const entry = record(line);
    if (!entry || !hasExactKeys(entry, ['kind', 'text'], ['is_redacted'])) {
      return null;
    }
    const lineKind = activityEnum(entry.kind, [
      'header',
      'hunk',
      'context',
      'addition',
      'deletion',
    ] as const);
    if (
      !lineKind ||
      typeof entry.text !== 'string' ||
      (entry.is_redacted !== undefined && entry.is_redacted !== true)
    )
      return null;
    return {
      kind: lineKind,
      text: entry.text,
      ...(entry.is_redacted === true ? { is_redacted: true as const } : {}),
    };
  });
  if (parsedLines.some((line) => line === null)) return null;
  return {
    kind,
    text: evidenceText,
    lines: parsedLines as ActivityDiffLine[],
    additions,
    deletions,
    modifications,
    is_truncated: raw.is_truncated,
    is_redacted: raw.is_redacted,
  };
}

function activityRowFromWire(value: unknown, depth = 0): ActivityRow | null {
  const shape = rowSchema(depth);
  const raw = record(value);
  if (!shape || !raw || !hasExactKeys(raw, shape.required, Object.keys(shape.properties))) {
    return null;
  }
  const id = optionalText(raw.id);
  const sequence = activityCount(raw.sequence);
  const operation = optionalText(raw.operation);
  const presenter = activityEnum(raw.presenter === 'bash' ? 'shell' : raw.presenter, ACTIVITY_PRESENTERS);
  const signal = activityEnum(raw.signal, ACTIVITY_SIGNALS);
  const state = activityEnum(raw.state, ACTIVITY_STATES);
  const resourcesRaw = Array.isArray(raw.resources) ? raw.resources : null;
  const evidenceRaw = Array.isArray(raw.evidence) ? raw.evidence : null;
  const resources = resourcesRaw
    ? resourcesRaw
        .map(activityResourceFromWire)
        .filter((item): item is ActivityResource => item !== null)
    : null;
  const evidence = evidenceRaw
    ? evidenceRaw
        .map(activityEvidenceFromWire)
        .filter((item): item is ActivityEvidence => item !== null)
    : null;
  const handleId = raw.handle_id === undefined ? undefined : optionalText(raw.handle_id);
  const groupToken = raw.group_token === undefined ? undefined : optionalText(raw.group_token);
  const argumentKey =
    typeof raw.argument_key === 'string' &&
    raw.argument_key.length === 64 &&
    /^[0-9a-f]{64}$/.test(raw.argument_key)
      ? raw.argument_key
      : undefined;
  const readKey =
    typeof raw.read_key === 'string' &&
    raw.read_key.length === 64 &&
    /^[0-9a-f]{64}$/.test(raw.read_key)
      ? raw.read_key
      : undefined;
  const duration = raw.duration_ms === undefined ? undefined : activityCount(raw.duration_ms);
  const resultSummary = typeof raw.result_summary === 'string' ? raw.result_summary : undefined;
  const errorSummary = typeof raw.error_summary === 'string' ? raw.error_summary : undefined;
  const summaryFormat =
    raw.summary_format === undefined
      ? undefined
      : activityEnum(raw.summary_format, ACTIVITY_TEXT_FORMATS);
  const resultFormat =
    raw.result_format === undefined
      ? undefined
      : activityEnum(raw.result_format, ACTIVITY_TEXT_FORMATS);
  const childrenRaw =
    raw.children === undefined
      ? undefined
      : Array.isArray(raw.children) && raw.children.length > 0
        ? raw.children
        : null;
  const children = childrenRaw?.map((child) => activityRowFromWire(child, depth + 1));
  const fallback = record(raw.fallback);
  const fallbackHeadline = optionalText(fallback?.headline);
  const fallbackObject = optionalText(fallback?.object);
  const presentation =
    raw.presentation === undefined ? undefined : activityPresentationFromWire(raw.presentation);
  if (
    !id ||
    sequence === null ||
    !operation ||
    !presenter ||
    !signal ||
    !state ||
    typeof raw.summary !== 'string' ||
    resources === null ||
    resources.length !== resourcesRaw!.length ||
    resources.length > RESOURCE_LIMIT ||
    evidence === null ||
    evidence.length !== evidenceRaw!.length ||
    (raw.handle_id !== undefined && !validHandleId(handleId)) ||
    (raw.group_token !== undefined && groupToken === undefined) ||
    (raw.argument_key !== undefined && argumentKey === undefined) ||
    (raw.read_key !== undefined && readKey === undefined) ||
    duration === null ||
    (raw.result_summary !== undefined && resultSummary === undefined) ||
    (raw.error_summary !== undefined && errorSummary === undefined) ||
    (raw.summary_format !== undefined && !summaryFormat) ||
    (raw.result_format !== undefined && !resultFormat) ||
    (raw.fallback !== undefined &&
      (!fallbackHeadline ||
        (fallback?.object !== undefined && !fallbackObject) ||
        Object.keys(fallback ?? {}).some((key) => key !== 'headline' && key !== 'object'))) ||
    presentation === null ||
    childrenRaw === null ||
    children?.some((child) => child === null) ||
    (raw.is_truncated !== undefined && raw.is_truncated !== true)
  ) {
    return null;
  }
  return {
    id,
    sequence,
    operation,
    presenter,
    signal,
    state,
    summary: raw.summary,
    resources,
    evidence,
    ...(handleId !== undefined ? { handle_id: handleId } : {}),
    ...(groupToken !== undefined ? { group_token: groupToken } : {}),
    ...(argumentKey !== undefined ? { argument_key: argumentKey } : {}),
    ...(readKey !== undefined ? { read_key: readKey } : {}),
    ...(duration !== undefined ? { duration_ms: duration } : {}),
    ...(resultSummary !== undefined ? { result_summary: resultSummary } : {}),
    ...(errorSummary !== undefined ? { error_summary: errorSummary } : {}),
    ...(summaryFormat ? { summary_format: summaryFormat } : {}),
    ...(resultFormat ? { result_format: resultFormat } : {}),
    ...(children ? { children: children as ActivityRow[] } : {}),
    ...(fallbackHeadline
      ? { fallback: { headline: fallbackHeadline, ...(fallbackObject ? { object: fallbackObject } : {}) } }
      : {}),
    ...(presentation ? { presentation } : {}),
    ...(raw.is_truncated === true ? { is_truncated: true } : {}),
  };
}

function activityRowIds(rows: readonly ActivityRow[]): string[] {
  return rows.flatMap((row) => [row.id, ...(row.children ? activityRowIds(row.children) : [])]);
}

export function activityProjectionFromWire(value: unknown): ActivityProjection | null {
  const raw = record(value);
  if (!raw || !hasExactKeys(raw, ['state', 'counts', 'rows'], ['history'])) return null;
  const history = raw.history === undefined ? undefined : record(raw.history);
  if (
    raw.history !== undefined &&
    (!history ||
      !hasExactKeys(history, ['id', 'revision', 'total', 'after', 'next_after']) ||
      typeof history.id !== 'string' ||
      !/^[0-9a-f]{8}(?:-[0-9a-f]{4}){3}-[0-9a-f]{12}$/i.test(history.id) ||
      [history.revision, history.total, history.after].some(
        (value) => activityCount(value) === null,
      ) ||
      (history.next_after !== null &&
        (activityCount(history.next_after) === null ||
          Number(history.next_after) <= Number(history.after))))
  )
    return null;
  const state = activityEnum(raw.state, ACTIVITY_STATES);
  const countsRaw = record(raw.counts);
  if (
    !state ||
    !countsRaw ||
    !hasExactKeys(countsRaw, ['running', 'succeeded', 'failed', 'cancelled']) ||
    !Array.isArray(raw.rows)
  ) {
    return null;
  }
  const counts = {
    running: activityCount(countsRaw.running),
    succeeded: activityCount(countsRaw.succeeded),
    failed: activityCount(countsRaw.failed),
    cancelled: activityCount(countsRaw.cancelled),
  };
  const parsedRows = raw.rows.map((row) => activityRowFromWire(row));
  const rows = parsedRows as ActivityRow[];
  const ids = parsedRows.some((row) => row === null) ? [] : activityRowIds(rows);
  if (
    Object.values(counts).some((amount) => amount === null) ||
    parsedRows.some((row) => row === null) ||
    new Set(ids).size !== ids.length
  ) {
    return null;
  }
  return {
    ...(history ? { history: history as unknown as ActivityHistory } : {}),
    state,
    counts: counts as ActivityProjection['counts'],
    rows,
  };
}

// A stream of `block.activity` events sends a form's receipt whole once. Each later
// event of that form carries `row_ids`, every row id in order, and only the rows that
// changed since the previous event of that form on the same stream. The gateway and
// this decoder keep that state per connection, so a reconnect starts with whole receipts.
// The rules mirror the stream rules in `contract/schema/activity.json`.

const ACTIVITY_STREAM_FORM_LIMIT = 256;

type ActivityStreamForm = { turn: string; rows: Map<string, unknown> };

function streamRecord(value: unknown): Record<string, unknown> | null {
  return value && typeof value === 'object' && !Array.isArray(value)
    ? (value as Record<string, unknown>)
    : null;
}

function activityStreamRows(activity: Record<string, unknown>): Map<string, unknown> | null {
  const rows = activity.rows;
  if (!Array.isArray(rows)) return null;
  const byId = new Map<string, unknown>();
  for (const row of rows) {
    const id = streamRecord(row)?.id;
    if (typeof id !== 'string' || byId.has(id) || id === '') return null;
    byId.set(id, row);
  }
  return byId;
}

/**
 * A decoder for ONE SSE connection. It turns a compact `block.activity` event back
 * into the whole receipt, without `row_ids`, and passes every other event unchanged.
 * `terminalTypes` are the event types that end a turn.
 */
export function activityStreamDecoder(
  terminalTypes: ReadonlySet<string>,
): (event: Record<string, unknown>) => Record<string, unknown> {
  let forms = new Map<string, ActivityStreamForm>();
  return (event) => {
    const turn = JSON.stringify([event.session_id ?? null, event.turn_id ?? null]);
    const activity = streamRecord(event.activity);
    if (event.type !== 'block.activity' || !activity) {
      if (typeof event.type === 'string' && terminalTypes.has(event.type)) {
        forms = new Map([...forms].filter(([, form]) => form.turn !== turn));
      }
      return event;
    }
    const key = JSON.stringify([
      event.session_id ?? null,
      event.turn_id ?? null,
      event.iteration ?? null,
      event.form_index ?? null,
    ]);
    const changed = activityStreamRows(activity);
    let decoded = event;
    if (Array.isArray(event.row_ids) && changed) {
      const known = new Map([...(forms.get(key)?.rows ?? []), ...changed]);
      const { row_ids: rowIds, ...rest } = event;
      decoded = {
        ...rest,
        activity: {
          ...activity,
          rows: (rowIds as unknown[]).flatMap((id) =>
            typeof id === 'string' && known.has(id) ? [known.get(id)] : [],
          ),
        },
      };
    }
    const rows = activityStreamRows(streamRecord(decoded.activity) ?? {});
    if (rows) {
      if (forms.size >= ACTIVITY_STREAM_FORM_LIMIT) forms = new Map();
      forms.set(key, { turn, rows });
    } else {
      forms.delete(key);
    }
    return decoded;
  };
}
