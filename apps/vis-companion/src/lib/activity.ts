/**
 * ACTIVITY — WHAT ONE FORM DID, as data.
 *
 * A form's execution leaves two different traces, and this module owns the
 * second one. `result` and `stdout` are what the block RETURNED and PRINTED,
 * read by the model; Activity is the bounded, human-facing chronology of the
 * tool calls that produced them, and never enters the model's context.
 *
 * It is NOT a Live View. It is part of its step block, running or settled.
 * `ActivityPanel` paints it — the Live View rail shares some body components, but
 * not the Activity lifecycle.
 */
import type {
  ActivityContent,
  ActivityPresentation,
  ActivityProjection,
  ActivityRow,
  ActivitySection,
} from './wire.generated';
import { tallySum } from './view-detail';
import activitySchema from '../../../../contract/schema/activity.json';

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

/** The one name of each file operation, and the verbs that receipts have for it. */
const OPERATION_NAMES = new Map<string, { name: string; verbs: readonly string[] }>([
  ['patch', { name: 'Patch', verbs: ['Edited', 'Editing', 'Patched', 'Patching'] }],
  ['grep', { name: 'Search', verbs: ['Searched', 'Searching'] }],
  ['cat', { name: 'Read', verbs: ['Reading'] }],
  ['ls', { name: 'List', verbs: ['Listed', 'Listing'] }],
]);

/** The headline of a receipt. An operation keeps one name in every state. A failure keeps its own words. */
export function receiptHeadline(row: ActivityRow): string | undefined {
  const headline = row.presentation?.headline ?? row.fallback?.headline;
  const operation = OPERATION_NAMES.get(row.operation);
  const words = headline?.trim();
  return operation && words && (words === row.operation || operation.verbs.includes(words)) ? operation.name : headline;
}

/** The name of a step, also without a receipt: `List` and `Read`, never `ls` and `cat`. */
export function stepName(row: ActivityRow): string {
  return receiptHeadline(row) || OPERATION_NAMES.get(row.operation)?.name || row.operation;
}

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

/** The title of a test run: its own headline, else its language. */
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
      : (members.find((row) => row.presentation?.headline.trim())?.presentation?.headline ??
        operation),
    rows: members,
  }));
}

/** Keep a long first target visible with an ellipsis. Reserve the exact suffix for each prefix. */
export function visibleTargets(names: readonly string[], fits: (text: string, count: number) => boolean): number {
  if (names.length <= 1 || fits(names.join(', '), names.length)) return names.length;
  let prefix = names[0];
  for (let index = 1; index < names.length - 1; index++) {
    prefix += ', ' + names[index];
    if (!fits(prefix + ' +' + (names.length - index - 1), index + 1)) return index;
  }
  return names.length - 1;
}

/** The digest follows the first running row, or the last row once work settles. */
export function preferRunningRow(current: ActivityRow | undefined, next: ActivityRow): ActivityRow {
  return current?.state === 'running' ? current : next;
}

/** Merge display receipts without mutating wire data. */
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
 * that nothing is doing any more. `idle` is for work without a known end; it is not counted.
 * Returns the same object when nothing is running.
 */
export function settleActivity(
  activity: ActivityProjection,
  outcome: 'failed' | 'cancelled' | 'idle',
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
    counts: { ...activity.counts, running: 0,
      ...(outcome === 'idle' ? {} : { [outcome]: activity.counts[outcome] + running }) },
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
  content: ActivityContent[number][],
  error: string | undefined,
): ActivityContent[number][] {
  const said = errorComparable(error ?? '');
  if (!said) return content;
  const repeats = (block: ActivityContent[number]) => {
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
  const contentText = (block: ActivityContent[number]): string => {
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
    if (block.type === 'shell')
      return [
        `$ ${block.command.join(' ')}`,
        ...(block.omitted_lines ? [`… ${block.omitted_lines} earlier lines`] : []),
        ...block.output.map((part) => part.text),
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

const declarationWords = new Set(['function', 'fn', 'class', 'const', 'interface', 'type', 'def', 'struct']);
const modifiers = new Set(['export', 'pub', 'crate', 'async']);
const searchName = /[\p{L}_][\p{L}\p{N}_-]*(?:(?:::|\.)[\p{L}_][\p{L}\p{N}_-]*)*/gu;

/** Read literal targets without executing the supplied expression. */
function searchTerms(query: string) {
  const pattern = query.trim();
  const cleaned = pattern
    .replace(/\(\?[imsU-]+\)|\[(?:\\.|[^\]\\])*\]|\{\d+(?:,\d*)?\}/g, ' ')
    .replace(/\\[pP]\{[^}]*\}|\\[bBdDsSwWAzZtnr]|\\\d+/g, ' ')
    .replace(/\\\./g, '.');
  // A wildcard between the keyword and the name is not evidence of a definition.
  const declaration = cleaned.match(/^\^?\s*(?:(?:export|pub|async)\s+)*\(?([a-z|]+)\)?\s+\(?([\p{L}_][\p{L}\p{N}_|]*)/u);
  if (declaration && declaration[1].split('|').every(word => declarationWords.has(word))) {
    return { definition: true, names: declaration[2].split('|').filter(Boolean) };
  }
  if (/^[\p{L}\p{N}_./:@, -]+$/u.test(pattern) && !pattern.includes('..')) {
    return { definition: false, names: [pattern] };
  }
  const words = cleaned.match(searchName) ?? [];
  const targets = words.filter(word => !modifiers.has(word) && !declarationWords.has(word));
  return { definition: false, names: [...new Set(targets.length ? targets : words)] };
}

export function searchCaptionParts(query: string) {
  const { definition, names } = searchTerms(query);
  const prefix = !names.length ? 'Pattern in files' : definition ? 'Definitions of ' : '';
  return { prefix, names };
}

export function searchCaption(query: string): string {
  const { prefix, names } = searchCaptionParts(query);
  return prefix + names.join(', ');
}

/** Give each pattern one representative target in the collapsed group. */
export function searchDescription(queries: string[]) {
  const definitions = new Set<string>();
  const terms = new Set<string>();
  for (const query of queries) {
    const { definition, names } = searchTerms(query);
    const target = definition ? definitions : terms;
    const name = names.find(item => !target.has(item));
    if (name) target.add(name);
  }
  const parts: { prefix: string; names: string[] }[] = [];
  if (definitions.size) parts.push({ prefix: 'Definitions of ', names: [...definitions] });
  if (terms.size) parts.push({ prefix: definitions.size ? ' and mentions of ' : '', names: [...terms] });
  if (!parts.length) parts.push({ prefix: 'Pattern in files', names: [] });
  return parts;
}
