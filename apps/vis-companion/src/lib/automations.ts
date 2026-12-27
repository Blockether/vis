import schema from '../../../../contract/schema/automations.json';
import { timeLabel } from './fleet';
import { homeifyPath } from './path';
import type {
  AutomationsAutomation,
  AutomationsDeliveryInput,
  AutomationsInput,
  AutomationsPatch,
  AutomationsRun,
  AutomationsRunEventType,
  AutomationsTarget,
  AutomationsTrigger,
  AutomationsWebhookFilter,
  AutomationsWebhookTrigger,
} from './wire.generated';

/** A gateway word as a label: "completed" becomes "Completed". A new word still shows. */
export function wordLabel(word: string): string {
  return word.charAt(0).toUpperCase() + word.slice(1);
}

const UNITS: [number, string][] = [
  [86_400, 'day'],
  [3_600, 'hour'],
  [60, 'minute'],
  [1, 'second'],
];

const largestUnit = (seconds: number) =>
  UNITS.find(([candidate]) => seconds % candidate === 0) ?? UNITS[3];

/** "Every 15 minutes", "Every hour": the largest whole unit. */
export function everyLabel(seconds: number): string {
  const [size, unit] = largestUnit(seconds);
  const count = seconds / size;
  return count === 1 ? `Every ${unit}` : `Every ${count} ${unit}s`;
}

/** "1 minute", "365 days": the largest whole unit. */
function durationLabel(seconds: number): string {
  const [size, unit] = largestUnit(seconds);
  const count = seconds / size;
  return `${count} ${unit}${count === 1 ? '' : 's'}`;
}

const SIGNATURES: Record<AutomationsWebhookTrigger['signature'], string> = {
  github: 'GitHub',
  standard: 'Standard Webhooks',
  generic: 'Signed',
  token: 'Token',
};

/** One trigger on one line: "Every hour", "Cron 0 9 * * 1-5 · Europe/Warsaw", "Webhook · GitHub". */
export function triggerLabel(trigger: AutomationsTrigger, now: number = Date.now()): string {
  // A newer gateway can send another kind.
  const kind: string = trigger.kind;
  switch (trigger.kind) {
    case 'cron':
      return [`Cron ${trigger.expression}`.trim(), trigger.timezone].filter(Boolean).join(' · ');
    case 'every':
      return everyLabel(trigger.seconds);
    case 'once':
      return `Once · ${timeLabel(trigger.at, now)}`;
    case 'webhook':
      return `Webhook · ${SIGNATURES[trigger.signature] ?? trigger.signature}`;
    default:
      return wordLabel(kind);
  }
}

/** Where each run sends its prompt, in the words of `automations.json` target modes. */
export function targetLabel(target: AutomationsTarget): string {
  if (target.mode === 'session') return 'Continues one existing session';
  // A newer gateway can send another mode.
  const mode: string = target.mode;
  const root = target.root ? ` in ${homeifyPath(target.root)}` : '';
  switch (target.mode) {
    case 'new':
      return `New session for each run${root}`;
    case 'temporary':
      return `Temporary session for each run${root}, deleted after the run`;
    case 'persistent':
      return `One session for all runs${root}, kept after each run`;
    default:
      return wordLabel(mode);
  }
}

/** How a run tells you that it ended. */
export function deliveryLabel(delivery: AutomationsDeliveryInput): string {
  const ways = [
    delivery.push === false ? null : 'Phone alert',
    delivery.callback ? `Callback to ${delivery.callback.url}` : null,
  ].filter(Boolean);
  return ways.length > 0 ? ways.join(' · ') : 'Only the target session';
}

const REASONS: Record<string, string> = {
  overlap: 'The previous run was still running.',
  queue_full: 'Too many runs were waiting.',
};

/** Why a run was skipped or ended, as a sentence. An unknown reason shows as it is. */
export function runReason(run: AutomationsRun): string | null {
  const reason = run.error ?? run.reason;
  return reason ? (REASONS[reason] ?? reason) : null;
}

/** When a run last moved: finished, else started, else queued. */
export function runMillis(run: AutomationsRun): number {
  return run.finished_at ?? run.started_at ?? run.created_at;
}

/** One list row under the name: state, triggers, next run and last result. */
export function automationSummary(automation: AutomationsAutomation, now: number = Date.now()): string {
  return [
    automation.enabled ? null : 'Paused',
    automation.owner ? `Extension ${automation.owner.extension}` : null,
    automation.triggers.map((trigger) => triggerLabel(trigger, now)).join(', '),
    automation.enabled && automation.next_run_at
      ? `Next ${timeLabel(automation.next_run_at, now)}`
      : null,
    automation.last_run ? `Last ${automation.last_run.status}` : null,
  ]
    .filter(Boolean)
    .join(' · ');
}

const DEFS = schema.$defs;
const HOUR_MS = 3_600_000;
const NAMED_UNITS = [...UNITS].reverse();
const EVERY = DEFS.every_trigger.properties.seconds;
const PROMPT_BYTES = schema['x-vis-limits'].prompt_bytes;

/** The longest name and the most triggers of one automation. */
export const NAME_MAX = DEFS.name.maxLength;
export const TRIGGERS_MAX = DEFS.automation_input.properties.triggers.maxItems;

/** The contract words that `table` has a row for. The generated type of its keys asks for each word. */
const wordsOf = <Word extends string>(table: Record<Word, unknown>, words: readonly string[]): Word[] =>
  words.filter((word): word is Word => Object.hasOwn(table, word));

const KIND_LABELS: Record<AutomationsTrigger['kind'], string> = {
  cron: 'Schedule',
  every: 'Interval',
  once: 'One time',
  webhook: 'Webhook',
};

/** Trigger kinds in contract order. */
export const TRIGGER_KIND_OPTIONS = wordsOf(
  KIND_LABELS,
  [DEFS.cron_trigger, DEFS.every_trigger, DEFS.once_trigger, DEFS.webhook_trigger].map(
    ({ properties }) => properties.kind.const,
  ),
).map((value) => ({ value, label: KIND_LABELS[value] }));

/** In the order of the wizard. */
const KIND_CHOICES: Record<AutomationsTrigger['kind'], { label: string; hint: string }> = {
  every: { label: 'Repeat at an interval', hint: 'For example, every hour or every day.' },
  cron: { label: 'Run at set times', hint: 'For example, at 9:00 on weekdays.' },
  once: { label: 'Run once', hint: 'At one date and time.' },
  webhook: { label: 'Run when a service sends an event', hint: 'GitHub, GitLab or a script calls Vis.' },
};

/** The first question of the wizard: what starts the automation. */
export const TRIGGER_CHOICES = wordsOf(KIND_CHOICES, Object.keys(KIND_CHOICES)).map((value) => ({
  value,
  ...KIND_CHOICES[value],
}));

export const UNIT_OPTIONS = NAMED_UNITS.map(([, unit]) => ({ value: unit, label: `${unit}s` }));

const SIGNATURE_HINTS: Record<AutomationsWebhookTrigger['signature'], string> = {
  github: 'GitHub repositories and organizations.',
  standard: 'Services that follow Standard Webhooks.',
  generic: 'Your own scripts, signed with HMAC.',
  token: 'GitLab, and senders without a signature.',
};

const SIGNATURE_KINDS = wordsOf(SIGNATURES, DEFS.webhook_trigger.properties.signature.enum);

export const SIGNATURE_OPTIONS = SIGNATURE_KINDS.map((kind) => ({
  value: kind,
  label: SIGNATURES[kind],
  hint: SIGNATURE_HINTS[kind],
}));

const TARGET_LABELS: Record<AutomationsTarget['mode'], string> = {
  new: 'New session for each run',
  temporary: 'Temporary session for each run',
  session: 'One existing session',
  persistent: 'One session for all runs',
};

const TARGET_HINTS: Record<AutomationsTarget['mode'], string> = {
  new: 'The session stays in your list.',
  temporary: 'Vis deletes it and keeps the answer.',
  session: 'Each run adds a turn to it.',
  persistent: 'Vis starts it at the first run and keeps it.',
};

export const TARGET_OPTIONS = wordsOf(
  TARGET_LABELS,
  [DEFS.new_target, DEFS.temporary_target, DEFS.persistent_target, DEFS.session_target].map(
    ({ properties }) => properties.mode.const,
  ),
).map((value) => ({ value, label: TARGET_LABELS[value], hint: TARGET_HINTS[value] }));

/** `prompt` sends the prompt as the answer without a model: `deliver_only`. */
export const ANSWER_OPTIONS = [
  { value: 'default', label: 'Machine default model', hint: 'The machine chooses the model.' },
  { value: 'model', label: 'A specific model', hint: 'You give the model name.' },
  {
    value: 'prompt',
    label: 'No model: send the prompt as the answer',
    hint: 'For reminders. No model call.',
  },
];

const RUN_EVENT_LABELS: Record<AutomationsRunEventType, string> = {
  'run.completed': 'Completed',
  'run.failed': 'Failed',
  'run.cancelled': 'Cancelled',
  'run.skipped': 'Skipped',
  'run.unknown': 'Unknown',
};

const RUN_EVENTS = wordsOf(RUN_EVENT_LABELS, DEFS.run_event_type.enum);

export const RUN_EVENT_OPTIONS = RUN_EVENTS.map((event) => ({
  value: event,
  label: RUN_EVENT_LABELS[event],
}));

const FILTER = DEFS.webhook_filter.properties;
const FILTER_TEST_LABELS: Record<string, string> = { in: 'Is one of' };

/** The tests of one payload filter in contract order: equals, contains, in. */
export const FILTER_TEST_OPTIONS = Object.keys(FILTER)
  .filter((test) => test !== 'field')
  .map((test) => ({ value: test, label: FILTER_TEST_LABELS[test] ?? wordLabel(test) }));

/** The most payload filters of one webhook trigger. */
export const FILTERS_MAX = DEFS.webhook_trigger.properties.filters.maxItems;

/** One payload filter as the form edits it. `value` keeps what you typed. */
export interface FilterDraft {
  field: string;
  /** A value of `FILTER_TEST_OPTIONS`. */
  test: string;
  value: string;
}

/** One trigger as the form edits it. The text fields keep what you typed. */
export interface TriggerDraft {
  kind: AutomationsTrigger['kind'];
  /** Interval: the number of `unit`s. */
  count: string;
  unit: string;
  expression: string;
  timezone: string;
  /** Once: the local moment of the date and time field, `YYYY-MM-DDTHH:mm`. */
  at: string;
  signature: AutomationsWebhookTrigger['signature'];
  /** Webhook event names, separated by commas or spaces. */
  events: string;
  /** Webhook payload filters. */
  filters: FilterDraft[];
  /** The saved trigger. The form keeps its exact values, such as the seconds of a one-time trigger. */
  saved: AutomationsTrigger | null;
}

/** The values of the create and edit form. */
export interface AutomationDraft {
  name: string;
  prompt: string;
  triggers: TriggerDraft[];
  target: AutomationsTarget['mode'];
  root: string;
  sessionId: string;
  /** The group of a saved new-session target. The form keeps it but does not show it. */
  spaceId: string;
  push: boolean;
  callbackUrl: string;
  callbackEvents: string[];
  /** A value of `ANSWER_OPTIONS`. */
  answer: string;
  provider: string;
  model: string;
}

/** The IANA time zone of this device. A new cron trigger starts with it. */
export function deviceTimeZone(): string {
  return Intl.DateTimeFormat().resolvedOptions().timeZone ?? '';
}

const pad = (value: number) => String(value).padStart(2, '0');

/** Epoch ms as a local `YYYY-MM-DDTHH:mm` moment, to the minute. */
export function localInput(millis: number): string {
  const date = new Date(millis);
  return `${date.getFullYear()}-${pad(date.getMonth() + 1)}-${pad(date.getDate())}T${pad(
    date.getHours(),
  )}:${pad(date.getMinutes())}`;
}

/** A local `YYYY-MM-DDTHH:mm` moment as epoch ms, or NaN. */
function localMillis(text: string): number {
  const match = /^(\d{4})-(\d{2})-(\d{2})T(\d{2}):(\d{2})(?::(\d{2}))?$/.exec(text);
  return match
    ? new Date(+match[1], +match[2] - 1, +match[3], +match[4], +match[5], +(match[6] ?? 0)).getTime()
    : NaN;
}

type FilterScalar = Exclude<AutomationsWebhookFilter['equals'], undefined>;

/** A JSON scalar that you typed, such as 12, true or "12", else the text itself. */
function scalarValue(text: string): FilterScalar {
  const trimmed = text.trim();
  try {
    const value: unknown = JSON.parse(trimmed);
    if (value === null || ['string', 'number', 'boolean'].includes(typeof value))
      return value as FilterScalar;
  } catch {
    // Plain text, not JSON.
  }
  return trimmed;
}

/** The text of a filter value that `scalarValue` reads back as the same value. */
function scalarText(value: FilterScalar, isListItem = false): string {
  if (typeof value !== 'string') return JSON.stringify(value);
  const isPlain =
    value === value.trim() && scalarValue(value) === value && !(isListItem && value.includes(','));
  return isPlain ? value : JSON.stringify(value);
}

/** Commas separate the values of an `in` test, except inside double quotes. */
function listItems(text: string): string[] {
  return (text.match(/("(?:[^"\\]|\\.)*"|[^,])+/g) ?? [])
    .map((item) => item.trim())
    .filter(Boolean);
}

/** A saved payload filter in the form. */
export function filterDraft(filter: AutomationsWebhookFilter): FilterDraft {
  if (filter.in !== undefined)
    return {
      field: filter.field,
      test: 'in',
      value: filter.in.map((item) => scalarText(item, true)).join(', '),
    };
  if (filter.contains !== undefined)
    return { field: filter.field, test: 'contains', value: filter.contains };
  return { field: filter.field, test: 'equals', value: scalarText(filter.equals ?? null) };
}

/** A new payload filter: a field that equals a value. */
export const NEW_FILTER: FilterDraft = { field: '', test: 'equals', value: '' };

function filterInput(draft: FilterDraft): AutomationsWebhookFilter {
  const field = draft.field.trim();
  switch (draft.test) {
    case 'contains':
      return { field, contains: draft.value };
    case 'in':
      return {
        field,
        in: listItems(draft.value).map((item) => scalarValue(item) ?? 'null'),
      };
    default:
      return { field, equals: scalarValue(draft.value) };
  }
}

function filterProblem(draft: FilterDraft): string | null {
  const field = draft.field.trim();
  if (!field) return 'Give the payload field, for example action or pull_request.base.ref.';
  if (field.length > FILTER.field.maxLength)
    return `Make the payload field shorter. The limit is ${FILTER.field.maxLength} characters.`;
  switch (draft.test) {
    case 'contains':
      if (!draft.value) return 'Give the text that the field contains.';
      return draft.value.length > FILTER.contains.maxLength
        ? `Make the text shorter. The limit is ${FILTER.contains.maxLength} characters.`
        : null;
    case 'in': {
      const count = listItems(draft.value).length;
      if (count === 0) return 'Give one or more values, with commas between them.';
      return count > FILTER.in.maxItems ? `Give ${FILTER.in.maxItems} values or fewer.` : null;
    }
    default:
      return draft.value.trim() ? null : 'Give the value. Type "" for an empty text.';
  }
}

/** A saved trigger in the form, or a new interval of one day. */
export function triggerDraft(
  trigger: AutomationsTrigger | null,
  now: number,
  timezone: string,
): TriggerDraft {
  const seconds = trigger?.kind === 'every' ? trigger.seconds : 86_400;
  const [size, unit] = largestUnit(seconds);
  const at = trigger?.kind === 'once' ? trigger.at : undefined;
  return {
    kind: trigger?.kind ?? 'every',
    count: String(seconds / size),
    unit,
    expression: trigger?.kind === 'cron' ? trigger.expression : '0 9 * * *',
    timezone: trigger?.kind === 'cron' ? (trigger.timezone ?? '') : timezone,
    at: localInput(at ?? (Math.floor(now / HOUR_MS) + 1) * HOUR_MS),
    signature: trigger?.kind === 'webhook' ? trigger.signature : SIGNATURE_KINDS[0],
    events: trigger?.kind === 'webhook' ? (trigger.events ?? []).join(', ') : '',
    filters: trigger?.kind === 'webhook' ? (trigger.filters ?? []).map(filterDraft) : [],
    saved: trigger,
  };
}

/** The form values of a saved automation, or of a new automation when it is null. */
export function automationDraft(
  automation: AutomationsAutomation | null,
  now: number,
  timezone: string,
): AutomationDraft {
  const target = automation?.target;
  const model = automation?.model;
  const callback = automation?.delivery.callback;
  return {
    name: automation?.name ?? '',
    prompt: automation?.prompt ?? '',
    triggers: automation?.triggers.length
      ? automation.triggers.map((trigger) => triggerDraft(trigger, now, timezone))
      : [triggerDraft(null, now, timezone)],
    target: target?.mode ?? 'new',
    root: (target?.mode === 'session' ? undefined : target?.root) ?? '',
    sessionId: target?.mode === 'session' ? target.session_id : '',
    spaceId: (target?.mode === 'new' ? target.space_id : undefined) ?? '',
    push: automation?.delivery.push !== false,
    callbackUrl: callback?.url ?? '',
    callbackEvents: callback?.events ?? [],
    answer: automation?.deliver_only ? 'prompt' : model ? 'model' : 'default',
    provider: model?.provider ?? '',
    model: model?.model ?? '',
  };
}

const unitSeconds = (unit: string) => UNITS.find(([, name]) => name === unit)?.[0] ?? NaN;

const words = (text: string) => [...new Set(text.split(/[\s,]+/).filter(Boolean))];

/** The saved time while the input still shows it, so its seconds stay. */
function onceMillis(draft: TriggerDraft): number {
  const saved = draft.saved?.kind === 'once' ? draft.saved.at : undefined;
  return saved !== undefined && localInput(saved) === draft.at ? saved : localMillis(draft.at);
}

function triggerInput(draft: TriggerDraft): AutomationsTrigger {
  const { saved } = draft;
  switch (draft.kind) {
    case 'every':
      return { kind: 'every', seconds: Number(draft.count) * unitSeconds(draft.unit) };
    case 'cron': {
      const timezone = draft.timezone.trim();
      return { kind: 'cron', expression: draft.expression.trim(), ...(timezone ? { timezone } : {}) };
    }
    case 'once':
      return { kind: 'once', at: onceMillis(draft) };
    case 'webhook': {
      const events = words(draft.events);
      const filters = draft.filters.map(filterInput);
      return {
        kind: 'webhook',
        signature: draft.signature,
        ...(events.length > 0 ? { events } : {}),
        ...(filters.length > 0 || (saved?.kind === 'webhook' && saved.filters) ? { filters } : {}),
      };
    }
    default:
      // A newer gateway can send another kind. The form keeps that trigger as it is.
      if (!saved) throw new Error('Choose what starts the automation.');
      return saved;
  }
}

function targetInput(draft: AutomationDraft): AutomationsTarget {
  const root = draft.root.trim();
  if (draft.target === 'session') return { mode: 'session', session_id: draft.sessionId.trim() };
  return {
    mode: draft.target,
    ...(root ? { root } : {}),
    ...(draft.target === 'new' && draft.spaceId ? { space_id: draft.spaceId } : {}),
  };
}

/** The `automation_input` body of the form. */
export function automationInput(draft: AutomationDraft): AutomationsInput {
  const url = draft.callbackUrl.trim();
  const provider = draft.provider.trim();
  const model = draft.model.trim();
  const events = RUN_EVENTS.filter((event) => draft.callbackEvents.includes(event));
  return {
    name: draft.name.trim(),
    prompt: draft.prompt,
    triggers: draft.triggers.map(triggerInput),
    target: targetInput(draft),
    delivery: {
      push: draft.push,
      callback: url ? { url, ...(events.length > 0 ? { events } : {}) } : null,
    },
    model: draft.answer !== 'default' && model ? { ...(provider ? { provider } : {}), model } : null,
    deliver_only: draft.answer === 'prompt',
  };
}

/** JSON with sorted keys and without undefined values, so equal values compare equal. */
function canonical(value: unknown): unknown {
  if (Array.isArray(value)) return value.map(canonical);
  if (value === null || typeof value !== 'object') return value;
  return Object.fromEntries(
    Object.entries(value)
      .filter(([, item]) => item !== undefined)
      .sort(([left], [right]) => (left < right ? -1 : left > right ? 1 : 0))
      .map(([key, item]) => [key, canonical(item)]),
  );
}

const sameValue = (left: unknown, right: unknown) =>
  JSON.stringify(canonical(left)) === JSON.stringify(canonical(right));

const PATCH_FIELDS = [
  'name',
  'prompt',
  'triggers',
  'target',
  'delivery',
  'model',
  'deliver_only',
] as const;

/** Only the fields that differ from the saved automation. Empty when nothing changed. */
export function automationPatch(
  draft: AutomationDraft,
  automation: AutomationsAutomation,
): AutomationsPatch {
  const next = automationInput(draft);
  return Object.fromEntries(
    PATCH_FIELDS.filter((field) => !sameValue(next[field], automation[field])).map((field) => [
      field,
      next[field],
    ]),
  ) as AutomationsPatch;
}

function triggerProblem(draft: TriggerDraft, now: number): string | null {
  switch (draft.kind) {
    case 'every': {
      const count = Number(draft.count);
      const seconds = count * unitSeconds(draft.unit);
      return Number.isInteger(count) && seconds >= EVERY.minimum && seconds <= EVERY.maximum
        ? null
        : `Give an interval from ${durationLabel(EVERY.minimum)} to ${durationLabel(EVERY.maximum)}.`;
    }
    case 'cron':
      return draft.expression.trim() ? null : 'Give a cron expression, for example 0 9 * * 1-5.';
    case 'once': {
      const at = onceMillis(draft);
      if (!Number.isFinite(at)) return 'Choose the date and time of the run.';
      const kept = draft.saved?.kind === 'once' && draft.saved.at === at;
      return at > now || kept ? null : 'Choose a time in the future.';
    }
    case 'webhook': {
      if (draft.filters.length > FILTERS_MAX) return `Give ${FILTERS_MAX} payload filters or fewer.`;
      for (const [index, filter] of draft.filters.entries()) {
        const problem = filterProblem(filter);
        if (problem) return draft.filters.length > 1 ? `Filter ${index + 1}: ${problem}` : problem;
      }
      return null;
    }
    default:
      return null;
  }
}

/** The wizard steps that hold fields, in the order of `draftProblem`. */
export type AutomationStep = 'task' | 'when' | 'place' | 'answer';

/** Trigger cards show no number, so a problem names the trigger by its place. */
const ORDINALS = ['First', 'Second', 'Third', 'Fourth', 'Fifth', 'Sixth', 'Seventh', 'Eighth'];
const triggerName = (index: number) =>
  index < ORDINALS.length ? `${ORDINALS[index]} trigger` : `Trigger ${index + 1}`;
/** The first reason why the gateway would refuse the fields of one step, or null. */
export function stepProblem(
  step: AutomationStep,
  draft: AutomationDraft,
  now: number = Date.now(),
): string | null {
  switch (step) {
    case 'task':
      if (!draft.name.trim()) return 'Give the automation a name.';
      if (!draft.prompt.trim()) return 'Write the prompt.';
      if (new TextEncoder().encode(draft.prompt).length > PROMPT_BYTES)
        return `Make the prompt shorter. The limit is ${PROMPT_BYTES} bytes.`;
      return null;
    case 'when':
      if (draft.triggers.length === 0) return 'Add a trigger.';
      if (draft.triggers.filter((trigger) => trigger.kind === 'webhook').length > 1)
        return 'An automation can have only one webhook trigger.';
      for (const [index, trigger] of draft.triggers.entries()) {
        const problem = triggerProblem(trigger, now);
        if (problem)
          return draft.triggers.length > 1 ? `${triggerName(index)}: ${problem}` : problem;
      }
      return null;
    case 'place':
      return draft.target === 'session' && !draft.sessionId.trim() ? 'Give the session ID.' : null;
    case 'answer': {
      const url = draft.callbackUrl.trim();
      if (url && !/^https?:\/\/\S+$/.test(url))
        return 'Start the callback address with https:// or http://.';
      return draft.answer === 'model' && !draft.model.trim() ? 'Give the model name.' : null;
    }
  }
}

const PROBLEM_ORDER: AutomationStep[] = ['task', 'when', 'place', 'answer'];

/** The first step that the gateway would refuse, with its reason, or null. */
export function draftStepProblem(
  draft: AutomationDraft,
  now: number = Date.now(),
): { step: AutomationStep; problem: string } | null {
  for (const step of PROBLEM_ORDER) {
    const problem = stepProblem(step, draft, now);
    if (problem) return { step, problem };
  }
  return null;
}

/** The first reason why the gateway would refuse the form, or null. */
export function draftProblem(draft: AutomationDraft, now: number = Date.now()): string | null {
  return draftStepProblem(draft, now)?.problem ?? null;
}
