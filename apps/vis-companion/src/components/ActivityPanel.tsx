import { TimeLabel } from './ui/time-label';
import { IconText } from './ui/icon-text';
import { cn } from '@/lib/utils';
import { CircleCheckIcon, CircleSlashIcon, CircleXIcon } from './icons';
import { tallySum } from '../lib/view-detail';
import { iconSize } from './ui/classes';
import rustLogo from './language-logos/rust.svg';
import clojureLogo from './language-logos/clojure.svg';
import pythonLogo from './language-logos/python.svg';
import javascriptLogo from './language-logos/javascript.svg';
import { keyed } from '../lib/keyed';
import { Fragment, useContext, useEffect, useEffectEvent, useMemo, useState } from 'react';
import { commandLabel, operationIcon } from '../lib/digest-caption';
import { BadgeRow, CompareGrid, NumberedCode, StepsRows, TallyBar } from './ViewDetail';
import { MARK_INK, TONE_WORD } from '../lib/view-ink';
import { transcriptEnterClass } from './ChatContent';
import { SyntaxCodeBlock } from './CodeBlock';
import { InlineMarkdown, Markdown } from './Markdown';
import { InlineButton, LoadMore } from '@/components/ui/button';
import { Text } from '@/components/ui/text';
import { CollapsibleTrigger, CollapsibleContent } from '@/components/ui/collapsible';
import type {
  ActivityContent,
  ActivityEvidence,
  ActivityProjection,
  ActivityResource,
  ActivityRow,
  ActivitySection,
  ActivityTextFormat,
} from '@/lib/wire.generated';
import {
  activityContentWithoutError,
  argumentGroups,
  failedVerdicts,
  isTestRun,
  testLanguage,
  testTitle,
  workTitle,
  languageKind,
  operationGroups,
  mergeActivity,
  type OperationGroup,
} from '../lib/activity';
import { rootRelativePath } from '../lib/path';
import { AppIcon, ArrowOutIcon, LoadingIcon, ImageIcon, PencilIcon, SearchIcon } from './icons';
import { ReviewPathContext, useOpenPath } from '../lib/open-path';
import { useSessionRoots } from '../lib/session-roots';
import { type ActivityCostPart, ActivityAttachmentContext, ActivityHistoryContext, activityStatePart, activityCostParts } from './activity-parts';
export type { ActivityCostPart, ActivityHistorySource } from './activity-parts';

/** `2 more files`, `3 more steps` — what a rule holds back, counted and named. */
function moreCount(n: number, noun: string) {
  return `${n} more ${noun}${n === 1 ? '' : 's'}`;
}

/**
 * Activity is an inline, whole-replaced field of one form, distinct from an
 * independently addressed live view. Its inert steps share the turn spine, state their
 * verb/object/duration once, and leave produced paths, patches or errors below.
 */

// Historical and current team operations must not expose child records here.
const TEAM_CALLS: ReadonlySet<string> = new Set(['council.run', 'council.wait', 'council.resume']);

function formatActivityDuration(value?: number): string | null {
  if (value == null || !Number.isFinite(value) || value < 0) return null;
  const milliseconds = Math.trunc(value);
  if (milliseconds < 1) return '<1ms';
  if (milliseconds < 1_000) return `${milliseconds}ms`;
  if (milliseconds < 60_000) return `${(milliseconds / 1_000).toFixed(1)}s`;
  const minutes = Math.floor(milliseconds / 60_000);
  return `${minutes}m ${Math.floor((milliseconds % 60_000) / 1_000)}s`;
}

function activityStepObject(row: ActivityRow): string {
  if (row.fallback) return row.fallback.object ?? '';
  return row.summary === row.operation ? '' : row.summary;
}

function activityStepHeadline(row: ActivityRow): string {
  if (row.presentation) return row.presentation.headline;
  return [row.fallback?.headline ?? row.operation, activityStepObject(row)].filter(Boolean).join(' · ');
}

/** A group head says what was done, once. The rows under it show only what it was done to. */
const GROUP_TITLES = new Map([
  ['Patch', 'Edited'], ['Search', 'Searched'], ['List', 'Listed'], ['Shell', 'Ran'],
  ['Tests', 'Tested'], ['Checks', 'Checked'], ['Format', 'Formatted'], ['REPL', 'Evaluated'],
]);

/** The verbs that a row leaves to its group head. A failure keeps its own words. */
const GROUP_VERBS = new Map([
  ['Read', ['Read', 'Reading']],
  ['Patch', ['Edited', 'Editing', 'Patched', 'Patching']],
  ['Search', ['Searched', 'Searching']],
  ['List', ['Listed', 'Listing']],
]);

/** The past-tense title of a group label. A language list after the label stays. */
function groupTitle(label: string): string {
  const [name] = label.split(' (');
  return (GROUP_TITLES.get(name) ?? name) + label.slice(name.length);
}

const tallyMarks = { observation: 'files', verification: 'checklist', command: 'terminal', external: 'globe' } as const;

function RunningCount({ count, className }: { count: number; className?: string }) {
  return (
    <span className={cn('inline-flex items-center gap-(--layout-xs) align-middle', className)} title={`${count} running`}>
      <LoadingIcon className="size-(--vis-icon-row)" />
      {count > 1 && <span data-running-count aria-hidden="true">{count}</span>}
      <span className="sr-only">{count} running</span>
    </span>
  );
}

// Activity and test counts share the same right-aligned columns.
const countPair = 'type-compact-control emphasis-regular spacing-default';
function CountNumber({ value }: { value: string }) {
  return <span data-count-digits={value.length} className="text-left">{value}</span>;
}

export function ActivityTally({
  parts,
  placement,
}: {
  parts: readonly ActivityCostPart[];
  placement?: 'inline' | 'trailing';
}) {
  return (
    <Text variant="tally" className={placement === 'trailing' ? 'ml-auto min-w-0 break-words text-right' : undefined}>
      {parts.map((part, index) => {
        if (part.icon) {
          const split = part.text.indexOf(' ');
          return (
            <Fragment key={part.text}>
              {index > 0 && <span className="sr-only"> · </span>}
              <IconText
                data-count-pair
                title={part.text}
                className={`${countPair} align-middle ${index ? 'ml-(--layout-gap)' : ''} ${part.tone}`}
              >
                {part.icon === 'failure'
                  ? <CircleXIcon className="text-err" />
                  : part.icon === 'cancelled'
                    ? <CircleSlashIcon />
                    : part.icon === 'mutation'
                      ? <PencilIcon />
                      : <AppIcon name={tallyMarks[part.icon]} />}
                <CountNumber value={part.text.slice(0, split)} />
                <span className="sr-only">{part.text.slice(split)}</span>
              </IconText>
            </Fragment>
          );
        }
        return (
          <Fragment key={part.text}>
            {index > 0 && (part.running ? <span className="sr-only"> · </span> : ' · ')}
            {part.running ? <RunningCount count={part.running} className={index ? 'ml-(--layout-gap)' : undefined} /> : (
              <span className={part.tone || undefined}>{part.text}</span>
            )}
          </Fragment>
        );
      })}
    </Text>
  );
}

function diffLineInk(kind: Extract<ActivityEvidence, { kind: 'diff' }>['lines'][number]['kind']): string {
  if (kind === 'addition') return 'bg-code-ok text-code-success';
  if (kind === 'deletion') return 'bg-code-err text-code-error';
  if (kind === 'header' || kind === 'hunk') return 'text-code-syntax-keyword';
  return 'text-code-foreground';
}

function diffLineMarker(kind: Extract<ActivityEvidence, { kind: 'diff' }>['lines'][number]['kind']): string {
  if (kind === 'addition') return '+';
  if (kind === 'deletion') return '-';
  return ' ';
}

/** The patch a step left, in the transcript's own diff ink. */
function ActivityDiff({ diff }: { diff: Extract<ActivityEvidence, { kind: 'diff' }> }) {
  return (
    <div
      className="max-w-full overflow-x-auto overscroll-x-contain bg-code py-(--layout-xs) face-app type-trace-caption"
      aria-label="Unified diff"
    >
      <div className="w-max min-w-full">
        {keyed(diff.lines.filter((line) => !line.is_redacted), (line) => `${line.kind}:${line.text}`)
          .map(({ item: line, key }) => (
            <span
              key={key}
              className={`flex w-max min-w-full whitespace-pre px-(--layout-sm) py-(--layout-pixel) ${diffLineInk(line.kind)}`}
            >
              <span className="w-3 shrink-0 select-none text-center" aria-hidden="true">
                {diffLineMarker(line.kind)}
              </span>
              <span className="pr-(--layout-md)">{line.text || ' '}</span>
            </span>
          ))}
      </div>
    </div>
  );
}

/** What a step's patches added and removed, summed over every diff it left. */
function activityStepDelta(row: ActivityRow): {
  additions: number;
  deletions: number;
} {
  return row.evidence.reduce(
    (total, item) =>
      item.kind === 'diff'
        ? {
            additions: total.additions + item.additions,
            deletions: total.deletions + item.deletions,
          }
        : total,
    { additions: 0, deletions: 0 },
  );
}

function readPathCaption(id: string, caption: string): { id: string; note: string } {
  return { id, note: caption.startsWith(id) ? caption.slice(id.length) : '' };
}

/**
 * A PATH THAT KEEPS ITS NAME.
 *
 * `truncate` eats the END of a string, which in a monorepo is the only part
 * that differs: eight rows of `crates/gateway/vis-gateway-core/src/routes/…` are eight
 * identical rows. Truncate the directory first; truncate the file name only
 * when it exceeds the available width. Keep the complete path in the title.
 *
 * And the words are the path RELATIVE TO THE SESSION ROOT, because `/Users/ana/vis/`
 * is on every row, is the same on every row, and is exactly the part `truncate`
 * keeps. The id underneath stays ABSOLUTE — it is what the engine called the file
 * and what a press opens — so only the reading is shortened, never the address.
 *
 * And a press DOES open it, on the machine that ran the step: this row is the only
 * place the transcript says where the work happened, and a path you have to retype
 * into an editor is the part the screen can simply do for you. The press stops at
 * the path, so a row that also expands a diff keeps that for the rest of its width —
 * the TUI resolves the same overlap the same way, path first. With no opener
 * published the path stays plain words and the row keeps every press it had.
 *
 * A caller that already shows its own words for the file — a table cell naming it
 * inside a listed directory — passes `label`; the press, the hover title and the
 * opener still carry the whole path.
 */
function ActivityPath({ id, label, note, diff }: {
  id: string; label?: string; note?: string; diff?: Extract<ActivityEvidence, { kind: 'diff' }>;
}) {
  const review = useContext(ReviewPathContext);
  const roots = useSessionRoots();
  const openPath = useOpenPath();
  const shown = rootRelativePath(id, roots) || id;
  const cut = shown.lastIndexOf('/');
  const directory = cut < 0 ? '' : shown.slice(0, cut + 1);
  const name = cut < 0 ? shown : shown.slice(cut + 1);
  const words = label ? (
    <span className="max-w-full shrink-0 truncate">{label}</span>
  ) : (
    <>
      {directory && <span className="truncate text-dialog-hint">{directory}</span>}
      <span className="max-w-full shrink-0 truncate">{name}</span>
    </>
  );
  const path = !openPath ? (
    <span className="flex min-w-0 max-w-full" data-path={id} title={id}>
      {words}
    </span>
  ) : (
    <InlineButton
      aria-label={`Open ${id}`}
      className="flex min-w-0 max-w-full hover:underline"
      data-path={id}
      title={id}
      onPress={() => openPath?.(id)}
    >
      {words}
    </InlineButton>
  );
  if (review && diff && !diff.is_redacted && diff.text === id && id && id !== 'diff' && id !== '[REDACTED]') {
    return (
      <span className="flex min-w-0 max-w-full items-center">
        {path}
        <InlineButton
          aria-label={`Review ${shown}`}
          title="Open in Review"
          className="inline-flex w-6 shrink-0 justify-center hover:text-accent-ink"
          onPress={() => review(shown)}
        >
          <ArrowOutIcon className="size-(--vis-icon-row)" />
        </InlineButton>
      </span>
    );
  }
  return note ? (
    <span className="flex min-w-0 max-w-full">
      {path}
      <span className="shrink-0 whitespace-pre text-dialog-hint">{note}</span>
    </span>
  ) : (
    path
  );
}

/**
 * FOUR PATHS, THEN A COUNT.
 *
 * A read that touched forty files is a read that touched forty files: the number
 * is the fact, and forty paths printed under one row spend the whole chronology
 * on the step with the least to say. Four lines show WHICH corner of the tree a
 * step was working in; the rest are one quiet press away, in the same `+N more`
 * the thread already ends with.
 */
const ACTIVITY_FILES_SHOWN = 4;

/**
 * THE LIST A STEP LEFT: every path it touched, each holding the diff that names it.
 *
 * A file the engine reported as CHANGED and the same file among the step's resources
 * are ONE row — a diff is named by the file it patched, which is the id that file
 * arrived under. A diff whose file is not in the list still gets a row of its own,
 * because a change that never reaches the screen is the one thing this axis may not
 * drop.
 */
function activityFileRows(
  resources: ActivityResource[],
  diffs: readonly Extract<ActivityEvidence, { kind: 'diff' }>[],
): { key: string; id: string; diff?: Extract<ActivityEvidence, { kind: 'diff' }> }[] {
  const byPath = new Map(diffs.map((diff) => [diff.text, diff]));
  const named = new Set(resources.map((resource) => resource.id));
  return [
    ...resources.map((resource) => ({
      key: `${resource.type}:${resource.id}`,
      id: resource.id,
      diff: byPath.get(resource.id),
    })),
    ...diffs
      .filter((diff) => !named.has(diff.text))
      .map((diff) => ({ key: `diff:${diff.text}`, id: diff.text, diff })),
  ];
}

/**
 * ONE PATH, AND THE PATCH IT OPENS.
 *
 * A row that changed a file is PRESSABLE and one that only read it is not, so they
 * differ by exactly that: the chevron replaces the guillemet in the same 12px cell,
 * the words keep the same ink and the same 18px start, and the taller row is the one
 * a thumb has to hit. Two heights in one list is the honest reading — a target that
 * measured 18px would be the design lying about what can be pressed.
 */
function ActivityFileRow({ id, diff }: { id: string; diff?: Extract<ActivityEvidence, { kind: 'diff' }> }) {
  const [open, setOpen] = useState(false);
  if (!diff)
    return (
      <li className="flex min-w-0 items-center gap-(--layout-compact) py-(--layout-hairline) pr-(--layout-xs) face-app type-trace-badge text-code-result">
        <span aria-hidden="true" className="w-3 shrink-0 text-center text-code-duration">
          &rsaquo;
        </span>
        <ActivityPath id={id} />
      </li>
    );
  return (
    <li className="min-w-0">
      <CollapsibleTrigger
        open={open}
        variant="chronology"
        bleed
        aria-label={`${open ? 'Collapse' : 'Expand'} the diff of ${id}`}
        onClick={() => setOpen((wasOpen) => !wasOpen)}
      >
        <ActivityPath id={id} diff={diff} />
      </CollapsibleTrigger>
      <CollapsibleContent isInstant open={open}>{() => <ActivityDiff diff={diff} />}</CollapsibleContent>
    </li>
  );
}

/**
 * WHAT THE STEP TOUCHED, one path per line, in the machine's own hand.
 *
 * ONE COLUMN, AND EVERY MARK STANDS IN IT. A path and the patch that path opens are
 * the same list, so both hang their mark in the same 12px cell at the row's own left
 * edge and start their words 18px in. The cell is `w-3` because that is the box
 * `Disclosure` gives its chevron; a guillemet left to its own 5px advance put every
 * path two pixels off the row above it. What the list HOLDS BACK stands in no such
 * column: a cut is a rule with the words in it (`LoadMore`), never a fifth mark.
 */
function ActivityFiles({
  resources,
  diffs = [],
}: {
  resources: ActivityResource[];
  diffs?: readonly Extract<ActivityEvidence, { kind: 'diff' }>[];
}) {
  const [showAll, setShowAll] = useState(false);
  const rows = activityFileRows(resources, diffs);
  const hidden = Math.max(0, rows.length - ACTIVITY_FILES_SHOWN);
  const shown = showAll ? rows : rows.slice(0, ACTIVITY_FILES_SHOWN);
  return (
    <div className="min-w-0">
      <ul className="mt-(--layout-compact) grid min-w-0 gap-(--layout-pixel)">
        {shown.map((row) => (
          <ActivityFileRow key={row.key} id={row.id} diff={row.diff} />
        ))}
      </ul>
      {hidden > 0 && (
        <LoadMore
          aria-label={showAll ? 'Show fewer paths' : `Show ${hidden} more paths`}
          onClick={() => setShowAll((wasOpen) => !wasOpen)}
        >
          {showAll ? 'show fewer files' : `show ${moreCount(hidden, 'file')}`}
        </LoadMore>
      )}
    </div>
  );
}

/**
 * WHAT THE PATCH CHANGED, under the paths it changed.
 *
 * No head and no card. The row above already says "Patched", prints its own
 * `+7 -3` and carries the paths under it, so a bordered box with the word
 * "Patch" set in bold across its top was that row said a second time, twenty
 * pixels lower and louder.
 *
 * A single patch opens directly with its operation. Multi-file changes retain
 * independent file disclosures so one large diff does not hide the others.
 */
function ActivityChanges({
  diffs,
  files,
}: {
  diffs: Extract<ActivityEvidence, { kind: 'diff' }>[];
  files: ActivityResource[];
}) {
  const alone = files.length === 0 && diffs.length === 1 ? diffs[0] : undefined;
  return alone ? <ActivityDiff diff={alone} /> : <ActivityFiles resources={files} diffs={diffs} />;
}

/**
 * AN ERROR, WHOLE, ALREADY ON THE PAGE.
 *
 * Everything else on this axis is a summary the reader may follow; an error is
 * the one thing they are never asked to go and find, and never the one thing
 * they are shown three lines of. The machine's own text is what says why the
 * step failed, so all of it is here - the engine already bounds it in bytes
 * where the event is built.
 */
function ActivityError({ evidence }: { evidence: Exclude<ActivityEvidence, { kind: 'diff' }> }) {
  const lines = evidence.text.split('\n');
  return (
    <div className="mt-(--layout-compact) min-w-0 border border-err-edge bg-err-surface">
      {/* No head. The step above already said which operation failed, on what,
          and in which word; a card repeating all three is that row printed
          twice. What the reader came here for is the machine's own text, and a
          wrapped line hangs under its own first character so that one line of it
          still reads as one. */}
      <div className="grid min-w-0 px-(--layout-sm) py-(--layout-xs)">
        {/* Two inks, both measured on THIS tinted paper: the machine's first line
            wears the error's own red, the trace under it the message ink. --vis-color-dialog-hint
            is a DIALOG ink and lands 4.4:1 here in both solarized palettes, under the
            4.5 a small line owes; the message ink reads 6.0:1 to 13.4:1. The size is
            meta, not chip: chip is a short tag beside other copy, and here the
            machine's text is the only copy the card has. */}
        {lines.map((line, index) => (
          <p
            key={`${index}-${line}`}
            className={`-indent-4 whitespace-pre-wrap break-words pl-(--layout-lg) face-app type-trace-caption ${
              index === 0 ? 'text-err-ink' : 'text-vis-message'
            }`}
          >
            {line || ' '}
          </p>
        ))}
      </div>
    </div>
  );
}

/** True when a step's own summary only counts the paths already listed under it. */
function countsVisibleFiles(summary: string, shown: number): boolean {
  const match = /^(\d+) files?$/.exec(summary.trim());
  return match !== null && shown > 0 && Number(match[1]) === shown;
}

/** One inert activity step: verb, object, duration and any produced evidence. */
/** Render fields literally unless their producer explicitly marks Markdown. */
function ActivityText({
  text,
  format,
  block = false,
}: {
  text: string;
  format?: ActivityTextFormat;
  block?: boolean;
}) {
  if (!format) return <>{text}</>;
  if (format === 'markdown' && block) return <Markdown compact>{text}</Markdown>;
  return <InlineMarkdown>{text}</InlineMarkdown>;
}

/** Consecutive tables with the same schema share intrinsic column sizing, not data. */
function activityContentRuns(content: ActivityContent[number][]): ActivityContent[number][][] {
  const runs: ActivityContent[number][][] = [];
  for (const block of content) {
    const previous = runs.at(-1);
    const first = previous?.[0];
    if (
      previous &&
      block.type === 'table' &&
      first?.type === 'table' &&
      block.columns.length === first.columns.length &&
      block.columns.every((column, index) => column === first.columns[index])
    ) {
      previous.push(block);
    } else {
      runs.push([block]);
    }
  }
  return runs;
}

/**
 * Code rows set their words in by `px-3` inside their band. Every other block takes the
 * same inset, so all words of a body share one left edge. Table cells add `px-2` to `px-1`.
 */
const ACTIVITY_TEXT_INSET = 'px-(--layout-md)';

const TERMINAL_STAGE = /^(&&|\|\||\||;)\s*([\s\S]*)$/;
/** Output lines that a closed, running Shell step shows under its head. */
const ACTIVITY_TERMINAL_TAIL = 3;

type ActivityTerminalBlock = Extract<ActivityContent[number], { type: 'terminal' }>;

// The head is the command itself, on one line. Only the width of the row cuts it.
function commandPreview(command: string) {
  return command.trim().replace(/\s*\n\s*/g, ' ') || 'shell command';
}

function TerminalCommand({ command }: Pick<ActivityTerminalBlock, 'command'>) {
  const stages = keyed(command, (stage) => stage).map(({ item: stage, key }, index) => {
    const match = index > 0 ? TERMINAL_STAGE.exec(stage) : null;
    return (
      <div
        key={key}
        data-terminal-stage
        className={`whitespace-pre-wrap [overflow-wrap:anywhere] text-code-foreground ${index > 0 ? 'pl-(--layout-marker)' : ''}`}
      >
        {index === 0 ? (
          <>
            <span aria-hidden="true" className="text-dialog-hint">
              ${' '}
            </span>
            <span>{stage}</span>
          </>
        ) : match ? (
          <>
            <span className="text-code-syntax-keyword">{match[1]}</span> {match[2]}
          </>
        ) : (
          stage
        )}
      </div>
    );
  });
  if (!command.length) return null;
  return (
    <div>
      <div className="mb-(--layout-xs) emphasis-heading text-dialog-hint">Command</div>
      {stages}
    </div>
  );
}

/**
 * A command and what it printed. Each stage of the command is on its own line, with its
 * operator first. Standard error uses the error ink. With `tail`, show only the last
 * `tail` output lines, one row each, as a running step's live view.
 */
function ActivityTerminal({ block, tail }: { block: ActivityTerminalBlock; tail?: number }) {
  const lines = tail === undefined ? block.lines : block.lines.slice(-tail);
  const row = tail === undefined ? 'whitespace-pre-wrap break-words' : 'truncate whitespace-pre';
  return (
    <div
      data-activity-terminal
      role="group"
      aria-label="Terminal"
      className="max-w-full overflow-x-auto overscroll-x-contain py-(--layout-hairline) face-app type-trace-caption rhythm-tab"
    >
      {tail === undefined && <TerminalCommand command={block.command} />}
      {tail === undefined && block.command.length > 0 && (lines.length > 0 || Boolean(block.omitted_lines)) && (
        <div className="mb-(--layout-xs) mt-(--layout-sm) border-t border-edge-strong pt-(--layout-sm) emphasis-heading text-dialog-hint">Output</div>
      )}
      {tail === undefined && Boolean(block.omitted_lines) && (
        <div className="text-dialog-hint">… {block.omitted_lines} earlier lines</div>
      )}
      {lines.map((line, index) => (
        <div
          key={index}
          data-terminal-stream={line.stream}
          className={`${row} ${line.stream === 'stderr' ? 'text-code-error' : 'text-code-result'}`}
        >
          {line.text || '\u00a0'}
        </div>
      ))}
    </div>
  );
}
function runIdentity([block]: ActivityContent[number][]) {
  if ('attachment_id' in block) return block.attachment_id;
  if (block.type === 'terminal') return JSON.stringify(block.command);
  if (block.type === 'heading') return block.text;
  if (block.type === 'table') return JSON.stringify(block.columns);
  return block.type;
}

function ActivityBody({ content, running, isRich = false }: { content: ActivityContent[number][]; running: boolean; isRich?: boolean }) {
  const attachment = useContext(ActivityAttachmentContext);
  return (
    <div className={`grid min-w-0 ${isRich ? 'gap-(--layout-gap)' : 'gap-(--layout-xs)'}`} data-activity-content>
      {keyed(activityContentRuns(content), runIdentity).map(({ item: blocks, key }, index) => {
        const block = blocks[0];
        switch (block.type) {
          case 'heading':
            return (
              <h5
                key={key}
                className={`${ACTIVITY_TEXT_INSET} type-trace-caption emphasis-strong text-code-result ${index > 0 ? 'mt-(--layout-md)' : 'mt-(--text-meta--line-height)'}`}
              >
                {block.text}
              </h5>
            );
          case 'text':
            return (
              <p
                key={key}
                className={`${ACTIVITY_TEXT_INSET} whitespace-pre-wrap break-words type-trace-caption text-code-result`}
              >
                {block.text}
              </p>
            );
          case 'markdown':
            return (
              <div key={key} className={`min-w-0 ${ACTIVITY_TEXT_INSET}`}>
                <Markdown compact nested headingLevel={5}>
                  {block.text}
                </Markdown>
              </div>
            );
          case 'tally':
          case 'compare':
          case 'steps':
          case 'badge':
            return (
              <div key={key} className={`min-w-0 ${ACTIVITY_TEXT_INSET}`}>
                {block.type === 'tally' && <TallyBar {...block} />}
                {block.type === 'compare' && <CompareGrid rows={block.rows} />}
                {block.type === 'steps' && <StepsRows steps={block.steps} />}
                {block.type === 'badge' && <BadgeRow badges={block.badges} />}
              </div>
            );
          case 'code':
          case 'diff':
            if (block.type === 'code' && (block.start_line !== undefined || block.marks?.length)) {
              return (
                <div key={key} className={`min-w-0 ${ACTIVITY_TEXT_INSET}`}>
                  <NumberedCode {...block} />
                </div>
              );
            }
            return (
              <SyntaxCodeBlock
                key={key}
                value={block.text}
                language={block.type === 'diff' ? 'diff' : (block.language ?? 'text')}
                compact
                bare
                frameless
              />
            );
          case 'table':
            return (
              <div
                key={key}
                className="min-w-0 overflow-x-auto px-(--layout-xs)"
                role="group"
                aria-label="Activity table"
                tabIndex={0}
              >
                <table className="w-full text-left type-trace-caption text-code-result">
                  {blocks.map(
                    (table, group) =>
                      table.type === 'table' && (
                        <tbody key={group}>
                          <tr>
                            {table.columns.map((column, at) => (
                              <th
                                key={at}
                                scope="col"
                                className={`border-b border-edge px-(--layout-sm) pb-(--layout-xs) align-top emphasis-strong ${group > 0 ? 'pt-(--layout-sm)' : 'pt-(--layout-xs)'}`}
                              >
                                {column}
                              </th>
                            ))}
                          </tr>
                          {table.rows.map((row, at) => (
                            <tr key={at}>
                              {row.map((cell, col) => (
                                <td
                                  key={col}
                                  className="px-(--layout-sm) py-(--layout-xs) align-top whitespace-pre-wrap [overflow-wrap:anywhere]"
                                >
                                  {col === 0 && table.paths?.[at] ? (
                                    <ActivityPath id={table.paths[at]} label={cell} />
                                  ) : (
                                    cell
                                  )}
                                </td>
                              ))}
                            </tr>
                          ))}
                          {!table.rows.length && (
                            <tr>
                              <td colSpan={table.columns.length} className="px-(--layout-sm) py-(--layout-xs) text-dialog-hint">
                                No rows
                              </td>
                            </tr>
                          )}
                        </tbody>
                      ),
                  )}
                </table>
              </div>
            );
          case 'terminal':
            return <ActivityTerminal key={key} block={block} />;
          case 'progress':
            return (
              <div key={key} className={`${ACTIVITY_TEXT_INSET} type-trace-caption text-dialog-hint`}>
                <p>
                  {block.label}
                  {block.total !== undefined
                    ? ` · ${block.value} / ${block.total}`
                    : running
                      ? ' · In progress'
                      : ' · Stopped'}
                </p>
                {(running || block.total !== undefined) && (
                  <progress
                    className="meter-track block h-1.5 w-full overflow-hidden rounded-none border-0 bg-edge accent-accent-ink [&::-webkit-progress-bar]:bg-edge [&::-webkit-progress-value]:bg-accent-ink [&::-moz-progress-bar]:bg-accent-ink motion-safe:indeterminate:animate-pulse"
                    aria-label={block.label}
                    value={block.value}
                    max={block.total}
                  />
                )}
              </div>
            );
          default:
            return (
              <div key={key} className={`min-w-0 ${ACTIVITY_TEXT_INSET}`}>
                <p className="type-trace-caption text-dialog-hint">{block.label}</p>
                {attachment?.(block.attachment_id) ?? (
                  <p className="type-trace-caption text-dialog-hint">Attachment unavailable</p>
                )}
              </div>
            );
        }
      })}
    </div>
  );
}

/** Cut the trail first, then the front of the headline. */
function ActivityHeadline({ headline, trail, className = '', isStacked = false, hasSummary = false }: {
  headline: string;
  trail?: string[];
  className?: string;
  isStacked?: boolean;
  hasSummary?: boolean;
}) {
  const parts = trail?.join(' › ');
  return (
    <span
      className={`flex min-w-0 max-w-full items-baseline emphasis-regular ${isStacked ? 'flex-auto flex-col' : ''} ${className}`}
      title={parts ? `${parts} › ${headline}` : headline}
    >
      {parts && (
        <span data-activity-trail className={`min-w-0 shrink truncate text-dialog-hint [direction:rtl] ${hasSummary ? 'max-w-[56%]' : 'max-w-full'}`}>
          <bdi dir="ltr">{parts} ›&nbsp;</bdi>
        </span>
      )}
      {' '}
      <span data-activity-headline className="min-w-0 max-w-full shrink-0 truncate [direction:rtl]">
        <bdi dir="ltr">{headline}</bdi>
      </span>
    </span>
  );
}

function sectionHeading(section: ActivitySection) {
  const stacked = Boolean(section.trail?.length);
  // Links stay outside the button. Put the source and trail on the same line.
  const linkedSummary = Boolean(section.summary) && section.summary_format === 'markdown';
  const separateSummary = linkedSummary || (stacked && Boolean(section.summary));
  const label = <ActivityHeadline headline={section.headline} trail={section.trail} isStacked={stacked} hasSummary={stacked && separateSummary} />;
  const summary = section.summary && (
    <span
      data-activity-summary
      className={`ml-auto min-w-0 emphasis-regular text-right text-dialog-hint ${stacked ? 'z-10 col-start-1 row-start-1 max-w-[42%] self-start justify-self-end truncate' : 'truncate'}`}
      title={section.summary}
    >
      {linkedSummary ? <InlineMarkdown links>{section.summary}</InlineMarkdown> : section.summary}
    </span>
  );
  return { stacked, linkedSummary, separateSummary, label, summary };
}

function ActivitySectionHeading({ section, isRich, open, onToggle }: {
  section: ActivitySection;
  isRich: boolean;
  open: boolean;
  onToggle: () => void;
}) {
  const { stacked, linkedSummary, separateSummary, label, summary } = sectionHeading(section);
  return (
    <h5 className={`min-w-0 type-trace-caption text-code-result ${isRich ? ACTIVITY_TEXT_INSET : ''} ${stacked ? 'grid grid-cols-[minmax(0,1fr)]' : separateSummary ? 'flex items-baseline gap-x-(--layout-compact)' : ''}`}>
      {section.content.length > 0 ? (
        <CollapsibleTrigger
          open={open}
          variant="execution"
          size="sm"
          inlineChevron
          className={stacked ? 'col-start-1 row-start-1 min-w-0 items-start [&>svg]:mt-(--layout-line)' : linkedSummary ? 'min-w-0 w-auto! max-w-[45%]' : 'min-w-0 max-w-full'}
          tally={separateSummary ? undefined : summary || undefined}
          onClick={onToggle}
        >
          {label}
        </CollapsibleTrigger>
      ) : (
        <div className="col-start-1 row-start-1 flex min-h-6 min-w-0 flex-auto items-start gap-x-(--layout-gap)">
          {label}
          {!separateSummary && summary}
        </div>
      )}
      {separateSummary && summary}
    </h5>
  );
}

function ActivitySectionView({ section, running, className, isRich }: {
  section: ActivitySection;
  running: boolean;
  className: string;
  isRich: boolean;
}) {
  const [open, setOpen] = useState(false);
  const hasContent = section.content.length > 0;
  return (
    <section data-activity-section className={`min-w-0 ${isRich ? '' : 'pl-(--layout-control-wide)'} ${className}`}>
      <ActivitySectionHeading section={section} isRich={isRich} open={open} onToggle={() => setOpen(!open)} />
      {hasContent && (
        <CollapsibleContent isInstant open={open} className={isRich ? 'pt-(--layout-sm)' : undefined}>
          {() => <ActivityBody content={section.content} running={running} isRich={isRich} />}
        </CollapsibleContent>
      )}
    </section>
  );
}

function hasSharedDetail(block: ActivityContent[number]): boolean {
  return block.type === 'tally' || block.type === 'compare' || block.type === 'steps' ||
    block.type === 'badge' || (block.type === 'code' &&
      (block.start_line !== undefined || Boolean(block.marks?.length)));
}

/** The mark of a row: its state, and for a command the verdict of its exit code. */
function stepTone(row: ActivityRow): 'running' | 'error' | 'warn' | 'ok' | 'idle' {
  const verdict = row.presentation?.verdict;
  if (row.state === 'running') return 'running';
  // A stop is not a failure: the work did not end, so it has no verdict to show.
  if (row.state === 'cancelled') return 'warn';
  if (row.state === 'failed' || verdict === 'failed') return 'error';
  // A command with an exit code ended, whatever the code. One without it was stopped or still runs.
  const ended = row.presentation?.content.some((block) => block.type === 'terminal' && block.exit !== undefined);
  const settled = row.presenter !== 'shell' || verdict === 'passed' || ended;
  return row.state === 'succeeded' && settled ? 'ok' : 'idle';
}

/** The error of a row. The interrupt that stopped a cancelled step is the stop itself, said by its mark. */
function stepError(row: ActivityRow): Exclude<ActivityEvidence, { kind: 'diff' }> | undefined {
  if (row.state === 'cancelled') return undefined;
  return row.evidence.find((item): item is Exclude<ActivityEvidence, { kind: 'diff' }> => item.kind === 'error');
}

/** The word that a screen reader says for the mark of a row. */
function stepWord(row: ActivityRow, tone: keyof typeof TONE_WORD): string {
  if (row.state === 'cancelled') return 'Cancelled';
  return row.state === 'idle' ? 'No result' : TONE_WORD[tone];
}

/** Why a command failed, on its own line under the closed row. */
function CommandError({ reason }: { reason: string }) {
  return (
    <p
      data-activity-summary
      data-activity-outcome
      className="line-clamp-2 pb-(--layout-xs) pl-(--layout-xxl) face-app type-trace-caption emphasis-regular text-dialog-hint [overflow-wrap:anywhere]"
      title={reason}
    >
      {reason}
    </p>
  );
}

/** The first tally block of a row's own content. */
function rowTally(row: ActivityRow): Extract<ActivityContent[number], { type: 'tally' }> | undefined {
  return row.presentation?.content.find(
    (block): block is Extract<ActivityContent[number], { type: 'tally' }> => block.type === 'tally',
  );
}

const testMarks = {
  passed: CircleCheckIcon,
  failed: CircleXIcon,
  skipped: CircleSlashIcon,
};

function ActivityDuration({ duration, className }: { duration: string; className?: string }) {
  return (
    <TimeLabel clock inheritTypography aria-label={`Duration ${duration}`} className={cn('emphasis-regular', className)}>{duration}</TimeLabel>
  );
}

/** The summed time of a group, once each of its rows has a measured time. */
function groupDuration(rows: readonly ActivityRow[]): string | null {
  if (!rows.every((row) => row.state !== 'running' && row.duration_ms !== undefined)) return null;
  const total = rows.reduce((sum, row) => sum + row.duration_ms!, 0);
  // A stopped command has 0 until a time is measured.
  return total === 0 && rows.some((row) => row.state === 'cancelled') ? null : formatActivityDuration(total);
}

function TestCounts({ rows }: { rows: readonly ActivityRow[] }) {
  const duration = groupDuration(rows);
  const totals = new Map<string, NonNullable<ReturnType<typeof rowTally>>['segments'][number]>();
  for (const row of rows) {
    for (const part of rowTally(row)?.segments ?? []) {
      if (part.count > 0) {
        totals.set(part.label, { ...part, count: part.count + (totals.get(part.label)?.count ?? 0) });
      }
    }
  }
  return (
    <span data-activity-tally className="ml-auto flex min-w-0 flex-wrap items-center justify-end gap-(--layout-gap)">
      {[...totals.values()].map(({ label, count, tone }, index) => {
        const Icon = Object.hasOwn(testMarks, label) ? testMarks[label as keyof typeof testMarks] : null;
        return (
          <IconText key={label} data-count-pair title={label} className={countPair}>
            {index > 0 && <span className="sr-only"> · </span>}
            {Icon && <Icon className={MARK_INK[tone]} />}
            <CountNumber value={String(count)} />
            <span className={Icon ? 'sr-only' : undefined}> {label}</span>
          </IconText>
        );
      })}
      {duration && <ActivityDuration duration={duration} />}
    </span>
  );
}

function stepDetails(row: ActivityRow, depth: number, groupLabel?: string) {
  const nested = depth > 0;
  const failed = row.state === 'failed';
  const running = row.state === 'running';
  const cancelled = row.state === 'cancelled';
  const presentation = row.presentation;
  const headline = testTitle(row) ?? workTitle(row) ?? presentation?.headline ?? row.fallback?.headline ?? row.operation;
  const error = stepError(row);
  const body = presentation && activityContentWithoutError(presentation.content, error?.text);
  // Keep the first tally visible without opening the details.
  const firstTally = body?.find((block) => block.type === 'tally');
  const content = firstTally ? body?.filter((block) => block !== firstTally) : body;
  // The team rows of the turn show what its subagents did. Their answers stay in their own
  // sessions, so a team call does not open into them here.
  const sections = TEAM_CALLS.has(row.operation) ? [] : (presentation?.sections ?? []);
  // A test run is a plain row: its counts stand in the head, its bar opens with the row.
  const testRun = isTestRun(row) && Boolean(firstTally);
  // A language tool row (check, format, REPL) stays a plain row; its detail opens with it.
  const languageRow = Boolean(languageKind(row));
  const rich = !languageRow && Boolean(firstTally || content?.some(hasSharedDetail) || sections.some((section) => section.content.some(hasSharedDetail)));
  const tone = stepTone(row);
  const summary = presentation ? '' : activityStepObject(row);
  // The head says WHAT the step was about — the authored summary, failed or not. WHY it
  // failed belongs to the body, said once, under the head, to a reader who opened it.
  // Without a summary, the head carries the outcome: what the work produced, after an arrow.
  // The tally counts the work, so a summary beside it says the same numbers a second time.
  const caption = firstTally ? '' : presentation?.summary || presentation?.outcome || '';
  const captionIsOutcome = Boolean(caption) && !presentation?.summary;
  const aside = presentation?.aside;
  const terminal = content?.find(
    (block): block is ActivityTerminalBlock => block.type === 'terminal',
  );
  // The group already has a heading. Its rows need the arguments that
  // distinguish repeated invocations. Let the available width limit the line.
  const groupedShell = row.presenter === 'shell' && groupLabel !== undefined;
  const lead = groupedShell
    ? terminal?.command.join(' ') || headline
    : row.presenter === 'shell'
      ? commandPreview(headline)
      : row.operation === 'grep' || row.operation === 'search'
        ? commandLabel(headline)
        : headline;
  const linkedSummary =
    Boolean(caption) && !captionIsOutcome && presentation?.summary_format === 'markdown';
  // A failed command says why on its own line: the reason is the news, and the head is full.
  const commandError = row.presenter === 'shell' && tone === 'error' && captionIsOutcome && !rich;
  const delta = activityStepDelta(row);
  // A running or stopped command has 0 until a time is measured.
  const unmeasured = row.duration_ms === 0 && (running || cancelled);
  const duration = testRun || unmeasured ? null : formatActivityDuration(row.duration_ms);
  // One Shell handle is ONE command: its receipt already joins every call on that handle,
  // so listing the calls again showed the same command two or three times.
  const shellHandle = row.presenter === 'shell' && row.handle_id !== undefined;
  const children = nested || shellHandle ? [] : (row.children ?? []);
  const hasChildren = children.length > 0;
  const Headline: 'p' | 'h4' = nested ? 'p' : 'h4';
  const diffs = row.evidence.filter((item): item is Extract<ActivityEvidence, { kind: 'diff' }> => item.kind === 'diff');
  const patch = row.operation === 'patch' && diffs.length === 1 ? diffs[0] : undefined;
  // A failed step says WHY once: the machine's own text when it left one, and
  // the engine's summary line only when it did not. There is no pill — a framed
  // word beside a filled red mark, under a verb that already says "refused",
  // was the same fact spelled a third time.
  const outcome = !error ? (row.error_summary ?? '') : '';
  // Only a file is a path the reader can open. Every other type (a Task, a shell
  // handle, a subagent, a Council message) is an engine reference, not a place.
  const touched = row.resources.filter(
    (resource) =>
      resource.type === 'file' &&
      resource.id !== summary &&
      !(row.operation === 'patch' && resource.id === presentation?.summary),
  );
  const object = countsVisibleFiles(summary, Math.min(touched.length, ACTIVITY_FILES_SHOWN))
    ? ''
    : summary;
  const showsOutcome = Boolean(outcome) && (!presentation || failed);
  const showsFiles = diffs.length === 0 && !hasChildren && touched.length > 0;
  // A chevron that opens onto nothing is a promise the row cannot keep, so a step
  // with no content, no outcome, no paths, no patch, no error and no grouped
  // changes wears none and answers no press.
  const openable =
    Boolean(content?.length) ||
    sections.length > 0 ||
    showsOutcome ||
    showsFiles ||
    diffs.length > 0 ||
    Boolean(error) ||
    hasChildren;

  const verbInHead = groupLabel !== undefined &&
    (groupLabel === lead || Boolean(GROUP_VERBS.get(groupLabel)?.includes(lead)));
  const argumentOnly =
    verbInHead && !rich && !linkedSummary && !cancelled && !testRun &&
    Boolean(object || (caption && !captionIsOutcome));
  // A command can be longer than the row. When the head ends in an outcome or only in
  // metadata, the command gives way first. For rich results, the title takes priority.
  const labelGivesWay = !rich && (captionIsOutcome || (!caption && !object));
  return {
    nested, running, cancelled, presentation, headline, error,
    firstTally, content, sections, testRun, rich,
    singleTest: !nested && groupLabel === undefined && isTestRun(row),
    tone, caption, captionIsOutcome, aside, terminal,
    groupedShell, lead, linkedSummary, commandError, delta, duration,
    children, hasChildren, Headline, diffs, patch, outcome,
    touched, object, showsOutcome, showsFiles, openable, argumentOnly, labelGivesWay,
  };
}

type StepDetails = ReturnType<typeof stepDetails>;
type StepProps = { row: ActivityRow; step: StepDetails };

function StepCaption({ row, step }: StepProps) {
  const { caption, argumentOnly, captionIsOutcome, linkedSummary, patch } = step;
  if (!caption) return null;
  return (
    <>
      {!argumentOnly && (
        <span aria-hidden="true" className="text-dialog-hint">
          {captionIsOutcome ? '→' : '·'}
        </span>
      )}
      <span
        data-activity-summary
        data-activity-outcome={captionIsOutcome || undefined}
        className={`min-w-0 truncate emphasis-regular text-dialog-hint ${
          captionIsOutcome ? 'max-w-[16ch] flex-auto sm:max-w-[24ch]' : 'flex-1'
        }`}
        title={caption}
      >
        {linkedSummary ? (
          <InlineMarkdown links>{caption}</InlineMarkdown>
        ) : row.operation === 'cat' ? (
          <ActivityPath {...readPathCaption(row.summary, caption)} />
        ) : row.operation === 'patch' ? (
          <ActivityPath id={caption} diff={patch} />
        ) : (
          caption
        )}
      </span>
    </>
  );
}

function StepMetadata({ step }: { step: StepDetails }) {
  const { delta, aside, rich, duration, running } = step;
  return (
    <>
      {delta.additions + delta.deletions > 0 ? ' ' : null}
      {delta.additions + delta.deletions > 0 && (
        <span className="ml-(--layout-fixed-5) shrink-0 face-app emphasis-regular text-dialog-hint figures-table">
          +{delta.additions} &minus;{delta.deletions}
        </span>
      )}
      {aside && (
        <span
          data-activity-aside
          className={`ml-auto hidden min-w-0 max-w-[24ch] shrink truncate face-app emphasis-regular text-dialog-hint [direction:rtl] sm:block ${rich ? 'border border-edge px-(--layout-compact)' : ''}`}
          title={aside}
        >
          {/* Cut the front, so the end state at the end stays. */}
          <bdi dir="ltr">{aside}</bdi>
        </span>
      )}
      {duration && (
        <ActivityDuration duration={duration} className={cn('ml-auto', aside && 'sm:ml-0')} />
      )}
      {running && (
        <span
          aria-label="Running"
          className={`ml-auto shrink-0 emphasis-regular text-code-duration ${aside ? 'sm:ml-0' : ''}`}
        >
          <LoadingIcon className="inline-block size-(--vis-icon-row) align-middle" />
        </span>
      )}
    </>
  );
}

// Devicon v2.17.0, original SVGs. See language-logos/LICENSE.
const logosByLanguage = new Map([
  ['rs', rustLogo], ['clj', clojureLogo], ['py', pythonLogo], ['js', javascriptLogo],
]);

function LanguageLogo({ language }: { language: string }) {
  const src = logosByLanguage.get(language);
  if (!src) return null;
  return language === 'rs'
    ? <span data-language-logo={language} aria-hidden="true" className={`${iconSize.action} shrink-0 bg-code-result`}
        style={{ mask: `url("${src}") center / contain no-repeat` }} />
    : <img data-language-logo={language} aria-hidden="true" alt="" className={`${iconSize.action} shrink-0`} src={src} />;
}

/** The logo names the language, so the text shows only the target. */
function TestName({ language, lead }: { language: string; lead: string }) {
  const target = lead.slice(language.length + 3);
  return <>
    <span className="sr-only">{language}</span>
    {target && <span className="min-w-0 truncate" title={lead}>{target}</span>}
  </>;
}

function StepName({ row, step, labelGivesWay }: StepProps & { labelGivesWay: boolean }) {
  const { presentation, lead, rich } = step;
  const language = testLanguage(row);
  if (language && !presentation?.trail?.length && (lead === language || lead.startsWith(language + ' · '))) {
    return <TestName language={language} lead={lead} />;
  }
  const shrink = labelGivesWay ? 'shrink-[100]' : '';
  if (presentation?.trail?.length) return <ActivityHeadline headline={lead} trail={presentation.trail} className={shrink} />;
  return (
    <span className={`min-w-0 ${rich ? '[overflow-wrap:anywhere]' : 'truncate'} ${shrink}`} title={stepNameTitle(row, step)}>
      {lead}
    </span>
  );
}

function stepNameTitle(row: ActivityRow, { groupedShell, lead, headline }: StepDetails) {
  if (groupedShell) return lead;
  return lead === headline ? activityStepHeadline(row) : undefined;
}

function StepLabel({ row, step, labelGivesWay }: StepProps & { labelGivesWay: boolean }) {
  const { rich, cancelled, testRun, tone } = step;
  const name = <StepName row={row} step={step} labelGivesWay={labelGivesWay} />;
  // No row draws a state icon. The outcome caption says how it ended; a screen reader hears the word.
  const marked = row.presenter !== 'shell' && (rich || cancelled || testRun);
  return marked || languageKind(row) ? (
    <span className="flex min-w-0 max-w-full items-center gap-(--layout-gap)">
      {step.singleTest && <span className="emphasis-heading">Tested</span>}
      {languageKind(row) && <LanguageLogo language={row.operation.split('.')[0]} />}
      {name}
      <span className="sr-only">, {stepWord(row, tone)}</span>
    </span>
  ) : name;
}

function stepDetailLayout({ labelGivesWay, rich }: StepDetails) {
  if (labelGivesWay) return 'shrink-0';
  return rich ? 'shrink-[10] justify-end' : '';
}

function StepDetail({ row, step }: StepProps) {
  const { rich, object, patch, linkedSummary, commandError, testRun } = step;
  return (
    <span
      className={`flex min-w-0 flex-auto items-baseline gap-x-(--layout-gap) ${stepDetailLayout(step)}`}
    >
      {object && (
        <>
        {' '}
        <span aria-hidden="true" className="text-dialog-hint">·</span>
        <span className="min-w-0 flex-1 truncate emphasis-regular text-dialog-hint" title={object}>
          {row.operation === 'cat' || row.operation === 'patch' ? (
            <ActivityPath id={object} diff={patch} />
          ) : (
            <ActivityText text={object} format={row.summary_format} />
          )}
        </span>
        </>
      )}
      {!rich && !linkedSummary && !commandError && <StepCaption row={row} step={step} />}
      {testRun && step.running && step.firstTally?.total !== undefined && (
        <span className="shrink-0 text-dialog-hint figures-table">
          {tallySum(step.firstTally.segments)} / {step.firstTally.total}
        </span>
      )}
      {(rich || !linkedSummary) && <StepMetadata step={step} />}
      {testRun && <TestCounts rows={[row]} />}
    </span>
  );
}

/** What a row under a group head is about: its path or its query, without the verb. */
function StepArgument({ row, step }: StepProps) {
  const { object, patch } = step;
  return (
    <span className="flex min-w-0 items-baseline">
      {object ? (
        <span className="min-w-0 truncate emphasis-regular text-dialog-hint" title={object}>
          {row.operation === 'cat' || row.operation === 'patch' ? (
            <ActivityPath id={object} diff={patch} />
          ) : (
            <ActivityText text={object} format={row.summary_format} />
          )}
        </span>
      ) : <StepCaption row={row} step={step} />}
    </span>
  );
}

function stepTriggerLayout({ openable, groupedShell }: StepDetails, separateSummary: boolean) {
  if (!openable) return 'flex gap-x-(--layout-gap)';
  if (separateSummary) return 'min-w-0 w-auto! max-w-[45%]';
  // Reserve the same space after every chevron, even for short commands.
  if (groupedShell) return 'grid grid-cols-[minmax(0,1fr)_auto_6em]';
  return 'min-w-0 max-w-full';
}

function StepHeading({ row, step, open, onToggle }: StepProps & { open: boolean; onToggle: () => void }) {
  const { Headline, rich, linkedSummary, nested, openable, argumentOnly, labelGivesWay } = step;
  const label = argumentOnly
    ? <StepArgument row={row} step={step} />
    : <StepLabel row={row} step={step} labelGivesWay={labelGivesWay} />;
  // Without a verb, the counts still end on the right edge, under the counts of the group.
  const detail = argumentOnly ? (
    <span className="ml-auto flex shrink-0 items-baseline gap-x-(--layout-gap)"><StepMetadata step={step} /></span>
  ) : <StepDetail row={row} step={step} />;
  const separateSummary = linkedSummary && !rich;
  const layout = stepTriggerLayout(step, separateSummary);
  return (
    <Headline
      className={`min-w-0 type-compact-control text-code-result ${rich ? 'py-(--layout-sm)' : ''} ${
        nested ? 'emphasis-regular' : 'emphasis-label'
      } ${separateSummary ? 'flex items-baseline gap-x-(--layout-gap)' : ''}`}
    >
      {openable ? (
        <CollapsibleTrigger
          open={open}
          variant="execution"
          size="sm"
          inlineChevron
          className={`rhythm-trace after:inset-y-0 ${layout}`}
          tally={detail}
          onClick={onToggle}
        >
          {label}
        </CollapsibleTrigger>
      ) : (
        <div
          className={`min-h-6 items-center ${layout} ${separateSummary ? 'min-w-0 max-w-[45%]' : ''}`}
        >
          {label}
          {detail}
        </div>
      )}
      {separateSummary && (
        <>
          <StepCaption row={row} step={step} />
          <StepMetadata step={step} />
        </>
      )}
    </Headline>
  );
}

function RichStepSummary({ step }: { step: StepDetails }) {
  const { caption, aside, captionIsOutcome, linkedSummary } = step;
  if (!caption && !aside) return null;
  return (
    <div className={`flex min-w-0 flex-wrap items-baseline gap-x-(--layout-gap) pb-(--layout-sm) face-app type-trace-caption text-dialog-hint ${caption ? '' : 'sm:hidden'}`}>
      {aside && <span className="sm:hidden">{aside}</span>}
      {caption && (
        <span data-activity-summary data-activity-outcome={captionIsOutcome || undefined}
          className="min-w-0 [overflow-wrap:anywhere]">
          {captionIsOutcome && '→ '}
          {linkedSummary ? <InlineMarkdown links>{caption}</InlineMarkdown> : caption}
        </span>
      )}
    </div>
  );
}

function StepBody({ row, step, depth }: StepProps & { depth: number }) {
  const { rich, aside, running, content, sections, showsOutcome, outcome,
    showsFiles, touched, diffs, hasChildren, error, children } = step;
  return (
    <div className={rich ? 'pb-(--layout-md)' : 'contents'}>
      {/* A phone has no room for the aside in the head line, so an open step shows it first. */}
      {!rich && aside && (
        <p
          data-activity-aside-body
          className="truncate px-(--layout-md) pb-(--layout-xs) face-app type-trace-caption text-dialog-hint sm:hidden"
        >
          {aside}
        </p>
      )}
      {content && content.length > 0 && (
        <ActivityBody content={content} running={running} isRich={rich} />
      )}
      {keyed(sections, (section) => JSON.stringify([section.trail, section.headline])).map(({ item: section, key }, index) => (
        <ActivitySectionView
          key={key}
          section={section}
          isRich={rich}
          running={running}
          className={
            rich ? `${index > 0 || !content?.length ? '' : 'mt-(--layout-md)'} border-t border-edge pt-(--layout-compact)` :
              index > 0 ? '' : content?.length ? 'mt-(--text-ui--line-height)' : 'mt-(--layout-xs)'
          }
        />
      ))}
      {showsOutcome && (
        <p className="whitespace-pre-wrap break-words type-trace-caption text-err-ink">{outcome}</p>
      )}
      {/* A GROUP'S PATHS BELONG TO ITS CHANGES, not to the group as well: the head
          carries every child's resource, so painting them here and again under each
          child is the same twelve paths printed twice. */}
      {showsFiles && <ActivityFiles resources={touched} />}
      {diffs.length > 0 && (
        <ActivityChanges diffs={diffs} files={hasChildren ? [] : touched} />
      )}
      {error && <ActivityError evidence={error} />}
      {hasChildren && (
        <ol data-activity-children={row.id} className="min-w-0 pl-(--layout-control-wide)">
          {children.map((child) => (
            <ActivityStep key={child.id} row={child} depth={depth + 1} />
          ))}
        </ol>
      )}
    </div>
  );
}

function ActivityStep({
  row,
  groupLabel,
  depth = 0,
  onToggle,
}: {
  row: ActivityRow;
  groupLabel?: string;
  depth?: number;
  onToggle?: (open: boolean) => void;
}) {
  // EVERY STEP OPENS SHUT — running, failed and grouped work too. A closed step is its
  // head line alone: the mark and the tone say how it went, and a press shows the rest.
  const [open, setOpen] = useState(false);
  const step = stepDetails(row, depth, groupLabel);
  const { rich, commandError, caption, firstTally, testRun, running, terminal } = step;
  const toggle = () => {
    setOpen(!open);
    onToggle?.(!open);
  };
  return (
    <li data-activity-row={row.id} data-activity-depth={depth} data-activity-rich={rich || undefined}
      className={`relative min-w-0 ${rich ? 'my-(--layout-sm) bg-panel outline -outline-offset-1 outline-edge' : ''}`}>
      <div className={`min-w-0 ${rich ? ACTIVITY_TEXT_INSET : ''}`}>
        <StepHeading row={row} step={step} open={open} onToggle={toggle} />
        {commandError && !open && <CommandError reason={caption} />}
        {rich && <RichStepSummary step={step} />}
        {firstTally && !testRun && (
          <div className="pb-(--layout-sm)">
            <TallyBar {...firstTally} />
          </div>
        )}
      </div>
      {!open && running && terminal && terminal.lines.length > 0 && (
        <ActivityTerminal block={terminal} tail={ACTIVITY_TERMINAL_TAIL} />
      )}
      {open && (
        <div className={`overflow-clip ${transcriptEnterClass}`}>
          <StepBody row={row} step={step} depth={depth} />
        </div>
      )}
    </li>
  );
}

function groupFacts(rows: readonly ActivityRow[]): string {
  const files = new Set(
    rows.flatMap((row) =>
      row.resources.filter((resource) => resource.type === 'file').map((resource) => resource.id),
    ),
  );
  const complete = rows.every(
    (row) => !row.is_truncated && row.resources.some((resource) => resource.type === 'file'),
  );
  const deltas = rows.map(activityStepDelta);
  const additions = deltas.reduce((sum, delta) => sum + delta.additions, 0);
  const deletions = deltas.reduce((sum, delta) => sum + delta.deletions, 0);
  return [
    files.size
      ? `${files.size} ${complete ? '' : 'known '}${files.size === 1 ? 'file' : 'files'}`
      : '',
    additions + deletions ? `+${additions} −${deletions}` : '',
  ]
    .filter(Boolean)
    .join(' · ');
}

/** The failed and cancelled counts of a group, drawn like the counts of the digest. */
function groupStates(rows: readonly ActivityRow[]): ActivityCostPart[] {
  return (['failed', 'cancelled'] as const).flatMap((state) => {
    const count = rows.filter(
      (row) =>
        row.state === state ||
        (state === 'failed' && row.state === 'succeeded' && row.presentation?.verdict === 'failed'),
    ).length;
    return count ? [activityStatePart(count, state)] : [];
  });
}

/** Coalesce read presentations, never the invocations used by counts, history or copy. */
function mergeReadRows(rows: readonly ActivityRow[]): ActivityRow[] {
  const groups: ActivityRow[][] = [];
  let previous: string | undefined;
  for (const row of rows) {
    const presentation = row.presentation;
    const key =
      row.operation === 'cat' &&
      row.state === 'succeeded' &&
      presentation?.headline === 'Read' &&
      presentation.content.every((block) => block.type === 'code') &&
      !presentation.sections?.length &&
      !row.children?.length &&
      !row.error_summary &&
      !row.evidence.some((item) => item.kind === 'error' || item.kind === 'diff')
        ? row.read_key
        : undefined;
    if (key && previous === key) groups[groups.length - 1].push(row);
    else groups.push([row]);
    previous = key ? key : undefined;
  }
  return groups.map((reads) => {
    const first = reads[0];
    if (reads.length === 1) return first;
    const summaries = reads.map((row) => row.presentation!.summary);
    const ranges = summaries.map((summary) => /^(.*) · lines (\d+–\d+)$/.exec(summary));
    const summary = ranges.every((range) => range !== null)
      ? `${ranges[0]![1]} · lines ${[...new Set(ranges.map((range) => range![2]))].join(', ')}`
      : [...new Set(summaries)].join('; ');
    return {
      ...first,
      argument_key: undefined,
      duration_ms: reads.every((row) => row.duration_ms !== undefined)
        ? reads.reduce((sum, row) => sum + row.duration_ms!, 0)
        : undefined,
      resources: [
        ...new Map(
          reads
            .flatMap((row) => row.resources)
            .map((resource) => [JSON.stringify([resource.type, resource.id]), resource]),
        ).values(),
      ],
      evidence: reads.flatMap((row) => row.evidence),
      is_truncated: reads.some((row) => row.is_truncated) || undefined,
      presentation: {
        ...first.presentation!,
        summary,
        // Keep separate excerpts, including overlaps and changed snapshots.
        content: reads.flatMap((row) => row.presentation!.content),
      },
    };
  });
}

/** Combine same-file patch previews, keeping the original invocations available for history. */
function mergePatchRows(rows: readonly ActivityRow[]): ActivityRow[] {
  const groups: ActivityRow[][] = [];
  let previous: string | undefined;
  for (const row of rows) {
    const diffs = row.evidence.filter((item): item is Extract<ActivityEvidence, { kind: 'diff' }> => item.kind === 'diff');
    const presentation = row.presentation;
    const target = diffs.length === 1 ? diffs[0].text : '';
    const eligible =
      row.operation === 'patch' &&
      row.state === 'succeeded' &&
      target.trim() &&
      !['diff', '[REDACTED]'].includes(target) &&
      !row.children?.length &&
      !row.error_summary &&
      !row.evidence.some((item) => !['diff', 'arguments', 'result'].includes(item.kind)) &&
      (presentation
        ? presentation.headline === 'Patched' &&
          !presentation.content.length &&
          !presentation.sections?.length
        : row.fallback?.headline === 'Edited' && row.fallback.object === target);
    if (eligible && previous === target) groups[groups.length - 1].push(row);
    else groups.push([row]);
    previous = eligible ? target : undefined;
  }
  return groups.map((patches) => {
    const first = patches[0];
    if (patches.length === 1) return first;
    const diffs = patches.flatMap((row) =>
      row.evidence.filter((item): item is Extract<ActivityEvidence, { kind: 'diff' }> => item.kind === 'diff'),
    );
    const lines = diffs.flatMap((diff) => diff.lines);
    // Keep the combined edit preview as short as a single one.
    let changes = 0;
    const end = first.fallback?.headline === 'Edited'
      ? lines.findIndex((line) => {
          if (line.kind === 'addition' || line.kind === 'deletion') changes++;
          return changes === 6;
        })
      : -1;
    const clipped = end >= 0 && end + 1 < lines.length;
    const mergedDiff: Extract<ActivityEvidence, { kind: 'diff' }> = {
      ...diffs[0],
      lines: clipped ? lines.slice(0, end + 1) : lines,
      additions: diffs.reduce((sum, diff) => sum + diff.additions, 0),
      deletions: diffs.reduce((sum, diff) => sum + diff.deletions, 0),
      modifications: diffs.reduce((sum, diff) => sum + diff.modifications, 0),
      is_truncated: clipped || diffs.some((diff) => diff.is_truncated),
      is_redacted: diffs.some((diff) => diff.is_redacted),
    };
    return {
      ...first,
      argument_key: undefined,
      duration_ms: patches.every((row) => row.duration_ms !== undefined)
        ? patches.reduce((sum, row) => sum + row.duration_ms!, 0)
        : undefined,
      resources: [
        ...new Map(
          patches
            .flatMap((row) => row.resources)
            .map((resource) => [JSON.stringify([resource.type, resource.id]), resource]),
        ).values(),
      ],
      evidence: [
        ...patches.flatMap((row) => row.evidence.filter((item) => item.kind !== 'diff')),
        mergedDiff,
      ],
      is_truncated: patches.some((row) => row.is_truncated) || undefined,
    };
  });
}

function GroupFacts({ facts, states, failed }: { facts: string; states: ReturnType<typeof groupStates>; failed: boolean }) {
  return (
    <span className={`ml-auto min-w-0 break-words text-right emphasis-regular figures-table ${failed ? 'text-err-ink' : 'text-dialog-hint'}`}>
      {facts}
      {states.length > 0 && (
        <>
          {facts && <span className="sr-only"> · </span>}
          <span className={facts ? 'ml-(--layout-gap)' : undefined}><ActivityTally parts={states} /></span>
        </>
      )}
    </span>
  );
}

function tallyFacts(rows: readonly ActivityRow[], lone?: ActivityRow) {
  if (!lone) return { facts: groupFacts(rows), states: groupStates(rows), failed: false };
  const { state, presentation } = lone;
  return { facts: presentation?.summary ?? '', states: [], failed: state === 'failed' || presentation?.verdict === 'failed' };
}

function GroupTally({ group, lone }: { group: OperationGroup; lone?: ActivityRow }) {
  const running = group.rows.filter((row) => row.state === 'running').length;
  // The counts ride in the disclosure's tally, after the chevron, so the mark that opens
  // this group stands beside the group's own name and keeps its secondary ink.
  const { facts, states, failed } = tallyFacts(group.rows, lone);
  const tests = group.rows.every((row) => isTestRun(row) && rowTally(row));
  const hasFacts = Boolean(facts) || states.length > 0;
  const duration = tests ? null : groupDuration(group.rows);
  return <>
    {tests && <TestCounts rows={group.rows} />}
    {!tests && hasFacts && <GroupFacts facts={facts} states={states} failed={failed} />}
    {duration && <ActivityDuration duration={duration} className={hasFacts ? undefined : 'ml-auto'} />}
    {running > 0 && <RunningCount count={running} className={tests || hasFacts ? undefined : 'ml-auto'} />}
  </>;
}

function groupListClass(group: OperationGroup, singleton: boolean) {
  if (singleton) return 'min-w-0';
  return cn('min-w-0', group.language === 'tests' && 'divide-y-0 [&>li]:border-0', transcriptEnterClass);
}

function groupsByArgument(group: OperationGroup) {
  // A single call already has the first invocation id used by argumentGroups.
  // Keep the keyed group so a later repeat preserves the open step.
  if (group.rows.length === 1) return [group];
  return argumentGroups(mergePatchRows(mergeReadRows(group.rows)), 'adjacent').map(({ id, rows }) => ({
    id, rows, label: activityStepObject(rows[0]) || group.label,
  }));
}

function ActivityGroup({
  group,
  parent,
  onStepToggle,
}: {
  group: OperationGroup;
  parent?: OperationGroup;
  onStepToggle?: (open: boolean) => void;
}) {
  const repeated = parent !== undefined;
  const { groupLabel, singleton, lone, title, logos, groupId, argumentsId } = groupHeading(group, parent);
  // EVERY GROUP OPENS SHUT. A panel that opens half unfolded — these rows showing, their
  // neighbours counted — hands the reader a shape nobody chose; it is only the order the rows
  // happened to arrive in. A lone row has no head of its own to press, so it carries the press
  // it did get into the head it grows: what someone chose to read never folds away under them.
  const [open, setOpen] = useState(false);
  const remember = singleton
    ? (value: boolean) => {
        setOpen(value);
        onStepToggle?.(value);
      }
    : undefined;
  const expanded = singleton || open;
  // Even live steps stay folded: the group's tally already reports running work.
  return (
    <li
      className={repeated ? 'min-w-0' : 'relative min-w-0 py-(--layout-hairline) pl-(--layout-xxl)'}
      data-activity-group={groupId}
      data-activity-arguments={argumentsId}
    >
      {!repeated && (
        <span aria-hidden="true" className="pointer-events-none absolute top-[7px] left-0 flex size-(--vis-icon-row) items-center bg-ink">
          <OperationIcon row={group.rows[0]} />
        </span>
      )}
      {!singleton && (
        <CollapsibleTrigger
          variant="execution"
          size="sm"
          inlineChevron
          open={open}
          className="rhythm-trace after:inset-y-0"
          tally={<GroupTally group={group} lone={lone} />}
          onClick={() => setOpen((value) => !value)}
        >
          {logos ? <>
            <span className="sr-only">{title}</span>
            <span aria-hidden="true" className="flex items-center gap-(--layout-xs) emphasis-heading">
              {title?.split(' (')[0]} {logos.map((lang) => <LanguageLogo key={lang} language={lang} />)}
            </span>
          </> : <span className="min-w-0 break-words emphasis-heading">{title}</span>}
        </CollapsibleTrigger>
      )}
      {expanded && (
        <ol
          className={groupListClass(group, singleton)}
          aria-label={singleton ? undefined : `${title} operations`}
        >
          {repeated || group.language
            ? group.rows.map((row) => (
                <ActivityStep key={row.id} row={row} groupLabel={groupLabel} onToggle={remember} />
              ))
            : groupsByArgument(group).map((argumentsGroup) => (
                <ActivityGroup
                  key={argumentsGroup.id}
                  group={argumentsGroup}
                  onStepToggle={remember}
                  parent={group}
                />
              ))}
        </ol>
      )}
    </li>
  );
}

function OperationIcon({ row }: { row: ActivityRow }) {
  const tone = row.signal === 'mutation' ? 'text-accent-ink'
    : row.signal === 'observation' ? 'text-code-syntax-keyword' : 'text-code-syntax-special';
  const size = `${iconSize.row} ${tone}`;
  if (isTestRun(row)) return <AppIcon name="checklist" className={size} />;
  if (row.presenter === 'shell') return <AppIcon name={operationIcon(row)} className={size} />;
  if (row.operation === 'grep' || row.operation === 'search') return <SearchIcon className={size} />;
  if (row.operation === 'attach') return <ImageIcon className={size} />;
  if (row.signal === 'mutation') return <PencilIcon className={size} />;
  return <AppIcon name={row.signal === 'observation' ? 'files' : 'activity'} className={size} />;
}

function ActivityThread({ activity }: { activity?: ActivityProjection }) {
  const groups = operationGroups(activity?.rows ?? [], 'adjacent');
  return (
    <ol aria-label="Operation groups" data-activity-chronology className="relative min-w-0 before:absolute before:inset-y-3.5 before:left-[7px] before:border-l before:border-edge-strong">
      {groups.map((group) => (
        <ActivityGroup key={group.id} group={group} />
      ))}
    </ol>
  );
}

function operationCount(activity: ActivityProjection): number {
  return Math.max(
    activity.history?.total ?? 0,
    activity.rows.length,
    Object.values(activity.counts).reduce((sum, count) => sum + count, 0),
  );
}

type LoadedActivity = { receipt: ActivityProjection; sameRevision: boolean };

/** One source, read whole: the band holds every retained operation, never a page of them. */
function ActivityHistoryThread({
  activities,
  historyKey,
  isOpen,
  loaded,
  setLoaded,
}: {
  activities: ActivityProjection[];
  historyKey: string;
  isOpen: boolean;
  loaded: Array<LoadedActivity | undefined>;
  setLoaded: React.Dispatch<React.SetStateAction<Array<LoadedActivity | undefined>>>;
}) {
  const source = useContext(ActivityHistoryContext);
  const [attempt, setAttempt] = useState(0);
  const [result, setResult] = useState<{ request: object; error: string }>();
  const pages = activities.map((activity, index) => {
    const cached = loaded[index]?.receipt;
    const embedded = activity.history;
    if (!cached?.history || !embedded) return activity;
    // A page read can see a newer revision before the embedded receipt catches up.
    if (cached.history.revision > embedded.revision) return cached;
    if (embedded.after === 0 && embedded.next_after === null) return activity;
    // The embedded page can split a cached group. Keep only the cached invocations
    // that the embedded page did not include.
    const latest = new Set<string>();
    const indexRow = (row: ActivityRow) => {
      latest.add(row.id);
      row.children?.forEach(indexRow);
    };
    activity.rows.forEach(indexRow);
    const keepUnseen = (row: ActivityRow): ActivityRow[] => {
      const children = row.children?.flatMap(keepUnseen);
      if (latest.has(row.id)) return children ?? [];
      if (!children) return [row];
      return children.length ? [{ ...row, children }] : [];
    };
    return {
      ...activity,
      rows: [...activity.rows, ...cached.rows.flatMap(keepUnseen)],
      history: cached.history,
    };
  });
  const page = mergeActivity(pages);
  // What the source still holds back, and what this screen is still short of.
  const incomplete = activities.some(
    (activity) =>
      activity.history && (activity.history.after > 0 || activity.history.next_after !== null),
  );
  const pending = pages.some((page) => page.history?.next_after != null);
  const read = async (index: number, signal: AbortSignal) => {
    const start = activities[index].history;
    if (!source || !start || (start.after === 0 && start.next_after === null)) return;
    // A receipt that already starts at the head keeps its rows; any other window is re-read.
    let rows: ActivityProjection['rows'] = start.after === 0 ? activities[index].rows : [];
    let after = start.after === 0 ? start.next_after : 0;
    let history = start;
    let sameRevision = true;
    while (after !== null) {
      const result = await source.load(start.id, after, '', signal);
      if (signal.aborted) return;
      const next = result.history;
      if (
        next?.id !== start.id ||
        next.after !== after ||
        (next.next_after !== null && next.next_after <= after)
      ) {
        throw new Error('Activity changed. Reload operations to view its latest history.');
      }
      rows = [...rows, ...result.rows];
      sameRevision = sameRevision && next.revision === start.revision;
      history = next;
      after = next.next_after;
    }
    // One commit for the whole walk: a live re-read must never shorten what is on screen.
    const complete = { ...activities[index], rows, history: { ...history, after: 0 } };
    setLoaded((current) => {
      const merged = [...current];
      merged[index] = { receipt: complete, sameRevision };
      return merged;
    });
  };
  const request = useMemo(
    () => isOpen && source && incomplete ? { attempt, historyKey, source } : null,
    [attempt, historyKey, incomplete, isOpen, source],
  );
  const busy = request !== null && result?.request !== request;
  const readPages = useEffectEvent((signal: AbortSignal) =>
    Promise.all(activities.map((_, index) => read(index, signal))),
  );
  const error = result?.request === request ? result.error : '';
  useEffect(() => {
    if (!request) return;
    const controller = new AbortController();
    const settle = (message: string) => {
      if (!controller.signal.aborted) setResult({ request, error: message });
    };
    void readPages(controller.signal).then(
      () => settle(''),
      (cause) => settle(cause instanceof Error ? cause.message : 'Activity could not be loaded.'),
    );
    return () => controller.abort();
  }, [request]);
  return (
    <div className="min-w-0" aria-busy={busy}>
      <ActivityThread activity={page} />
      {page.rows.length === 0 && !busy && (
        <p className="pb-(--layout-sm) type-trace-detail text-dialog-hint">No operations available.</p>
      )}
      {busy && pending && (
        <p role="status" className="pb-(--layout-sm) type-trace-detail text-dialog-hint">
          Loading operations…
        </p>
      )}
      {error && (
        <>
          <p role="alert" className="pb-(--layout-sm) type-trace-detail text-err-ink">
            {error}
          </p>
          <LoadMore aria-label="Reload operations" onClick={() => setAttempt((count) => count + 1)}>
            Reload operations
          </LoadMore>
        </>
      )}
      {incomplete && !source && (
        <p className="pb-(--layout-sm) type-trace-detail text-dialog-hint">Reconnect to load every operation.</p>
      )}
    </div>
  );
}

function activityHeadingParts(activity: ActivityProjection, total: number, partial: boolean, counted: boolean) {
  // A check that ran but failed, such as a test run with failures, counts as failed here.
  const stateCounts = { ...activity.counts, failed: activity.counts.failed + failedVerdicts(activity) };
  const states = (['running', 'failed', 'cancelled'] as const).flatMap((state) =>
    stateCounts[state] ? [activityStatePart(stateCounts[state], state)] : [],
  );
  return [
    ...(partial
      ? [{ text: `${total} ${total === 1 ? 'operation' : 'operations'}`, tone: '' }]
      : counted
        ? []
        : activityCostParts(activity)),
    ...(counted ? [] : states),
  ];
}

/** Joined execution band. Hiding it retains disclosure state and silences live re-announcements. */
export function ActivityPanel({
  activity: input,
  counted = false,
  inline = false,
}: {
  activity?: ActivityProjection | ActivityProjection[];
  /** The step digest above already counts this work and its failures. */
  counted?: boolean;
  inline?: boolean;
}) {
  const [expanded, setExpanded] = useState(false);
  const open = inline || expanded;
  const activities = Array.isArray(input) ? input : input ? [input] : [];
  const [loaded, setLoaded] = useState<Array<LoadedActivity | undefined>>([]);
  const sourceKey = activities.map((activity) => activity.history?.id ?? 'inline').join(':');
  const [seenSourceKey, setSeenSourceKey] = useState(sourceKey);
  if (seenSourceKey !== sourceKey) {
    setSeenSourceKey(sourceKey);
    setLoaded([]);
  }
  const activity = mergeActivity(activities);
  const total = activities.reduce((sum, activity) => sum + operationCount(activity), 0);
  const hasHistory = activities.some((activity) => activity.history);
  const historyKey = activities
    .map((activity) =>
      activity.history ? `${activity.history.id}:${activity.history.revision}` : 'inline',
    )
    .join(':');
  if (!total) return null;
  // Rows past a source's first page have not arrived, so count them plainly, not by kind.
  const partial = activities.some(
    (activity) =>
      activity.history && (activity.history.after > 0 || activity.history.next_after !== null),
  );
  const tally = inline && !partial ? [] : activityHeadingParts(activity, total, partial, counted);
  return (
    <section className="isolate min-w-0" aria-live="off" data-activity-axis>
      {inline ? (
        partial && <ActivityTally parts={tally} placement="trailing" />
      ) : (
        <div className="flex min-w-0 items-center gap-(--layout-gap)">
          <CollapsibleTrigger
            className="min-w-0 flex-1"
            variant="execution"
            inlineChevron
            tally={<ActivityTally parts={tally} placement="trailing" />}
            open={open}
            aria-label={open ? 'Collapse Activity' : 'Expand Activity'}
            onOpenChange={setExpanded}
          >
            <Text variant="band-label" ink="hint" className="shrink-0">ACTIVITY</Text>
          </CollapsibleTrigger>
        </div>
      )}
      <div hidden={!open}>
        {hasHistory ? (
          <ActivityHistoryThread
            key={sourceKey}
            historyKey={historyKey}
            activities={activities}
            isOpen={open}
            loaded={loaded}
            setLoaded={setLoaded}
          />
        ) : (
          <ActivityThread activity={activity} />
        )}
      </div>
    </section>
  );
}

function groupHeading(group: OperationGroup, parent?: OperationGroup) {
  if (group.language === 'tests' && group.rows.length === 1) {
    return { singleton: true, groupLabel: undefined, lone: undefined };
  }
  const operation = parent ?? group;
  const groupLabel = operation.rows.length > 1 || operation.language ? operation.label : undefined;
  const singleton = group.rows.length === 1 && !group.language;
  const lone = group.language && group.rows.length === 1 ? group.rows[0] : undefined;
  if (singleton) return { groupLabel, singleton, lone };
  const title = parent ? group.label : groupTitle(group.label);
  const languages = group.language
    ? [...new Set(group.rows.map((row) => row.operation.split('.')[0]))] : [];
  return {
    groupLabel, singleton, lone, title,
    logos: languages.length && languages.every((lang) => logosByLanguage.has(lang)) ? languages : undefined,
    groupId: parent ? undefined : group.id,
    argumentsId: parent ? group.id : undefined,
  };
}
