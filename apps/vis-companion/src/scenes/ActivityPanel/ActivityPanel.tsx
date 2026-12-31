import { ActivityTargets } from '@/components/ActivityTargets/ActivityTargets';
import { MARKDOWN_LOOK } from '@/lib/ui/markdown-look';
import { TimeLabel } from '@/components/TimeLabel/TimeLabel';
import { IconText } from '@/components/IconText/IconText';
import { cn } from '@/lib/utils';
import { ChevronIcon, CircleCheckIcon, CircleSlashIcon, CircleXIcon } from '@/components/Icons/Icons';
import { tallySum } from '@/lib/view-detail';
import { iconSize } from '@/lib/ui/classes';
import rustLogo from '@/scenes/ChatContent/language-logos/rust.svg?inline';
import clojureLogo from '@/scenes/ChatContent/language-logos/clojure.svg?inline';
import pythonLogo from '@/scenes/ChatContent/language-logos/python.svg?inline';
import javascriptLogo from '@/scenes/ChatContent/language-logos/javascript.svg?inline';
import { keyed } from '@/lib/keyed';
import { ShellView } from '@/components/ShellView/ShellView';
import { Fragment, type ReactNode, useContext, useLayoutEffect, useRef, useState } from 'react';
import { commandLabel } from '@/lib/digest-caption';
import { shellCaption, shellLabels, type ShellIcon } from '@/lib/shell-caption';
import { BadgeRow } from '@/components/BadgeRow/BadgeRow';
import { CompareGrid } from '@/components/CompareGrid/CompareGrid';
import { NumberedCode } from '@/components/NumberedCode/NumberedCode';
import { StepsRows } from '@/components/StepsRows/StepsRows';
import { TallyBar } from '@/components/TallyBar/TallyBar';
import { MARK_INK, TONE_WORD } from '@/lib/view-ink';
import { transcriptEnterClass } from '@/scenes/ChatContent/ChatContent';
import { ActivityDiff } from '@/components/ActivityDiff/ActivityDiff';
import { SyntaxCodeBlock } from '@/components/SyntaxCodeBlock/SyntaxCodeBlock';
import { InlineMarkdown, Markdown } from '@/components/Markdown/Markdown';
import { ButtonBase, InlineButton, LoadMore } from '@/components/Button/Button';
import { TranscriptDetails } from '@/components/TranscriptDetails/TranscriptDetails';
import { Text } from '@/components/Text/Text';
import { CollapsibleTrigger, CollapsibleContent } from '@/components/Collapsible/Collapsible';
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
  visibleTargets,
  searchCaption,
  searchCaptionParts,
  searchDescription,
  receiptHeadline,
  mergeActivity,
  type OperationGroup,
} from '@/lib/activity';
import { fileName } from '@/lib/session-file';
import { homeifyPath, rootRelativePath } from '@/lib/path';
import { AppIcon, ArrowOutIcon, CameraIcon, DeviceIcon, GitHubMark, LoadingIcon, ImageIcon, PackageIcon, PencilIcon, SearchIcon, SelectToolIcon } from '@/components/Icons/Icons';
import { ReviewPathContext, useOpenPath } from '@/lib/open-path';
import { useSessionRoots } from '@/lib/session-roots';
import { type ActivityCostPart, ActivityAttachmentContext, activityStatePart, activitySummary } from './activity-parts';
export type { ActivityCostPart } from './activity-parts';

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
  if (row.presentation) return receiptHeadline(row) ?? row.presentation.headline;
  return [receiptHeadline(row) ?? row.operation, activityStepObject(row)].filter(Boolean).join(' · ');
}

function TallyMark({ icon }: { icon: NonNullable<ActivityCostPart['icon']> }) {
  switch (icon) {
    case 'failure': return <CircleXIcon className="text-err" />;
    case 'cancelled': return <CircleSlashIcon />;
    case 'mutation': return <PencilIcon />;
    case 'observation': return <AppIcon name="files" />;
    case 'verification': return <AppIcon name="checklist" />;
    case 'external': return <AppIcon name="globe" />;
    default: return <ShellMark icon={icon} className={iconSize.row} />;
  }
}

function RunningCount({ count, className }: { count: number; className?: string }) {
  return (
    <span className={cn('type-activity-meta inline-flex items-center gap-(--layout-xs) align-middle', className)} title={`${count} running`}>
      <LoadingIcon className="size-(--icon-row)" />
      {count > 1 && <span data-running-count aria-hidden="true">{count}</span>}
      <span className="sr-only">{count} running</span>
    </span>
  );
}

// Activity and test counts share the same right-aligned columns.
const countPair = 'type-activity-meta emphasis-regular spacing-default';
function CountNumber({ value }: { value: string }) {
  return <span data-count-digits={value.length} className="text-left">{value}</span>;
}

export function ActivityTally({
  parts,
  placement,
}: {
  parts: readonly ActivityCostPart[];
  placement?: 'inline' | 'trailing' | 'popup';
}) {
  return (
    <Text variant="tally" className={cn(
      placement === 'trailing' && 'ml-auto min-w-0 break-words text-right',
      placement === 'popup' && 'flex flex-wrap items-center justify-end',
    )}>
      {parts.map((part, index) => {
        if (part.icon) {
          const split = part.text.indexOf(' ');
          return (
            <Fragment key={part.text}>
              {index > 0 && <span className="sr-only"> · </span>}
              <IconText
                data-count-pair
                title={placement === 'popup' ? undefined : part.text}
                className={`${countPair} align-middle ${index ? 'ml-(--layout-gap)' : ''} ${part.tone}`}
              >
                <TallyMark icon={part.icon} />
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

export function ActivityMore({ parts }: { parts: readonly ActivityCostPart[] }) {
  return (
    <TranscriptDetails label="More activity counts" trigger={
      <ButtonBase type="button" className={cn(
        'relative shrink-0 type-activity-meta emphasis-regular figures-table text-code-duration',
        'hover:text-accent-ink focus-visible:text-accent-ink focus-visible:outline-none aria-expanded:text-accent-ink',
        "after:absolute after:-inset-x-(--layout-compact) after:-inset-y-(--layout-md) after:content-['']",
      )}>
        <sup className="type-activity-count">+{parts.length}</sup>
      </ButtonBase>
    }>
      <ActivityTally parts={parts} placement="popup" />
    </TranscriptDetails>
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
  const content = label ? (
    <span className="max-w-full shrink-0 truncate">{label}</span>
  ) : (
    <>
      {directory && <span className="truncate">{directory}</span>}
      <span className="max-w-full shrink-0 truncate">{name}</span>
    </>
  );
  const words = <code className={cn(MARKDOWN_LOOK.code, 'flex min-w-0')}>{content}</code>;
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
          <ArrowOutIcon className="size-(--icon-row)" />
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
      <CollapsibleTrigger className="type-control-badge text-code-result"
        open={open}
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
            wears the error's own red, the trace under it the message ink. --palette-dialog-hint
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

/** Output lines that a closed, running Shell step shows under its head. */
const ACTIVITY_SHELL_TAIL = 3;

type ActivityShellBlock = Extract<ActivityContent[number], { type: 'shell' }>;

// The head is the command itself, on one line. Only the width of the row cuts it.
function commandPreview(command: string) {
  return command.trim().replace(/\s*\n\s*/g, ' ') || 'shell command';
}

function runIdentity([block]: ActivityContent[number][]) {
  if ('attachment_id' in block) return block.attachment_id;
  if (block.type === 'shell') return JSON.stringify(block.command);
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
                className={`${ACTIVITY_TEXT_INSET} type-trace-caption emphasis-strong text-code-result ${index > 0 ? 'mt-(--layout-md)' : 'mt-(--text-scale-meta--line-height)'}`}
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
          case 'shell':
            return <ShellView key={key} {...block} />;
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
          size="sm"
          className={`text-code-result ${stacked ? 'col-start-1 row-start-1 min-w-0 items-start [&>svg]:mt-(--layout-line)' : linkedSummary ? 'min-w-0 w-auto! max-w-[45%]' : 'min-w-0 max-w-full'}`}
          tally={separateSummary ? undefined : summary || undefined}
          onClick={onToggle}
        >
          {label}
        </CollapsibleTrigger>
      ) : (
        <div className="col-start-1 row-start-1 flex min-h-(--layout-activity-row) min-w-0 flex-auto items-start gap-x-(--layout-gap)">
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
  const ended = row.presentation?.content.some((block) => block.type === 'shell' && block.exit !== undefined);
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
    <TimeLabel clock inheritTypography aria-label={`Duration ${duration}`} className={cn('type-activity-meta emphasis-regular', className)}>{duration}</TimeLabel>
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
  const headline = testTitle(row) ?? workTitle(row) ?? receiptHeadline(row) ?? row.operation;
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
  const search = row.operation === 'grep' && row.presenter !== 'shell';
  const command = row.presenter === 'shell' ? shellCaption(row) : undefined;
  const named = command?.icon === 'terminal' ? undefined : command;
  const gitFile = named?.icon === 'git' ? named.file : undefined;
  const raw = presentation || named ? '' : activityStepObject(row);
  const query = raw || presentation?.summary;
  const targets = search && query ? searchCaptionParts(query) : undefined;
  const summary = raw && targets ? targets.prefix + targets.names.join(', ') : raw;
  // The head says WHAT the step was about — the authored summary, failed or not. WHY it
  // failed belongs to the body, said once, under the head, to a reader who opened it.
  // Without a summary, the head carries the outcome: what the work produced, after an arrow.
  // The tally counts the work, so a summary beside it says the same numbers a second time.
  const caption = firstTally ? '' : search && presentation?.summary
    ? searchCaption(presentation.summary) : presentation?.summary || presentation?.outcome || '';
  const captionIsOutcome = Boolean(caption) && !presentation?.summary;
  const aside = presentation?.aside;
  const shell = content?.find(
    (block): block is ActivityShellBlock => block.type === 'shell',
  );
  // The group already has a heading. Its rows need the arguments that
  // distinguish repeated invocations. Let the available width limit the line.
  const groupedShell = row.presenter === 'shell' && groupLabel !== undefined;
  const lead = gitFile ? 'Git reading' : named ? named.title : groupedShell
    ? shell?.command.join(' ') || headline
    : row.presenter === 'shell'
      ? commandPreview(headline)
      : row.operation === 'grep'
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
  const children = nested ? [] : (row.children ?? []);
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
  const object = gitFile ? fileName(gitFile) : countsVisibleFiles(summary, Math.min(touched.length, ACTIVITY_FILES_SHOWN))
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

  const argumentOnly =
    groupLabel === lead && !rich && !linkedSummary && !cancelled && !testRun &&
    Boolean(object || (caption && !captionIsOutcome));
  // A command can be longer than the row. When the head ends in an outcome or only in
  // metadata, the command gives way first. For rich results, the title takes priority.
  const labelGivesWay = !rich && (captionIsOutcome || (!caption && !object));
  return {
    targets,
    nested, running, cancelled, presentation, headline, error,
    firstTally, content, sections, testRun, rich,
    singleTest: !nested && groupLabel === undefined && isTestRun(row),
    tone, caption, captionIsOutcome, aside, shell,
    groupedShell, lead, linkedSummary, commandError, delta, duration,
    named, gitFile,
    inlineMark: named && groupedShell && groupLabel !== shellLabels[named.icon] ? named.icon : undefined,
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
      {!argumentOnly && ' '}
      {!argumentOnly && captionIsOutcome && <span aria-hidden="true" className="text-dialog-hint">→</span>}
      <span
        data-activity-summary
        data-activity-outcome={captionIsOutcome || undefined}
        className={`min-w-0 truncate emphasis-regular text-dialog-hint ${
          captionIsOutcome ? 'max-w-[16ch] flex-auto @min-[40rem]/activity:max-w-[24ch]' : 'flex-1'
        }`}
        title={caption}
      >
        {linkedSummary ? (
          <InlineMarkdown links>{caption}</InlineMarkdown>
        ) : step.targets && !captionIsOutcome ? (
          <>{step.targets.prefix}<ActivityTargets names={step.targets.names} /></>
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
        <span className="ml-(--layout-fixed-5) shrink-0 face-app type-activity-meta emphasis-regular text-dialog-hint figures-table">
          +{delta.additions} &minus;{delta.deletions}
        </span>
      )}
      {aside && (
        <span
          data-activity-aside
          className={`ml-auto hidden min-w-0 max-w-[24ch] shrink truncate face-app type-activity-meta emphasis-regular text-dialog-hint [direction:rtl] @min-[40rem]/activity:block ${rich ? 'border border-edge px-(--layout-compact)' : ''}`}
          title={aside}
        >
          {/* Cut the front, so the end state at the end stays. */}
          <bdi dir="ltr">{aside}</bdi>
        </span>
      )}
      {duration && (
        <ActivityDuration duration={duration} className={cn('ml-auto', aside && '@min-[40rem]/activity:ml-0')} />
      )}
      {running && (
        <span
          aria-label="Running"
          className={`ml-auto shrink-0 type-activity-meta emphasis-regular text-code-duration ${aside ? '@min-[40rem]/activity:ml-0' : ''}`}
        >
          <LoadingIcon className="inline-block size-(--icon-row) align-middle" />
        </span>
      )}
    </>
  );
}

// Devicon v2.17.0, original SVGs. See language-logos/LICENSE.
const logosByLanguage = new Map([
  ['rs', rustLogo], ['clj', clojureLogo], ['py', pythonLogo], ['js', javascriptLogo],
]);

function LanguageLogo({ language, className = iconSize.text }: { language: string; className?: string }) {
  const src = logosByLanguage.get(language);
  if (!src) return null;
  return language === 'rs'
    ? <span data-language-logo={language} aria-hidden="true" className={`${className} shrink-0 self-center bg-code-result`}
        style={{ mask: `url("${src}") center / contain no-repeat` }} />
    : <img data-language-logo={language} aria-hidden="true" alt="" className={`${className} shrink-0 self-center`} src={src} />;
}

const shellMarks = {
  git: 'branch', files: 'files', search: 'search', read: 'book', terminal: 'terminal',
  process: 'activity', network: 'globe', build: 'tools', image: 'image', vis: 'app',
  time: 'clock', checks: 'checklist', text: 'code', environment: 'settings', mac: 'app',
  tools: 'tools', database: 'database', agent: 'chat', compare: 'review', media: 'image',
  script: 'code', browser: 'globe',
} as const;

function ShellMark({ icon, className }: { icon: ShellIcon; className: string }) {
  switch (icon) {
    case 'github': return <GitHubMark className={className} />;
    case 'desktop': return <SelectToolIcon className={className} />;
    case 'screenshot': return <CameraIcon className={className} />;
    case 'mobile': case 'simulator': return <DeviceIcon className={className} />;
    case 'npm': return <PackageIcon className={className} />;
    case 'cargo': return <LanguageLogo language="rs" className={className} />;
    case 'node': return <LanguageLogo language="js" className={className} />;
    case 'python': return <LanguageLogo language="py" className={className} />;
    case 'clojure': return <LanguageLogo language="clj" className={className} />;
    default: return <AppIcon name={shellMarks[icon]} className={className} />;
  }
}

function CommandName({ action }: { action: ReturnType<typeof shellCaption> }) {
  if (action.file) return <>Running <ActivityTargets names={[fileName(action.file)]} /></>;
  if (action.query) {
    const { prefix, names } = searchCaptionParts(action.query);
    return <>{action.title} {prefix}<ActivityTargets names={names} /></>;
  }
  return action.title;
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
      {step.named && !step.gitFile ? <CommandName action={step.named} /> : lead}
    </span>
  );
}

function stepNameTitle(row: ActivityRow, { groupedShell, lead, headline, named }: StepDetails) {
  if (named) return commandPreview(named.command);
  if (groupedShell) return lead;
  return lead === headline ? activityStepHeadline(row) : undefined;
}

function StepLabel({ row, step, labelGivesWay }: StepProps & { labelGivesWay: boolean }) {
  const { rich, cancelled, testRun, tone } = step;
  const name = <StepName row={row} step={step} labelGivesWay={labelGivesWay} />;
  // No row draws a state icon. The outcome caption says how it ended; a screen reader hears the word.
  const marked = row.presenter !== 'shell' && (rich || cancelled || testRun);
  if (step.inlineMark) return (
    <span className="flex min-w-0 items-center gap-(--layout-gap)">
      <ShellMark icon={step.inlineMark} className={cn(iconSize.row, 'shrink-0 text-code-syntax-special')} />
      {name}
    </span>
  );
  return marked || languageKind(row) ? (
    <span className="flex min-w-0 max-w-full items-center gap-(--layout-gap)">
      {step.singleTest && <span className="emphasis-heading">Tests</span>}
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

function StepTarget({ row, step }: StepProps) {
  const { object, patch, targets } = step;
  if (step.gitFile) return <ActivityTargets names={[object]} />;
  if (row.operation === 'cat' || row.operation === 'patch') return <ActivityPath id={object} diff={patch} />;
  if (targets) return <>{targets.prefix}<ActivityTargets names={targets.names} /></>;
  if (row.operation === 'ls') return <ActivityTargets names={[homeifyPath(object)]} />;
  return <ActivityText text={object} format={row.summary_format} />;
}

function StepDetail({ row, step }: StepProps) {
  const { rich, object, linkedSummary, commandError, testRun } = step;
  return (
    <span
      className={`flex min-w-0 flex-auto items-baseline gap-x-(--layout-gap) ${stepDetailLayout(step)}`}
    >
      {object && (
        <>
        {' '}
        <span className={cn('min-w-0 flex-1 truncate emphasis-regular text-dialog-hint', step.gitFile && 'type-activity-meta')} title={step.gitFile ?? object}>
          <StepTarget row={row} step={step} />
        </span>
        </>
      )}
      {!rich && !linkedSummary && !commandError && <StepCaption row={row} step={step} />}
      {testRun && step.running && step.firstTally?.total !== undefined && (
        <span className="shrink-0 type-activity-meta text-dialog-hint figures-table">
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
  const { object } = step;
  return (
    <span className="flex min-w-0 items-baseline">
      {object ? (
        <span className="min-w-0 truncate emphasis-regular text-dialog-hint" title={object}>
          <StepTarget row={row} step={step} />
        </span>
      ) : <StepCaption row={row} step={step} />}
    </span>
  );
}

function stepTriggerLayout({ openable }: StepDetails, separateSummary: boolean) {
  if (!openable) return 'flex gap-x-(--layout-compact)';
  if (separateSummary) return 'min-w-0 w-auto! max-w-[45%]';
  return 'min-w-0 max-w-full';
}

/** Reserve the column after the chevron so short verbs stay next to it. */
function ActivityVerb({ open, children }: { open?: boolean; children: ReactNode }) {
  return (
    <span className="activity-verb flex max-w-1/2 shrink-0 items-center gap-(--layout-compact)">
      {children}
      {open !== undefined && <ChevronIcon open={open} className={cn(iconSize.mark, 'shrink-0')} />}
    </span>
  );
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
  const column = !argumentOnly && !labelGivesWay && !nested && !rich && !step.named && !step.groupedShell && !step.presentation?.trail?.length;
  const verb = column ? <ActivityVerb open={openable ? open : undefined}>{label}</ActivityVerb> : label;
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
          size="sm"
          chevron={column ? 'none' : 'right'}
          className={`text-code-result min-h-(--layout-activity-row) rhythm-trace after:inset-y-0 ${layout}`}
          tally={detail}
          onClick={onToggle}
        >
          {verb}
        </CollapsibleTrigger>
      ) : (
        <div
          className={`min-h-(--layout-activity-row) items-center ${layout} ${separateSummary ? 'min-w-0 max-w-[45%]' : ''}`}
        >
          {verb}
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
    <div className={`flex min-w-0 flex-wrap items-baseline gap-x-(--layout-gap) pb-(--layout-sm) face-app type-trace-caption text-dialog-hint ${caption ? '' : '@min-[40rem]/activity:hidden'}`}>
      {aside && <span className="min-w-0 [overflow-wrap:anywhere] @min-[40rem]/activity:hidden">{aside}</span>}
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
          className="px-(--layout-md) pb-(--layout-xs) face-app type-trace-caption text-dialog-hint [overflow-wrap:anywhere] @min-[40rem]/activity:hidden"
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
              index > 0 ? '' : content?.length ? 'mt-(--text-scale-ui--line-height)' : 'mt-(--layout-xs)'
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
  const { rich, commandError, caption, firstTally, testRun, running, shell } = step;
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
      {!open && running && shell && shell.output.length > 0 && (
        <ShellView {...shell} tail={ACTIVITY_SHELL_TAIL} />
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

/** Coalesce read presentations, never the invocations used by counts or copy. */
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

/** Combine same-file patch previews, keeping the original invocations. */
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
    <span className={`ml-auto min-w-0 max-w-1/2 shrink-0 truncate text-right type-activity-meta emphasis-regular figures-table ${failed ? 'text-err-ink' : 'text-dialog-hint'}`}>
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

/** Operations whose argument is a path. */
const FILE_OPERATIONS: ReadonlySet<string> = new Set(['cat', 'ls', 'patch']);

function argumentLabel(row: ActivityRow) {
  const object = activityStepObject(row);
  return FILE_OPERATIONS.has(row.operation) ? homeifyPath(object) : object;
}

function groupsByArgument(group: OperationGroup) {
  // A single call already has the first invocation id used by argumentGroups.
  // Keep the keyed group so a later repeat preserves the open step.
  if (group.rows.length === 1) return [group];
  return argumentGroups(mergePatchRows(mergeReadRows(group.rows)), 'adjacent').map(({ id, rows }) => ({
    id, rows, label: argumentLabel(rows[0]) || group.label,
  }));
}

function previewTarget(row: ActivityRow): string {
  if (row.presenter === 'shell') {
    const caption = shellCaption(row);
    if (caption.query) return searchCaption(caption.query);
    if (caption.file) return fileName(caption.file);
    return caption.icon === 'terminal' ? commandPreview(caption.command) : caption.title;
  }
  const shell = row.presentation?.content.find((block) => block.type === 'shell');
  if (shell) return commandPreview(shell.command.join(' '));
  const target = (row.summary !== row.operation && row.summary) || row.fallback?.object ||
    testTitle(row) || workTitle(row) || row.presentation?.summary || receiptHeadline(row);
  return target?.trim().replace(/\s*\n\s*/g, ' ') ?? '';
}

function previewNames(group: OperationGroup) {
  const targets = [...new Set(group.rows.map(previewTarget).filter(name => name && name !== group.label))];
  if (!FILE_OPERATIONS.has(group.rows[0].operation)) return targets;
  const files = targets.map(fileName);
  return new Set(files).size === targets.length ? files : targets.map(homeifyPath);
}

let previewCanvas: CanvasRenderingContext2D | null | undefined;

// Let the full caption size the flex item even when the visible prefix is short.
// The remaining width already excludes the name, chevron, counters and clock.
function GroupPreview({ names, code }: { names: string[]; code: boolean }) {
  const ref = useRef<HTMLSpanElement>(null);
  const [count, setCount] = useState(names.length);
  const full = names.join(', ');
  useLayoutEffect(() => {
    const node = ref.current;
    if (!node) return;
    const measure = () => {
      const width = node.getBoundingClientRect().width;
      if (!width) return;
      if (names.length === 1 || (!code && node.scrollWidth <= node.clientWidth)) return setCount(names.length);
      const context = previewCanvas ??= document.createElement('canvas').getContext('2d');
      if (!context) return;
      const sample = node.querySelector('code');
      const style = getComputedStyle(sample ?? node);
      const inset = sample ? parseFloat(style.paddingLeft) + parseFloat(style.paddingRight)
        + parseFloat(style.marginLeft) + parseFloat(style.marginRight) : 0;
      context.font = style.font || `${style.fontWeight} ${style.fontSize} ${style.fontFamily}`;
      context.letterSpacing = style.letterSpacing === 'normal' ? '0px' : style.letterSpacing;
      const fits = (text: string, size: number) => context.measureText(text).width + size * inset <= width;
      setCount(visibleTargets(names, fits));
    };
    measure();
    const observer = new ResizeObserver(measure);
    observer.observe(node);
    return () => observer.disconnect();
  }, [names, code]);
  const remaining = names.length - count;
  return (
    <span ref={ref} title={full} aria-label={full}
      className={cn('min-w-0 shrink-[100] overflow-hidden whitespace-nowrap emphasis-regular text-dialog-hint before:invisible before:block before:h-0 before:content-[attr(title)]', code && 'grow')}>
      <span className="flex min-w-0">
        <span className="truncate">{code ? <ActivityTargets names={names.slice(0, count)} /> : names.slice(0, count).join(', ')}</span>
        {remaining > 0 && <span className="shrink-0 whitespace-pre">{' +' + remaining}</span>}
      </span>
    </span>
  );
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
  const search = !singleton && !parent && group.rows[0].operation === 'grep' && group.rows[0].presenter !== 'shell';
  const verbChevron = !repeated && !logos;
  const expanded = singleton || (open && !search);
  const names = expanded || parent || search ? [] : previewNames(group);
  const description = search ? searchDescription(group.rows.map(previewTarget)) : [];
  const files = FILE_OPERATIONS.has(group.rows[0].operation);
  const preview = names.length > 0 ? <GroupPreview names={names} code={files} /> : null;
  // Even live steps stay folded: the group's tally already reports running work.
  return (
    <li
      className={repeated ? 'min-w-0' : 'relative min-w-0 py-(--layout-hairline) pl-(--layout-xxl)'}
      data-activity-group={groupId}
      data-activity-arguments={argumentsId}
    >
      {!repeated && (
        <span aria-hidden="true" className="activity-icon pointer-events-none absolute left-0 flex size-(--icon-row) items-center bg-ink">
          <OperationIcon group={group} />
        </span>
      )}
      {search && <>
        <div className="flex min-w-0 min-h-(--layout-activity-row) items-center gap-(--layout-compact) rhythm-trace face-app type-compact-control text-code-result">
          <span className="activity-verb emphasis-heading">{title}</span>
          <span className="min-w-0 truncate emphasis-regular text-dialog-hint" title={description.map(part => part.prefix + part.names.join(', ')).join('')}>
            {description.map(part => <Fragment key={part.prefix}>{part.prefix}<ActivityTargets names={part.names} /></Fragment>)}
          </span>
          <GroupTally group={group} />
        </div>
        {group.rows.map(row => {
          const error = stepError(row);
          if (error) return <ActivityError key={row.id} evidence={error} />;
          return row.state === 'failed' && row.error_summary ? <CommandError key={row.id} reason={row.error_summary} /> : null;
        })}
      </>}
      {!singleton && !search && (
        <CollapsibleTrigger
          size="sm"
          chevron={verbChevron ? 'none' : 'right'}
          open={open}
          className="text-code-result min-h-(--layout-activity-row) rhythm-trace after:inset-y-0"
          tally={<GroupTally group={group} lone={lone} />}
          onClick={() => setOpen((value) => !value)}
        >
          {logos ? <>
            <span className="sr-only">{title}</span>
            <span aria-hidden="true" className="flex items-center gap-(--layout-xs) emphasis-heading">
              {title?.split(' (')[0]} {logos.map((lang) => <LanguageLogo key={lang} language={lang} />)}
            </span>
          </> : verbChevron ? (
            <ActivityVerb open={open}>
              <span className="truncate emphasis-heading">{title}</span>
            </ActivityVerb>
          ) : <span className="max-w-1/2 shrink-0 truncate emphasis-heading">{title}</span>}
          {preview}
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

function OperationIcon({ group }: { group: OperationGroup }) {
  const row = group.rows[0];
  const tone = row.signal === 'mutation' ? 'text-accent-ink'
    : row.signal === 'observation' ? 'text-code-syntax-keyword' : 'text-code-syntax-special';
  const size = `${iconSize.row} ${tone}`;
  if (isTestRun(row)) return <AppIcon name="checklist" className={size} />;
  if (row.presenter === 'shell') {
    const icon = shellCaption(row).icon;
    return <ShellMark icon={group.label === shellLabels[icon] ? icon : 'terminal'} className={size} />;
  }
  if (row.operation === 'grep') return <SearchIcon className={size} />;
  if (row.operation === 'attach') return <ImageIcon className={size} />;
  if (row.signal === 'mutation') return <PencilIcon className={size} />;
  return <AppIcon name={row.signal === 'observation' ? 'files' : 'activity'} className={size} />;
}

function shellGroupLabel(rows: ActivityRow[]) {
  if (rows.length === 1) return shellLabels[shellCaption(rows[0]).icon];
  const icons = new Set<ShellIcon>();
  for (const row of rows) {
    if (row.presenter !== 'shell') return shellLabels.terminal;
    const icon = shellCaption(row).icon;
    if (icon === 'terminal') return shellLabels.terminal;
    icons.add(icon);
  }
  const [first, second] = icons;
  if (!second) return shellLabels[first];
  return icons.size === 2
    ? `${shellLabels[first]} + ${shellLabels[second]}`
    : `${shellLabels[first]}, ${shellLabels[second]}…`;
}

function ActivityThread({ activity }: { activity: ActivityProjection }) {
  const groups = operationGroups(activity.rows, 'adjacent');
  return (
    <ol aria-label="Operation groups" data-activity-chronology className="relative min-w-0 before:absolute before:border-l before:border-edge-strong">
      {groups.map((group) => {
        const first = group.rows[0];
        if (first.presenter !== 'shell') return <ActivityGroup key={group.id} group={group} />;
        const label = shellGroupLabel(group.rows);
        return <ActivityGroup key={group.id} group={{ ...group, label }} />;
      })}
    </ol>
  );
}

function operationCount(activity: ActivityProjection): number {
  return Math.max(
    activity.rows.length,
    Object.values(activity.counts).reduce((sum, count) => sum + count, 0),
  );
}

function activityHeadingParts(activity: ActivityProjection) {
  // A check that ran but failed, such as a test run with failures, counts as failed here.
  const stateCounts = { ...activity.counts, failed: activity.counts.failed + failedVerdicts(activity) };
  const states = (['running', 'failed', 'cancelled'] as const).flatMap((state) =>
    stateCounts[state] ? [activityStatePart(stateCounts[state], state)] : [],
  );
  return activitySummary(activity, states);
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
  if (!activities.some(operationCount)) return null;
  const activity = mergeActivity(activities);
  const heading = inline || counted ? undefined : activityHeadingParts(activity);
  return (
    <section className="@container/activity isolate min-w-0" aria-live="off" data-activity-axis>
      {!inline && (
        <div className="flex min-w-0 items-center gap-(--layout-gap)">
          <CollapsibleTrigger
            className="disclosure-reach text-code-result min-w-0 flex-1"
            tally={heading && <ActivityTally parts={heading.parts} placement="trailing" />}
            open={open}
            aria-label={open ? 'Collapse Activity' : 'Expand Activity'}
            onOpenChange={setExpanded}
          >
            <Text variant="band-label" ink="hint" className="shrink-0">ACTIVITY</Text>
          </CollapsibleTrigger>
          {!!heading?.hidden.length && <ActivityMore parts={heading.hidden} />}
        </div>
      )}
      <div hidden={!open}>
        <ActivityThread activity={activity} />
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
  const title = group.label;
  const languages = group.language
    ? [...new Set(group.rows.map((row) => row.operation.split('.')[0]))] : [];
  return {
    groupLabel, singleton, lone, title,
    logos: languages.length && languages.every((lang) => logosByLanguage.has(lang)) ? languages : undefined,
    groupId: parent ? undefined : group.id,
    argumentsId: parent ? group.id : undefined,
  };
}
