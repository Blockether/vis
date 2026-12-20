import { SearchInput } from '@/components/ui/search-input';
import {
  memo,
  startTransition,
  useCallback,
  useContext,
  useEffect,
  useEffectEvent,
  useId,
  useMemo,
  useRef,
  useState,
  useSyncExternalStore,
  type ComponentProps,
  type CSSProperties,
  type HTMLAttributes,
  type ReactNode,
} from 'react';
import { createPortal } from 'react-dom';
import { useSessionActive } from '../lib/session-active';
import { useClock } from '../lib/clock';
import { viewFlexChildClass } from '../lib/view-layout';
import {
  ViewCollapsible,
  ViewFlex,
  ViewGrid,
  ViewHeading,
  ViewParagraph,
  ViewSection,
} from './ViewLayout';
import { BandSlotContext } from '@/components/ui/band-slot';
import { DialogContent, Dialog } from '@/components/ui/dialog';
import { Avatar } from '@/components/ui/avatar';
import { Sheet } from '@/components/ui/sheet';
import { Skeleton } from '@/components/ui/skeleton';
import { Tabs } from '@/components/ui/tabs';
import { flipSort, jsonEqual, type SortSlot } from '../lib/live-expr';
import { LiveState } from '../lib/live-logic';
import { CollapsibleTrigger, CollapsibleContent } from '@/components/ui/collapsible';
import { CopyButton } from '@/components/ui/copy-button';
import { Input } from '@/components/ui/input';
import { ItemChoice, Item } from '@/components/ui/item';
import { Button } from '@/components/ui/button';
import { Kbd } from '@/components/ui/kbd';
import { Spinner } from '@/components/ui/spinner';
import { Text } from '@/components/ui/text';
import { Toggle } from '@/components/ui/toggle';
import { InlineMarkdown } from './ChatContent';
import { HumanInputFieldRow } from './HumanInputPrompt';
import { AppCommandMenu, DiffNodeView, ThreadNodeView, type AppNodeActions } from './AppNodes';
import { LiveCanvas } from './LiveCanvas';
import { LiveScene } from './LiveScene';
import { ImageNodeView } from './AppImage';
import { MediaNodeView } from './AppMedia';
import { humanInputDefaultValue, type HumanInputValue } from '../lib/human-input';
import { ariaShortcut, nodeShortcuts } from '../lib/app-shortcuts';
import { formatDuration } from '../lib/time-axis';
import {
  ArrowOutIcon,
} from './icons';
import { COMMAND_ICONS } from './icons';
import { BadgeRow, CompareGrid, NumberedCode, StepsRows, TallyBar } from './ViewDetail';
import { BAR_INK, MARK_INK, TONE_WORD } from '../lib/view-ink';
import { LineMark, ToneMark } from './ViewTone';
export { ToneMark } from './ViewTone';
import type { GatewayClient } from '../lib/gateway';
import {
  type ViewAction,
  type ViewCopy,
  type ViewReorderAction,
  type ViewButtonVariant,
} from '../lib/view';
import {
  chartFraction,
  chartScale,
  LIVE_NOTE_CHARS,
  isLiveInputNode,
  isLiveSecretInput,
  liveInputNodes,
  liveFraction,
  livePercent,
  livePlacement,
  nestedLiveNodes,
  orderedRows,
  timelineGeometry,
  timelineStill,
  type LiveCardNode,
  type LiveChartNode,
  type LiveChartScale,
  type LiveChartSeries,
  isLiveContainer,
  type LiveContainerNode,
  type LiveInputNode,
  type LiveLinkNode,
  type LiveListNode,
  type LiveLogNode,
  type LiveLogPage,
  type LiveNode,
  type LiveProgressNode,
  type LiveStatusNode,
  type LiveGroup,
  type LiveRow,
  type LiveShortcut,
  type LiveTableNode,
  type LiveTimelineNode,
  type LiveTone,
  type LiveView as LiveViewModel,
} from '../lib/live-view';

/**
 * A run SHOWING its work, on the session it is running in.
 *
 * The other half of human input is a QUESTION: it blocks, it takes the screen,
 * it wants an answer. This one wants nothing. A scan sweeping a fleet, a build
 * draining a log, a table filling in — the operator watches it, or does not,
 * and the run finishes either way. In the transcript it is ONE ROW — what is
 * running and how far it has come — and selecting RUN opens the picture in a
 * transient screen; closing that screen leaves both the row and the running work
 * alone.
 *
 * It paints the same picture the terminal pane paints, node for node, because
 * both fold the same patches through the same rules (`lib/live-view`). What
 * differs is only what each surface is good at: the terminal scrolls one band
 * with a keyboard, the phone scrolls the page it already sits in.
 *
 * A view LEAVES when it ends: the record keeps every line, the model is handed
 * the closing picture as data, and the settled row returns to the transcript.
 * What one FORM did is painted nowhere here — that is `ActivityPanel`, which
 * belongs to the form and shares only a transport with this rail.
 */

/** One ink per tone. `idle` is the screen's ordinary ink: nothing is wrong with it. */
const TONE_INK: Record<LiveTone, string> = {
  idle: 'text-white',
  running: 'text-accent-ink',
  ok: 'text-ok',
  warn: 'text-warn',
  error: 'text-err',
};

/**
 * What a node with nothing in it SAYS. The engine's own sentences
 * (`view.materializer/empty-line`), so the phone, the terminal and the document
 * report an empty table with one wording rather than three.
 */
const EMPTY_LINE = {
  timeline: 'no lanes yet',
  list: 'no items yet',
  chart: 'no data yet',
  log: 'no output yet',
  table: 'no rows yet',
  link: 'no links',
  canvas: 'no cards yet',
} as const;

/** How many matching lines one page of search results holds. */
const LOG_PAGE = 200;

/**
 * How many earlier lines one read takes out of the record. The gateway caps a page
 * at the default log window (`gateway.view/live-log-page`), so this is the largest
 * read that comes back whole.
 */
const LOG_READ_PAGE = 2000;

/** A pane this close to its end still follows: zoom and fractional pixels round scroll positions. */
const FOLLOW_SLACK_PX = 4;

/**
 * A section's name, in the case its author wrote it.
 *
 * WEIGHT CARRIES THE NAME, not caps: a shouted build identifier stops being
 * scannable. Everything up to the first `·` is the name; the rest follows as a
 * plain phrase joined by commas, because a run of dot-joined meta reads as noise.
 *
 * THE SIZE LADDER. A name is always larger than the caption under it, and a value
 * is never smaller than the label over it. A section label is `text-ui`, and what it
 * names is `text-body` or larger. A fact label is `text-meta` over a `text-body`
 * value. A step or a row is `text-body` over a `text-meta` caption. A link is
 * `text-ui` over a `text-meta` place: links are where the work also lives, not
 * the work itself, so they read one step quieter than the rows above them. The headline is
 * `text-subhead` over a `text-body` detail.
 */
function NodeLabel({ children }: { children: string }) {
  const [name, ...rest] = children.split(' · ');
  return (
    <span className="flex min-w-0 flex-wrap items-baseline gap-x-(--layout-gap) face-app type-media-detail">
      <span className="emphasis-strong text-white [overflow-wrap:anywhere]">{name}</span>
      {rest.length > 0 && (
        <span className="text-dialog-hint [overflow-wrap:anywhere]">{rest.join(', ')}</span>
      )}
    </span>
  );
}

function Empty({ children }: { children: string }) {
  return <p className="face-app type-media-detail slant-aside text-dialog-hint">{children}</p>;
}

/** The mark of a canvas card or arrow, with the word of its state for a screen reader. */
function canvasMark(tone: LiveTone, className?: string) {
  return (
    <>
      <ToneMark tone={tone} className={className} />
      <span className="sr-only">{TONE_WORD[tone]}</span>
    </>
  );
}

/**
 * A state as a mark and a word, at caption size. Only a failure colours its word.
 * The WORD gives the baseline: an inline-flex takes its first item's, and the mark's
 * is the bottom of its icon, which lifted the word 3px above a table row's text.
 */
function ToneWord({ tone, word = TONE_WORD[tone] }: { tone: LiveTone; word?: string }) {
  return (
    <span className="inline-flex items-start gap-(--layout-compact) face-app type-media-caption text-dialog-hint">
      <LineMark tone={tone} />
      <span className={`self-baseline ${tone === 'error' ? 'text-err' : ''}`}>{word}</span>
    </span>
  );
}

/**
 * The MARK says the state; the sentence beside it keeps the panel's ordinary ink.
 * Only a FAILURE speaks in colour, because it is why the reader opened the view.
 */
function rowInk(tone: LiveTone): string {
  return tone === 'error' ? TONE_INK.error : '';
}

/**
 * The HEADLINE: the run's one sentence at reading size. Its state is the mark before
 * it, never a word on screen, and its detail sits under it one size down, so the sentence owns the
 * whole column on a phone. An `action` stands under the sentence and its detail, so it
 * never takes width from the sentence (user report: Interrupt beside a wrapped headline).
 */
function StatusRow({ node, action }: { node: LiveStatusNode; action?: ReactNode }) {
  return (
    <div className="min-w-0 space-y-(--layout-xs) face-app">
      <p
        className={`flex min-w-0 items-start gap-(--layout-gap) text-left type-band emphasis-strong ${
          node.tone === 'error' ? 'text-err' : 'text-white'
        }`}
      >
        <LineMark tone={node.tone} />
        <span className="sr-only">{TONE_WORD[node.tone]}</span>
        <span className="min-w-0 text-pretty [overflow-wrap:anywhere]">
          <InlineMarkdown>{node.text}</InlineMarkdown>
        </span>
      </p>
      {node.detail && (
        <p className="min-w-0 type-media-copy text-dialog-hint [overflow-wrap:anywhere]">
          <InlineMarkdown>{node.detail}</InlineMarkdown>
        </p>
      )}
      {action && <div className="flex pt-(--layout-lg)">{action}</div>}
    </div>
  );
}

/**
 * How far, as ONE track. A bar answers "how far", so it draws a fraction and no
 * count. It is drawn, not animated: only a declared spinner moves in a live view,
 * so the fill steps to each new value and needs no reduced-motion variant.
 */
function ProgressMeter({ value, label }: { value: number; label: string }) {
  const clamped = Math.max(0, Math.min(1, value));
  return (
    <span
      role="progressbar"
      aria-label={label}
      aria-valuemin={0}
      aria-valuemax={100}
      aria-valuenow={Math.round(clamped * 100)}
      className="block h-1.5 w-full mouse:h-1"
    >
      <svg
        aria-hidden="true"
        viewBox="0 0 1000 1"
        preserveAspectRatio="none"
        className="block size-full"
      >
        <rect width="1000" height="1" className="meter-track fill-edge-strong" />
        <rect width={Math.round(clamped * 1000)} height="1" className="fill-accent" />
      </svg>
    </span>
  );
}

/** Selection belongs to the whole live-table row, not only its first cell. */
function SelectableTableRow({
  isSelected = false,
  className = '',
  ...props
}: HTMLAttributes<HTMLTableRowElement> & { isSelected?: boolean }) {
  return (
    <tr
      aria-selected={isSelected}
      className={`transition-colors duration-150 motion-reduce:transition-none ${
        isSelected ? 'bg-accent/10' : ''
      } ${className}`}
      {...props}
    />
  );
}

/**
 * The percent LEADS, the count says how many, the track says how far. `done of
 * total` is in words because a scan of 3 hosts and a scan of 3000 draw the same
 * third of a bar.
 */
function ProgressRow({ node }: { node: LiveProgressNode }) {
  const fraction = liveFraction(node);
  const counted =
    node.done !== undefined && node.total !== undefined ? `${node.done} of ${node.total}` : null;
  if (fraction === null) {
    return (
      <p className="face-app type-media-copy text-dialog-hint">
        <span className="slant-aside">Working</span>
        {counted && <span className="figures-table">, {counted}</span>}
      </p>
    );
  }
  return (
    <div className="min-w-0 space-y-(--layout-sm) face-app">
      <p className="flex flex-wrap items-baseline gap-x-(--layout-md)">
        <span className="type-page emphasis-strong figures-table text-white">
          {livePercent(fraction)}%
        </span>
        {counted && <span className="type-media-copy figures-table text-dialog-hint">{counted}</span>}
      </p>
      <ProgressMeter value={fraction} label={node.label ?? 'Progress'} />
    </div>
  );
}

// The columns of a timeline: LABEL, the BAR on the shared scale, the DURATION and the
// tone MARK. LABEL fits the longest label, but takes at most two fifths of the row.
// DURATION fits `59m 59s`, or the longest time when one is longer, so a ticking time
// never moves the bars and a long time never pushes the mark out of the row.
const LANE_ROW =
  'grid min-w-0 grid-cols-[min(var(--lane-label),40%)_minmax(0,1fr)_var(--lane-time)_0.75rem] gap-x-(--layout-md)';

/** The width of `59m 59s`, in characters. */
const LANE_TIME = 7;

/**
 * Parallel work on ONE time scale (`timeline`). Each bar starts where its lane
 * started, so a reader sees what overlapped and what waited. A ruler over the bars
 * gives round marks from the earliest start. A running lane reaches to now, and the
 * clock ticks only while a lane runs; a receipt draws to its last end and stays still.
 */
function TimelineRows({ node, isSettled }: { node: LiveTimelineNode; isSettled: boolean }) {
  const isRunning = node.lanes.some((lane) => lane.end === undefined);
  const clock = useClock(isRunning && !isSettled);
  if (node.lanes.length === 0) return <Empty>{EMPTY_LINE.timeline}</Empty>;
  const geometry = timelineGeometry(node.lanes, isSettled ? timelineStill(node.lanes) : clock);
  const widest = Math.max(...node.lanes.map((lane) => lane.label.length));
  const times = geometry.bars.map((bar) => formatDuration(bar.duration));
  const longest = Math.max(LANE_TIME, ...times.map((time) => time.length));
  return (
    <div
      className="min-w-0 face-app type-media-copy"
      style={{ '--lane-label': `${widest + 1}ch`, '--lane-time': `${longest}ch` } as CSSProperties}
    >
      {geometry.marks.length > 1 && (
        // The ruler keeps the type of the lanes: its columns are in `ch`, so a smaller
        // type on the row moved each mark off the bars. Only its words step down.
        <div aria-hidden="true" className={`pb-(--layout-xs) ${LANE_ROW}`}>
          <span className="relative col-start-2 h-[calc(1lh+0.25rem)] border-b border-edge-strong type-media-caption text-dialog-hint">
            {geometry.marks.map((mark, index) => (
              <span key={mark.at} className="absolute inset-y-0" style={{ left: `${mark.left * 100}%` }}>
                <span className={`absolute top-0 ${index === 0 ? '' : '-translate-x-1/2'}`}>{mark.label}</span>
                <span className="absolute bottom-0 h-1 w-px bg-edge-strong" />
              </span>
            ))}
          </span>
        </div>
      )}
      <ol className="min-w-0">
        {node.lanes.map((lane, index) => {
          const bar = geometry.bars[index];
          const isLoud = lane.tone === 'running' || lane.tone === 'error';
          return (
            <li key={lane.id} className={`py-(--layout-xs) ${LANE_ROW}`}>
              <span className="min-w-0">
                <span
                  className={`block [overflow-wrap:anywhere] ${lane.tone === 'error' ? 'text-err' : 'text-white'} ${isLoud ? 'emphasis-strong' : ''}`}
                >
                  <InlineMarkdown>{lane.label}</InlineMarkdown>
                </span>
                {lane.detail && (
                  <span className="block type-media-caption text-dialog-hint [overflow-wrap:anywhere]">
                    <InlineMarkdown>{lane.detail}</InlineMarkdown>
                  </span>
                )}
              </span>
              <span aria-hidden="true" className="relative flex h-[1lh] items-center">
                <span className="meter-track relative h-2 w-full bg-edge">
                  <span
                    data-lane-bar={lane.id}
                    className={`absolute inset-y-0 ${BAR_INK[lane.tone]}`}
                    style={{ left: `${bar.left * 100}%`, width: `max(2px, ${bar.width * 100}%)` }}
                  />
                </span>
              </span>
              <span className="whitespace-nowrap text-right text-dialog-hint figures-table">
                {times[index]}
              </span>
              <span className="flex items-start">
                <LineMark tone={lane.tone} />
                <span className="sr-only">{TONE_WORD[lane.tone]}</span>
              </span>
            </li>
          );
        })}
      </ol>
    </div>
  );
}

/**
 * Items one below the other (`list`): bullets, or numbers when the list is ordered.
 * The tone mark stands at the end of the row, so every text starts in one column.
 */
function ListRows({ node }: { node: LiveListNode }) {
  if (node.items.length === 0) return <Empty>{EMPTY_LINE.list}</Empty>;
  const Tag = node.is_ordered ? 'ol' : 'ul';
  return (
    <Tag className="min-w-0 space-y-(--layout-xs) face-app type-media-copy">
      {node.items.map((item, index) => (
        <li
          key={item.id}
          data-list-item={item.id}
          className="grid grid-cols-[auto_minmax(0,1fr)_auto] gap-x-(--layout-control)"
        >
          <span aria-hidden="true" className="text-right figures-table text-dialog-hint">
            {node.is_ordered ? `${index + 1}.` : '•'}
          </span>
          <span className="min-w-0">
            <span className={`block [overflow-wrap:anywhere] ${rowInk(item.tone) || 'text-white'}`}>
              <InlineMarkdown>{item.text}</InlineMarkdown>
            </span>
            {item.detail && (
              <span className="mt-(--layout-hairline) block type-media-caption text-dialog-hint [overflow-wrap:anywhere]">
                <InlineMarkdown>{item.detail}</InlineMarkdown>
              </span>
            )}
          </span>
          {item.tone !== 'idle' && (
            <span className="flex items-start">
              <LineMark tone={item.tone} />
              <span className="sr-only">{TONE_WORD[item.tone]}</span>
            </span>
          )}
        </li>
      ))}
    </Tag>
  );
}

/** A number of a chart as a person writes it: 48 rather than 48.0, at most two decimals. */
function chartNumber(value: number): string {
  return String(Math.round(value * 100) / 100);
}

/**
 * The ink of a series. A tone gives its own colour. A series without a tone takes
 * the ink of its place: the body ink first, so two series never share one while
 * three inks last.
 */
const SERIES_FILL = ['bg-white', 'bg-accent-ink', 'bg-dialog-hint'] as const;
const SERIES_STROKE = ['text-white', 'text-accent-ink', 'text-dialog-hint'] as const;
/** The dash of each line, so a reader tells the lines apart without colour. */
const SERIES_DASH = [undefined, '6 3', '2 3', '8 3 2 3'] as const;

function seriesFill(series: LiveChartSeries, index: number): string {
  return series.tone === 'idle' ? SERIES_FILL[index % SERIES_FILL.length] : BAR_INK[series.tone];
}

/**
 * The pattern of a series of bars on a monochrome page (`index.css`), where each
 * series has the same ink: solid, hatched, hollow.
 */
function seriesPattern(index: number): string {
  return `chart-series-${index % SERIES_FILL.length}`;
}

function seriesStroke(series: LiveChartSeries, index: number): string {
  return series.tone === 'idle' ? SERIES_STROKE[index % SERIES_STROKE.length] : MARK_INK[series.tone];
}

// The columns of a bar chart: the CATEGORY, then the BAR with its VALUE. The category
// fits the longest name, but takes at most two fifths of the row.
const CHART_ROW = 'grid min-w-0 grid-cols-[min(var(--chart-label),40%)_minmax(0,1fr)] gap-x-(--layout-md)';

/**
 * Bars on ONE scale that holds zero: the length of a bar is its value, and a
 * negative value runs to the left of zero. Each bar shows its number.
 */
function BarChart({
  node,
  scale,
  names,
}: {
  node: LiveChartNode;
  scale: LiveChartScale;
  names: string[];
}) {
  const zero = chartFraction(scale, 0);
  const widest = Math.max(...names.map((name) => name.length));
  const longest = Math.max(
    ...node.series.flatMap((one) => one.values.map((value) => chartNumber(value).length)),
  );
  return (
    <div
      className="min-w-0 face-app type-media-copy"
      style={{ '--chart-label': `${widest + 1}ch`, '--chart-value': `${longest}ch` } as CSSProperties}
    >
      <ol className="min-w-0 space-y-(--layout-xs)">
        {names.map((name, slot) => (
          <li key={name + slot} className={CHART_ROW}>
            <span className="min-w-0 text-white [overflow-wrap:anywhere]">{name}</span>
            <span className="min-w-0">
              {node.series.map((one, index) => {
                const value = one.values[slot];
                if (value === undefined) return null;
                const at = chartFraction(scale, value);
                return (
                  <span
                    key={one.id}
                    className="grid h-[1lh] grid-cols-[minmax(0,1fr)_var(--chart-value)] items-center gap-x-(--layout-md)"
                  >
                    <span aria-hidden="true" className="meter-track relative h-2 bg-edge">
                      <span
                        data-chart-bar={`${one.id}:${slot}`}
                        // A value that is not zero always shows: at least 2px of bar.
                        className={`absolute inset-y-0 ${value === 0 ? '' : 'min-w-0.5'} ${seriesFill(one, index)} ${seriesPattern(index)}`}
                        style={{
                          left: `${Math.min(zero, at) * 100}%`,
                          width: `${Math.abs(at - zero) * 100}%`,
                        }}
                      />
                    </span>
                    <span className="whitespace-nowrap text-right figures-table text-dialog-hint">
                      {node.series.length > 1 && <span className="sr-only">{one.label} </span>}
                      {chartNumber(value)}
                    </span>
                  </span>
                );
              })}
            </span>
          </li>
        ))}
      </ol>
    </div>
  );
}

/** The most category names a line chart writes under its axis; more leave only the ends. */
const AXIS_NAMES = 7;

/**
 * Lines on ONE scale from the least to the greatest value. The numbers at the left
 * are the ends of that scale, and the names under the axis are the categories.
 */
function LineChart({
  node,
  scale,
  names,
}: {
  node: LiveChartNode;
  scale: LiveChartScale;
  names: string[];
}) {
  // A point keeps two decimals: finer than a pixel at any width of the panel.
  const point = (value: number) => Math.round(value * 100) / 100;
  const x = (at: number, count: number) => point(count > 1 ? (at / (count - 1)) * 100 : 50);
  // The line keeps 4% of air above and below, so a stroke at an end stays whole.
  const y = (value: number) => point(4 + (1 - chartFraction(scale, value)) * 92);
  const shown =
    names.length > AXIS_NAMES ? [names[0], names[names.length - 1]] : names.length > 1 ? names : [];
  const summary = node.series
    .map((one) => `${one.label} ${one.values.map(chartNumber).join(', ')}`)
    .join('; ');
  return (
    <div className="grid min-w-0 grid-cols-[auto_minmax(0,1fr)] gap-x-(--layout-gap) face-app type-media-caption text-dialog-hint">
      <span aria-hidden="true" className="flex flex-col justify-between text-right figures-table">
        <span>{chartNumber(scale.high)}</span>
        <span>{chartNumber(scale.low)}</span>
      </span>
      <svg
        role="img"
        aria-label={summary}
        viewBox="0 0 100 100"
        preserveAspectRatio="none"
        className="h-28 w-full min-w-0 border-b border-l border-edge-strong"
      >
        {node.series.map((one, index) => (
          <polyline
            key={one.id}
            data-chart-line={one.id}
            className={seriesStroke(one, index)}
            fill="none"
            stroke="currentColor"
            strokeWidth="1.5"
            strokeDasharray={SERIES_DASH[index % SERIES_DASH.length]}
            vectorEffect="non-scaling-stroke"
            points={
              one.values.length === 1
                ? `0,${y(one.values[0])} 100,${y(one.values[0])}`
                : one.values.map((value, at) => `${x(at, scale.slots)},${y(value)}`).join(' ')
            }
          />
        ))}
      </svg>
      {shown.length > 0 && (
        <span aria-hidden="true" className="col-start-2 flex justify-between gap-(--layout-gap) pt-(--layout-xs)">
          {shown.map((name, at) => (
            <span key={name + at} className="min-w-0 truncate">
              {name}
            </span>
          ))}
        </span>
      )}
    </div>
  );
}

/**
 * Numbers as bars or lines (`chart`). A chart of more than one series names each
 * series beside its ink, and a line also beside its dash.
 */
function ChartView({ node }: { node: LiveChartNode }) {
  const scale = chartScale(node.kind, node.series);
  if (scale.slots === 0) return <Empty>{EMPTY_LINE.chart}</Empty>;
  const names = Array.from({ length: scale.slots }, (_, at) => node.categories?.[at] || String(at + 1));
  const isLine = node.kind === 'line';
  return (
    <div className="min-w-0 space-y-(--layout-sm)" data-chart-kind={node.kind}>
      {(isLine || node.series.length > 1) && (
        <ul className="flex min-w-0 flex-wrap gap-x-(--layout-lg) gap-y-(--layout-xs) face-app type-media-caption text-dialog-hint">
          {node.series.map((one, index) => (
            <li key={one.id} className="inline-flex min-w-0 items-center gap-(--layout-compact)">
              {isLine ? (
                <svg aria-hidden="true" viewBox="0 0 16 2" className={`h-0.5 w-4 shrink-0 ${seriesStroke(one, index)}`}>
                  <line
                    x1="0"
                    y1="1"
                    x2="16"
                    y2="1"
                    stroke="currentColor"
                    strokeWidth="2"
                    strokeDasharray={SERIES_DASH[index % SERIES_DASH.length]}
                  />
                </svg>
              ) : (
                <span aria-hidden="true" className={`size-2 shrink-0 ${seriesFill(one, index)} ${seriesPattern(index)}`} />
              )}
              <span className="min-w-0 text-white [overflow-wrap:anywhere]">{one.label}</span>
              {isLine && one.values.length > 0 && (
                <span className="figures-table">{chartNumber(one.values[one.values.length - 1])}</span>
              )}
            </li>
          ))}
        </ul>
      )}
      {isLine ? (
        <LineChart node={node} scale={scale} names={names} />
      ) : (
        <BarChart node={node} scale={scale} names={names} />
      )}
    </div>
  );
}

function LogLines({
  lines,
  tones,
  numbers,
  firstLine = 1,
}: {
  firstLine?: number;
  lines: string[];
  tones?: (LiveTone | null)[];
  numbers?: number[];
}) {
  return lines.map((line, index) => {
    const tone = tones?.[index];
    return (
      <span
        key={numbers?.[index] ?? firstLine + index}
        className={tone ? TONE_INK[tone] : undefined}
        title={tone ? `Severity: ${tone}` : undefined}
      >
        {index > 0 && '\n'}
        {numbers ? `${numbers[index]}: ` : ''}
        {line}
      </span>
    );
  });
}

function searchLogWindow(node: LiveLogNode, windowStart: number, from: number, query: string): LiveLogPage {
  const needle = query.toLowerCase();
  const matches = node.lines.flatMap((line, index) =>
    line.toLowerCase().includes(needle)
      ? [{ line, number: windowStart + index + 1, tone: node.line_tones?.[index] ?? null }]
      : [],
  );
  const slice = matches.slice(from, from + LOG_PAGE);
  return {
    node_id: node.id,
    from,
    total: node.total_lines,
    matched: matches.length,
    lines: slice.map((match) => match.line),
    line_numbers: slice.map((match) => match.number),
    line_tones: slice.map((match) => match.tone),
  };
}

function logPageOffsets(page?: LiveLogPage): [number | null, number | null] {
  // Earlier gateways and local search do not supply continuations.
  return page?.page_offsets ?? (page ? [
    page.from > 0 ? Math.max(0, page.from - LOG_PAGE) : null,
    page.from + LOG_PAGE < page.matched ? page.from + LOG_PAGE : null,
  ] : [null, null]);
}

/**
 * Output as it arrives — ALL of it.
 *
 * The node carries a WINDOW onto a record that can be a hundred thousand lines, and
 * a live view shows the LOG, never a tail of it: the pane reads the record back to
 * its first line on its own, a page at a time, and keeps every line it is sent
 * afterwards. Nothing here asks the operator to press for output the view already
 * holds — search is for jumping straight to a match in a long run.
 */
type LogReader = (from: number, limit: number, query?: string) => Promise<LiveLogPage>;
type LogHistory = { lines: string[]; tones: (LiveTone | null)[] };

async function* earlierPages(reader: LogReader, end: number) {
  let head: LogHistory = { lines: [], tones: [] };
  while (end > 0) {
    const start = Math.max(0, end - LOG_READ_PAGE);
    const page = await reader(start, end - start);
    if (!page.lines.length) return;
    const tones = page.line_tones ?? page.lines.map(() => null);
    head = { lines: page.lines.concat(head.lines), tones: tones.concat(head.tones) };
    yield head;
    end = start;
  }
}

async function readHistory(
  source: LogReader,
  start: number,
  cancelled: () => boolean,
  report: (head: LogHistory | null, reading: boolean, failed: boolean) => void,
) {
  let head: LogHistory | null = null;
  try {
    for await (const page of earlierPages(source, start)) {
      if (cancelled()) return;
      head = page;
      report(head, true, false);
    }
    if (!cancelled()) report(head, false, false);
  } catch {
    if (!cancelled()) report(head, false, true);
  }
}

function useLogHistory(id: string, start: number, load: LogReader | undefined, attempt: number) {
  // An inline reader changes identity every render. Only a new window or retry resets history.
  const reader = useEffectEvent(() => load);
  const key = load && start > 0 ? JSON.stringify([id, start, attempt]) : null;
  const [result, setResult] = useState<{
    key: string; head: LogHistory | null; readError: boolean; isReading: boolean;
  } | null>(null);
  useEffect(() => {
    const read = reader();
    if (!key || !read) return;
    let cancelled = false;
    void readHistory(read, start, () => cancelled, (head, isReading, readError) => {
      setResult({ key, head, isReading, readError });
    });
    return () => { cancelled = true; };
  }, [key, start]);
  return result?.key === key ? result : { head: null, readError: false, isReading: key !== null };
}

function LogRows({
  node,
  load,
}: {
  node: LiveLogNode;
  load?: (from: number, limit: number, query?: string) => Promise<LiveLogPage>;
}) {
  const windowStart = Math.max(0, node.total_lines - node.lines.length);
  const [readAttempt, setReadAttempt] = useState(0);
  const { head, readError, isReading } = useLogHistory(node.id, windowStart, load, readAttempt);
  const [draft, setDraft] = useState('');
  const [search, setSearch] = useState<string | null>(null);
  const [result, setResult] = useState<{
    page: LiveLogPage;
    window: string[];
  } | null>(null);
  const [isSearching, setIsSearching] = useState(false);
  const [searchError, setSearchError] = useState(false);
  const searchRequest = useRef(0);
  const searchInput = useRef<HTMLInputElement>(null);
  const output = useRef<HTMLPreElement>(null);
  // The pane follows while it is scrolled to its end: scrolling up is the only pause.
  const isFollowing = useRef(true);
  const [copyError, setCopyError] = useState('');
  useEffect(
    () => () => {
      searchRequest.current += 1;
    },
    [],
  );

  const [previous, next] = logPageOffsets(result?.page);

  const clearSearch = () => {
    searchRequest.current += 1;
    setDraft('');
    setSearch(null);
    setResult(null);
    setIsSearching(false);
    setSearchError(false);
  };
  const find = async (query: string, from = 0) => {
    if (!query) {
      clearSearch();
      return;
    }
    const request = ++searchRequest.current;
    setSearch(query);
    if (query !== search) setResult(null);
    setSearchError(false);
    setIsSearching(true);
    try {
      let page: LiveLogPage;
      if (load) page = await load(from, LOG_PAGE, query);
      else page = searchLogWindow(node, windowStart, from, query);
      if (request === searchRequest.current) setResult({ page, window: node.lines });
    } catch {
      if (request === searchRequest.current) setSearchError(true);
    }
    if (request === searchRequest.current) setIsSearching(false);
  };

  // FOLLOW keeps the newest line in sight as lines arrive; a pane the reader scrolled
  // up stays where the reader left it. Search results are a fixed page, so they never follow.
  const lineCount = node.lines.length + (head?.lines.length ?? 0);
  useEffect(() => {
    const pane = output.current;
    if (!isFollowing.current || search || !pane) return;
    pane.scrollTop = pane.scrollHeight;
  }, [search, lineCount]);

  return (
    <div className="min-w-0 space-y-(--layout-sm)">
      <form
        className="flex min-w-0 flex-wrap items-center gap-(--layout-gap)"
        onSubmit={(event) => {
          event.preventDefault();
          void find(draft);
        }}
      >
        <SearchInput
          ref={searchInput}
          onClear={clearSearch}
          className="min-w-40 flex-1"
          aria-label={`Search ${node.label || 'Output'}`}
          placeholder="Search log…"
          value={draft}
          onChange={(event) => setDraft(event.target.value)}
          onKeyDown={(event) => {
            if (event.key === 'Escape') {
              event.preventDefault();
              event.stopPropagation();
              clearSearch();
            }
          }}
        />
        {/* The actions wrap as ONE group at the right edge, also on their own line. */}
        {/* Copy wears the filled face, Search the outline. */}
        <span className="ml-auto flex shrink-0 items-center gap-(--layout-gap)">
          <Button type="submit" variant="outline" size="panel">
            Search
          </Button>
          <CopyButton
            label="Copy"
            onError={setCopyError}
            value={async () =>
              (search
                ? (result?.page.lines ?? [])
                : (head?.lines ?? []).concat(node.lines)
              ).join('\n')
            }
          >
            Copy
          </CopyButton>
        </span>
      </form>
      {copyError && (
        <p role="alert" className="break-words face-app type-media-detail text-err">
          {`Could not copy the log. ${copyError}`}
        </p>
      )}
      <LogSearchResults {...{ search, isSearching, result, load, node, searchError, find, clearSearch, previous, next }} />
      <LogReadStatus {...{ search, isReading, readError, setReadAttempt, node, head }} />
      <pre
        ref={output}
        role="region"
        tabIndex={0}
        aria-label={`${node.label || 'Output'} output`}
        onScroll={(event) => {
          if (search) return;
          const pane = event.currentTarget;
          isFollowing.current = pane.scrollHeight - pane.scrollTop - pane.clientHeight <= FOLLOW_SLACK_PX;
        }}
        onKeyDown={(event) => {
          if (event.key === '/') {
            event.preventDefault();
            event.stopPropagation();
            searchInput.current?.focus();
          }
        }}
        // The frame shows that the pane scrolls: its paper alone is 1.0-1.15:1 on the page.
        className="max-h-64 overflow-auto overscroll-contain whitespace-pre-wrap break-all border border-edge-strong bg-code px-(--layout-md) py-(--layout-sm) face-app type-media-detail text-dialog-hint focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60"
      >
        {search ? (
          result && (
            <LogLines
              lines={result.page.lines}
              tones={result.page.line_tones}
              numbers={result.page.line_numbers}
            />
          )
        ) : (
          <>
            {head && <LogLines firstLine={windowStart - head.lines.length + 1} lines={head.lines} tones={head.tones} />}
            {head && head.lines.length > 0 && node.lines.length > 0 && '\n'}
            <LogLines firstLine={windowStart + 1} lines={node.lines} tones={node.line_tones} />
          </>
        )}
      </pre>
    </div>
  );
}

/**
 * A folded log still SAYS its failures: its last error lines stand under its name,
 * so folding the output never hides why a run failed (#417).
 */
function LogErrors({ node, label }: { node: LiveLogNode; label: string }) {
  const first = Math.max(0, node.total_lines - node.lines.length) + 1;
  const errors = node.lines
    .flatMap((line, index) =>
      node.line_tones?.[index] === 'error' ? [{ line, number: first + index }] : [],
    )
    .slice(-3);
  if (errors.length === 0) return null;
  return (
    <pre
      aria-label={`Latest errors in ${label}`}
      className="whitespace-pre-wrap break-all border border-edge-strong bg-code px-(--layout-md) py-(--layout-sm) face-app type-media-detail"
    >
      <LogLines
        lines={errors.map((error) => error.line)}
        tones={errors.map(() => 'error' as const)}
        numbers={errors.map((error) => error.number)}
      />
    </pre>
  );
}

/**
 * Rows keyed by id, in the order the view DECLARED.
 *
 * The phone does not offer its own sort: a live table is being written to while
 * it is read, and a column the operator sorted by would re-shuffle the rows
 * under the thumb on every patch. The order is the extension's statement, and
 * it is the same one the terminal paints.
 */
/**
 * A ROW IS A SENTENCE, and its columns are the words after the first.
 *
 * A live table is read DOWN its first column and glanced at across the rest. The
 * VALUE is the last column, when that column is right-aligned, because a number is
 * what a row is measured by. Every column keeps its own cell on every width; a
 * phone scrolls the table sideways inside its frame (user report: the stacked
 * phone rows did not read as a table).
 */
function tableShape(columns: LiveTableNode['columns']) {
  const last = columns.length - 1;
  const valueAt = last > 0 && columns[last]?.align === 'right' ? last : -1;
  const detailAt = columns
    .map((_, index) => index)
    .filter((index) => index > 0 && index !== valueAt);
  return { valueAt, detailAt };
}

/**
 * The widths a column after the name can take, in steps of four characters
 * and its cell inset. A step, not the exact count, so a duration that ticks from `9m 59s`
 * to `10m 00s` moves nothing. The last step caps a long cell, which then wraps.
 */
const COLUMN_WIDTH = [
  'w-[calc(4ch+2*var(--layout-live-inset))]',
  'w-[calc(8ch+2*var(--layout-live-inset))]',
  'w-[calc(12ch+2*var(--layout-live-inset))]',
  'w-[calc(16ch+2*var(--layout-live-inset))]',
  'w-[calc(20ch+2*var(--layout-live-inset))]',
  'w-[calc(24ch+2*var(--layout-live-inset))]',
  'w-[calc(28ch+2*var(--layout-live-inset))]',
] as const;
/** The longest state word, and two characters for the mark and the gap before it. */
const STATE_CHARS = Math.max(...Object.values(TONE_WORD).map((word) => word.length)) + 2;

/**
 * The narrowest the table gets: the name's 18ch and every measured column, each with
 * its inset and its rule. A narrower screen scrolls the table instead.
 */
function tableMinWidth(steps: number[]): string {
  const chars = steps.reduce((sum, step) => sum + 4 * (step + 1), 18);
  return `calc(${chars}ch + ${2 * (steps.length + 1)}*var(--layout-live-inset) + ${steps.length}px)`;
}

/** The `COLUMN_WIDTH` step that holds `chars` characters. */
function widthStep(chars: number): number {
  return Math.min(COLUMN_WIDTH.length - 1, Math.max(0, Math.ceil(chars / 4) - 1));
}

/**
 * The width step of each column after the name, measured over EVERY row, the folded
 * legs too. The browser sized the columns from the rows on screen, so folding a group
 * moved every column.
 */
function columnSteps(columns: LiveTableNode['columns'], rows: LiveRow[], hasState: boolean) {
  const chars = columns
    .slice(1)
    .map((column, at) =>
      rows.reduce((most, row) => Math.max(most, (row.cells[at + 1] ?? '').length), column.label.length),
    );
  return (hasState ? [...chars, STATE_CHARS] : chars).map(widthStep);
}

/**
 * The longest word of each column after the name, in characters, and at most the
 * width of the column's step. A cell breaks anywhere, so a squeezed table gave a
 * column the width of its header and broke `qualification` in three (user report).
 * The header holds this width, and the table scrolls sideways instead.
 */
function columnWords(columns: LiveTableNode['columns'], rows: LiveRow[], steps: number[]): number[] {
  const longest = (text: string) =>
    text.split(/\s+/).reduce((most, word) => Math.max(most, word.length), 0);
  return columns
    .slice(1)
    .map((column, at) =>
      Math.min(
        4 * ((steps[at] ?? 0) + 1),
        rows.reduce((most, row) => Math.max(most, longest(row.cells[at + 1] ?? '')), longest(column.label)),
      ),
    );
}

/** The wider of two measures, column by column; `was` itself when no column grew. */
function widerSteps(was: number[], now: number[]): number[] {
  return now.some((step, at) => step > (was[at] ?? 0))
    ? now.map((step, at) => Math.max(step, was[at] ?? 0))
    : was;
}

/** The row's name, the first cell. The other cells stand in their own columns. */
function RowName({ row }: { row: LiveRow }) {
  return (
    <span className="block min-w-0 flex-1 self-baseline [overflow-wrap:anywhere]">
      <InlineMarkdown>{row.cells[0] ?? ''}</InlineMarkdown>
    </span>
  );
}

type ReorderProps = Pick<HTMLAttributes<HTMLElement>, 'draggable' | 'tabIndex' | 'title'
  | 'aria-keyshortcuts' | 'onDragStart' | 'onDragOver' | 'onDrop' | 'onDragEnd' | 'onKeyDown'>;
type ReorderRows = (id: string) => ReorderProps;
type Reorder = (action: ViewReorderAction) => void;

function useReorder(nodeId: string, ids: readonly string[], seq: number, send?: Reorder, reverse = false): ReorderRows | undefined {
  const drag = useRef<{ id: string; seq: number } | null>(null);
  return useMemo(() => {
    if (!send || ids.length < 2) return undefined;
    const positions = new Map(ids.map((id, index) => [id, index]));
    const move = (itemId: string, before: number, baseSeq: number) => {
      const from = positions.get(itemId);
      if (from === undefined || from === before || from + 1 === before) return;
      const beforeId = ids[reverse ? before - 1 : before] ?? null;
      send({ action: 'reorder', node_id: nodeId, item_id: itemId, before_id: beforeId, base_seq: baseSeq });
    };
    return (id) => ({
      draggable: true,
      tabIndex: 0,
      title: 'Drag to move, or press Alt+Up or Alt+Down',
      'aria-keyshortcuts': 'Alt+ArrowUp Alt+ArrowDown',
      onDragStart: (event) => {
        drag.current = { id, seq };
        event.dataTransfer.effectAllowed = 'move';
        event.dataTransfer.setData('text/plain', id);
      },
      onDragEnd: () => { drag.current = null; },
      onDragOver: (event) => {
        if (!drag.current || drag.current.id === id) return;
        event.preventDefault();
        event.dataTransfer.dropEffect = 'move';
      },
      onDrop: (event) => {
        const from = drag.current;
        drag.current = null;
        const at = positions.get(id);
        if (!from || at === undefined || from.id === id) return;
        event.preventDefault();
        const box = event.currentTarget.getBoundingClientRect();
        move(from.id, event.clientY > box.top + box.height / 2 ? at + 1 : at, from.seq);
      },
      onKeyDown: (event) => {
        if (!event.altKey || (event.key !== 'ArrowUp' && event.key !== 'ArrowDown')) return;
        const at = positions.get(id);
        if (at === undefined) return;
        event.preventDefault();
        event.stopPropagation();
        if (event.key === 'ArrowUp' && at > 0) move(id, at - 1, seq);
        if (event.key === 'ArrowDown' && at + 1 < ids.length) move(id, at + 2, seq);
      },
    });
  }, [nodeId, ids, seq, send, reverse]);
}

/**
 * One table row, memoized by its own props. A patch that appends one row or
 * changes one state then paints only that row, not the whole table again.
 */
const LiveTableRow = memo(function LiveTableRow({
  nodeId,
  columns,
  row,
  isSelected,
  isSelectable,
  hasState,
  onSelect,
  reorder,
}: {
  nodeId: string;
  columns: LiveTableNode['columns'];
  row: LiveRow;
  isSelected: boolean;
  isSelectable: boolean;
  hasState: boolean;
  onSelect?: (nodeId: string, itemIds: string[]) => void;
  reorder?: ReorderRows;
}) {
  const { valueAt, detailAt } = tableShape(columns);
  // A LEG moves one whole step in, mark and words together, so its mark stands
  // under its head's name. Indenting only the words left the mark on the outer
  // column, with a wider gap after it than any other row has.
  const mark = row.parent ? 'ml-(--layout-indent)' : '';
  // The State column shows the tone, so the row then draws no lead mark (user report:
  // two marks for one state in a row).
  const hasLead = !hasState;
  return (
    <SelectableTableRow
      {...reorder?.(row.id)}
      isSelected={isSelected}
      className={`${rowInk(row.tone)} ${reorder ? 'cursor-grab focus-within:bg-hover' : isSelectable ? 'cursor-pointer focus-within:bg-hover' : ''}`}
      onClick={isSelectable ? () => onSelect?.(nodeId, [row.id]) : undefined}
    >
      {/* Every cell stands on the row's baseline, the name's first line. A centred name
          sat 1px under the other cells in the taller touch band. */}
      <td className="p-0 align-baseline">
        {/* A ROW IS A BAND, NOT A TOUCH CELL. The regular row stands 48px tall so a
            thumb can land anywhere on it; on a desk that turned twenty variants into a
            column of boxes taller than the run's own header. The compact band is 36px
            under a thumb — its invisible slop still answers at 44px — and 32px under a
            pointer, the height the head and the parent rows beside it already keep. */}
        {isSelectable ? (
          <Item
            inset="live-view"
            size="sm"
            aria-pressed={isSelected}
            aria-label={`Select ${row.cells[0] || row.id}`}
          >
            <span className={`flex min-w-[18ch] flex-1 items-start gap-(--layout-gap) face-app type-media-copy ${mark}`}>
              {/* The row's tint and `aria-pressed` carry the selection; a ●/○ glyph beside
                  the tone mark read as a second status (user report). An idle row shows no
                  mark, but its slot stays, so the name keeps the column of the other rows
                  (user report: a skipped job stood 20px left). */}
              {hasLead &&
                (row.tone === 'idle' ? (
                  <span aria-hidden="true" className="w-(--layout-icon) shrink-0" />
                ) : (
                  <LineMark tone={row.tone} boxClassName="w-(--layout-icon)" />
                ))}
              <RowName row={row} />
            </span>
          </Item>
        ) : (
          <span className="flex min-w-[18ch] items-start gap-(--layout-gap) px-(--layout-live-inset) py-(--layout-compact)">
            <span className={`flex min-w-0 flex-1 items-start gap-(--layout-gap) ${mark}`}>
              {hasLead && <LineMark tone={row.tone} boxClassName="w-(--layout-icon)" />}
              <RowName row={row} />
            </span>
          </span>
        )}
      </td>
      {detailAt.map((index) => (
        <td
          key={columns[index]?.id ?? index}
          className="border-l border-edge px-(--layout-live-inset) py-(--layout-sm) align-baseline type-media-caption text-dialog-hint [overflow-wrap:anywhere]"
        >
          <InlineMarkdown>{row.cells[index] ?? ''}</InlineMarkdown>
        </td>
      ))}
      {valueAt >= 0 && (
        <td className="border-l border-edge px-(--layout-live-inset) py-(--layout-sm) text-right align-baseline figures-table type-media-detail text-white">
          <InlineMarkdown>{row.cells[valueAt] ?? ''}</InlineMarkdown>
        </td>
      )}
      {hasState && (
        <td className="border-l border-edge px-(--layout-live-inset) py-(--layout-sm) align-baseline whitespace-nowrap">
          <ToneWord tone={row.tone} />
        </td>
      )}
    </SelectableTableRow>
  );
});

type LiveTableItem =
  | { kind: 'group'; id: string; label: string; tone?: LiveTone; count: number; isOpen: boolean }
  | { kind: 'row'; row: LiveRow };

/**
 * The rows one memoized chunk paints. A patch on a 5000-row table then renders
 * the chunk that holds the change, and each other chunk costs one shallow check.
 */
const TABLE_CHUNK = 64;
/** The chunks the first paint holds; the rest of a long table follows in steps. */
const TABLE_FIRST_CHUNKS = 4;
/** The chunks each later step adds, so no single commit lays out thousands of rows. */
const TABLE_STEP_CHUNKS = 8;

function chunked<T>(items: T[], size: number): T[][] {
  const out: T[][] = [];
  for (let at = 0; at < items.length; at += size) out.push(items.slice(at, at + size));
  return out;
}

function sameItem(a: LiveTableItem, b: LiveTableItem): boolean {
  if (a.kind === 'row' || b.kind === 'row')
    return a.kind === 'row' && b.kind === 'row' && a.row === b.row;
  return (
    a.id === b.id &&
    a.label === b.label &&
    a.tone === b.tone &&
    a.count === b.count &&
    a.isOpen === b.isOpen
  );
}

type LiveTableChunkProps = {
  items: LiveTableItem[];
  nodeId: string;
  columns: LiveTableNode['columns'];
  selected: Set<string>;
  isSelectable: boolean;
  hasState: boolean;
  span: number;
  onSelect?: (nodeId: string, itemIds: string[]) => void;
  onToggleGroup: (id: string) => void;
  reorder?: ReorderRows;
};

function sameChunk(was: LiveTableChunkProps, now: LiveTableChunkProps): boolean {
  return (
    was.nodeId === now.nodeId &&
    was.columns === now.columns &&
    was.selected === now.selected &&
    was.isSelectable === now.isSelectable &&
    was.hasState === now.hasState &&
    was.span === now.span &&
    was.onSelect === now.onSelect &&
    was.onToggleGroup === now.onToggleGroup &&
    was.reorder === now.reorder &&
    was.items.length === now.items.length &&
    was.items.every((item, index) => sameItem(item, now.items[index]!))
  );
}

const LiveTableChunk = memo(function LiveTableChunk({
  items,
  nodeId,
  columns,
  selected,
  isSelectable,
  hasState,
  span,
  onSelect,
  onToggleGroup,
  reorder,
}: LiveTableChunkProps) {
  return (
    <>
      {items.map((item) => {
        if (item.kind === 'group') {
        // The head NAMES itself and then says how much its fold holds. The count is
        // COUNTED from the rows right here: a producer DECLARES a group through the
        // live interface and every surface renders that declaration the same way,
        // instead of a label smuggled through the field that IDENTIFIES the group.
        // The mark is how a head says a leg failed without being opened at all. It
        // FOLLOWS the name: in front of it, the mark moved the name off the column
        // of the rows, and heads with and without one started in two places.
        const held = `${item.count} row${item.count === 1 ? '' : 's'}`;
        return (
          <tr key={`group:${item.id}`}>
            <td className="px-(--layout-live-inset) py-(--layout-xs)" colSpan={span}>
              <CollapsibleTrigger
                open={item.isOpen}
                variant="branch"
                alignsWithMarks
                aria-label={item.label}
                onClick={() => onToggleGroup(item.id)}
              >
                <span className={`min-w-0 truncate ${rowInk(item.tone ?? 'idle')}`}>
                  {item.label}
                </span>
                {item.tone ? <ToneMark tone={item.tone} /> : null}
                {/* The count keeps a step of its own between it and the name, so a
                    head too long for the band trims the NAME and still reads as two
                    things instead of one run-on line. */}
                <span className="ml-auto shrink-0 pl-(--layout-sm) emphasis-regular type-media-caption text-dialog-hint">
                  {held}
                </span>
              </CollapsibleTrigger>
            </td>
          </tr>
        );
        }
        const row = item.row;
        return (
          <LiveTableRow
            key={row.id}
            nodeId={nodeId}
            columns={columns}
            row={row}
            isSelected={selected.has(row.id)}
            isSelectable={isSelectable}
            hasState={hasState}
            onSelect={onSelect}
            reorder={reorder}
          />
        );
      })}
    </>
  );
}, sameChunk);

function tableItems(rows: LiveRow[], groups: LiveGroup[], toggledGroups: ReadonlySet<string>): LiveTableItem[] {
  // A parent OWNS its legs wherever the producer listed them. GitHub returns a matrix
  // interleaved with the rest of the run, so walking the rows in order put the head
  // above the first leg it met and left the other four stranded as parentless rows
  // further down the table — under whichever head happened to come next.
  const legs = new Map<string, LiveRow[]>();
  for (const row of rows) {
    if (!row.parent) continue;
    const kept = legs.get(row.parent);
    if (kept) kept.push(row);
    else legs.set(row.parent, [row]);
  }

  // The heads paint in the order the table DECLARED them — by `order`, then by the
  // order they were declared — and a group nobody declared comes after them, keeping
  // the place its first row gave it. Order is declared rather than discovered.
  const declared = new Map(groups.map((group) => [group.id, group]));
  const ordered: LiveGroup[] = [
    ...groups
      .map((group, index) => ({ group, index }))
      .sort((a, b) => {
        const order = (a.group.order ?? 0) - (b.group.order ?? 0);
        return order || a.index - b.index;
      })
      .map(({ group }) => group),
    ...[...legs.keys()].filter((id) => !declared.has(id)).map((id) => ({ id })),
  ];

  const heads: LiveTableItem[] = [];
  for (const group of ordered) {
    const held = legs.get(group.id) ?? [];
    if (held.length === 0) continue;
    const isOpen = toggledGroups.has(group.id) ? group.is_open !== true : group.is_open === true;
    heads.push({
      kind: 'group',
      id: group.id,
      label: group.label || group.id,
      tone: group.tone,
      count: held.length,
      isOpen,
    });
    if (isOpen) for (const leg of held) heads.push({ kind: 'row', row: leg });
  }

  // The heads stand TOGETHER, where the first grouped row was listed; a row that names
  // no parent is simply itself, in the place the producer gave it.
  const visible: LiveTableItem[] = [];
  let isSpliced = false;
  for (const row of rows) {
    if (!row.parent) {
      visible.push({ kind: 'row', row });
      continue;
    }
    if (isSpliced) continue;
    isSpliced = true;
    visible.push(...heads);
  }
  return visible;
}

function TableHeading({ column, index, minWidth, order, sort }: {
  column: LiveTableNode['columns'][number]; index: number; minWidth: number;
  order: LiveTableNode['order']; sort?: (slot: SortSlot) => void;
}) {
  const direction = typeof order !== 'string' && order.by === column.id ? order.dir ?? 'asc' : undefined;
  const label = <InlineMarkdown>{column.label}</InlineMarkdown>;
  const heading = sort ? (
    <Button variant="plain" nativeClick type="button" className="w-full text-inherit" onClick={() => {
      sort(flipSort(direction ? { by: column.id, dir: direction } : order, column.id));
    }}>
      {label}{direction && <span aria-hidden="true"> {direction === 'asc' ? '↑' : '↓'}</span>}
    </Button>
  ) : label;
  return (
    <th scope="col" aria-sort={direction ? (direction === 'asc' ? 'ascending' : 'descending') : undefined}
      className={`px-(--layout-live-inset) py-(--layout-compact) emphasis-regular type-media-caption text-dialog-hint ${
        index > 0 ? 'border-l border-edge' : ''
      } ${column.align === 'right' ? 'text-right' : 'text-left'}`}>
      {index > 0 ? <span className="block" style={{ minWidth: `${minWidth}ch` }}>{heading}</span> : heading}
    </th>
  );
}

function TableRows({
  node,
  onSelect,
  onReorder,
  seq,
}: {
  node: LiveTableNode;
  onSelect?: (nodeId: string, itemIds: string[]) => void;
  onReorder?: Reorder;
  seq: number;
}) {
  const [sort, setSort] = useState<SortSlot>();
  const order = (node.is_sortable && sort) || node.order;
  const rows = useMemo(() => orderedRows({ rows: node.rows, columns: node.columns, order }), [node.rows, node.columns, order]);
  const isSelectable = node.is_selectable && Boolean(onSelect);
  const selected = useMemo(() => new Set(node.selected_ids), [node.selected_ids]);
  /**
   * A parent stays SHUT until the reader opens it, unless the producer DECLARED it
   * open: only they know which group is the interesting one. Opening the parents
   * that held the live selection sounded helpful and was not: `watch` selects every
   * running job, so a matrix in flight stood open on the first paint and sprang back
   * open on the next poll, seconds after the reader had closed it. This set holds the
   * folds the reader TOUCHED, so their own hand always wins over the declaration.
   */
  const [toggledGroups, setToggledGroups] = useState<Set<string>>(() => new Set());
  // A long table paints its first chunks at once and the rest in transition steps,
  // which yield to input, so 5000 rows never hold one frame of the view.
  const [shownChunks, setShownChunks] = useState(TABLE_FIRST_CHUNKS);
  const toggleGroup = useCallback(
    (id: string) =>
      setToggledGroups((was) => {
        const next = new Set(was);
        if (next.has(id)) next.delete(id);
        else next.add(id);
        return next;
      }),
    [],
  );

  const visible = useMemo(() => tableItems(rows, node.groups, toggledGroups), [rows, node.groups, toggledGroups]);

  // A STATE column only when a row has a state to report: a table of plain facts
  // would otherwise grow a column of "Waiting" down its whole length.
  // A producer that already declared its own state column keeps it alone.
  const hasState =
    rows.some((row) => row.tone !== 'idle') &&
    !node.columns.some((column) => /^(state|status)$/i.test(column.label.trim()));
  const span = Math.max(1, node.columns.length + (hasState ? 1 : 0));
  // A column only GROWS while the run lasts. A job that settles turns `in progress` into
  // `success`, and a column that shrank with it moved the whole table under the reader.
  const columnKey = [...node.columns.map((column) => column.id), hasState].join('\u0000');
  const measured = columnSteps(node.columns, rows, hasState);
  const measuredWords = columnWords(node.columns, rows, measured);
  const [widest, setWidest] = useState({ key: columnKey, steps: measured, words: measuredWords });
  const isSameTable = widest.key === columnKey;
  const steps = isSameTable ? widerSteps(widest.steps, measured) : measured;
  const words = isSameTable ? widerSteps(widest.words, measuredWords) : measuredWords;
  if (!isSameTable || steps !== widest.steps || words !== widest.words)
    setWidest({ key: columnKey, steps, words });
  const rowIds = useMemo(() => visible.flatMap((item) => item.kind === 'row' ? [item.row.id] : []), [visible]);
  const reorder = useReorder(node.id, rowIds, seq, node.is_reorderable ? onReorder : undefined, order === 'newest-first');
  const chunks = chunked(visible, TABLE_CHUNK);
  useEffect(() => {
    if (shownChunks >= chunks.length) return;
    startTransition(() => setShownChunks((was) => was + TABLE_STEP_CHUNKS));
  }, [shownChunks, chunks.length]);
  return (
    // A table reads as a TABLE: a frame with a top and a bottom, a header band and a
    // rule between columns (user report: the bare rows did not read as a table). The
    // scroll viewport owns the frame, so a wide table scrolls inside it.
    <div className="overflow-x-auto overscroll-x-contain border border-edge-strong">
      <table
        className="w-full table-fixed border-collapse face-app type-media-copy"
        style={{ minWidth: tableMinWidth(steps) }}
      >
        {/* A FIXED layout: the columns take the `col` widths and the name takes the rest.
            An automatic layout spread the width of the folded group rows, which span every
            column, over all columns, so opening a group moved them (user screenshots). */}
        <colgroup>
          <col />
          {steps.map((step, at) => (
            <col key={at} className={COLUMN_WIDTH[step]} />
          ))}
        </colgroup>
        <thead>
          <tr className="border-b border-edge-strong bg-code">
            {node.columns.map((column, index) => (
              <TableHeading key={column.id} column={column} index={index} minWidth={words[index - 1] ?? 0}
                order={order} sort={node.is_sortable ? setSort : undefined} />
            ))}
            {hasState && (
              <th
                scope="col"
                className="border-l border-edge px-(--layout-live-inset) py-(--layout-compact) text-left emphasis-regular type-media-caption text-dialog-hint"
              >
                State
              </th>
            )}
          </tr>
        </thead>
        <tbody className="divide-y divide-edge">
          {rows.length === 0 && (
            <tr>
              <td className="px-(--layout-live-inset) py-(--layout-sm)" colSpan={span}>
                <Empty>{EMPTY_LINE.table}</Empty>
              </td>
            </tr>
          )}
          {chunks.slice(0, shownChunks).map((items) => (
            <LiveTableChunk
              key={items[0].kind === 'row' ? `row:${items[0].row.id}` : `group:${items[0].id}`}
              items={items}
              nodeId={node.id}
              columns={node.columns}
              selected={selected}
              isSelectable={isSelectable}
              hasState={hasState}
              span={span}
              onSelect={onSelect}
              onToggleGroup={toggleGroup}
              reorder={reorder}
            />
          ))}
        </tbody>
      </table>
    </div>
  );
}

/**
 * Where the work also lives. A `url` is reachable from the phone and opens; a path
 * or an attachment names a place on the MACHINE, so it is stated as text, with the
 * place under its name, rather than dressed as a link that does nothing. A web link
 * ends with an arrow and no word.
 */
function LinkRows({ node }: { node: LiveLinkNode }) {
  if (node.links.length === 0) return <Empty>{EMPTY_LINE.link}</Empty>;
  return (
    <ul className="min-w-0 divide-y divide-edge face-app type-media-detail">
      {node.links.map((link) => (
        <li key={link.id} className="flex min-w-0 items-start gap-(--layout-gap) py-(--layout-compact) first:pt-0 last:pb-0">
          {link.tone && link.tone !== 'idle' && <LineMark tone={link.tone} />}
          <span className="min-w-0 flex-1">
            {link.target_kind === 'url' ? (
              <a
                href={link.target}
                target="_blank"
                rel="noreferrer"
                className="text-white underline decoration-dialog-hint underline-offset-2 [overflow-wrap:anywhere]"
              >
                <InlineMarkdown>{link.label}</InlineMarkdown>
              </a>
            ) : (
              <>
                <span className="block text-white [overflow-wrap:anywhere]">
                  <InlineMarkdown>{link.label}</InlineMarkdown>
                </span>
                {/* A place that only repeats the label says nothing new. */}
                {link.target !== link.label && (
                  <span className="block type-media-caption text-dialog-hint [overflow-wrap:anywhere]">
                    {link.target}
                  </span>
                )}
              </>
            )}
          </span>
          {link.target_kind === 'url' && (
            <span className="flex h-[1lh] shrink-0 items-center text-dialog-hint">
              <ArrowOutIcon className="size-3" />
            </span>
          )}
        </li>
      ))}
    </ul>
  );
}

type NodePresentation = {
  isSettled: boolean;
  entryFor: LiveState['entryFor'];
  onTab: (nodeId: string, childId: string) => void;
  onLocalPress: (nodeId: string) => void;
  onReorder?: Reorder;
  seq: number;
  expanded: Record<string, boolean>;
  toggle: (id: string, value: boolean) => void;
  onActivate?: (id: string) => Promise<void> | void;
  /** The values the operator typed and the view has not echoed yet. */
  values: Record<string, HumanInputValue>;
  /** The host's refusal of each input value, by node id. */
  errors?: Readonly<Record<string, string>>;
  onChange?: (id: string, value: HumanInputValue) => void;
  /** Send a typed value now: the input lost focus or its own Enter fired. */
  onCommit?: (id: string) => void;
  /** Send every input of the view with the submit button `id`. */
  onSubmit?: (id: string) => Promise<void> | void;
  /** The Save and Send actions of an app. Absent, review nodes are read only. */
  app?: AppNodeActions;
  /** The app key that presses each node, by node id. */
  keys?: ReadonlyMap<string, LiveShortcut>;
};

/** The key cap of a bound node. A touch screen has no keys, so it shows only with a mouse. */
function NodeKey({ shortcut }: { shortcut?: LiveShortcut }) {
  if (!shortcut) return null;
  return <Kbd keyName={shortcut.key} pointerOnly className="ml-(--layout-sm) align-middle" />;
}

/** Wait this long after the last keystroke before a `change` goes out. */
export const LIVE_CHANGE_DEBOUNCE_MS = 400;

/** What an input shows: the typed value, the view's value, or the field's default. */
function liveInputValue(node: LiveInputNode, typed: Record<string, HumanInputValue>): HumanInputValue {
  if (Object.hasOwn(typed, node.id)) return typed[node.id];
  const value = node.value;
  if (
    typeof value === 'string' ||
    typeof value === 'number' ||
    typeof value === 'boolean' ||
    (Array.isArray(value) && value.every((item) => typeof item === 'string'))
  ) {
    return value as HumanInputValue;
  }
  return humanInputDefaultValue(node.field);
}

/** Find the button and its nearest enclosing layout. */
function submitScope(nodes: readonly LiveNode[], id: string, scope = nodes): readonly LiveNode[] | undefined {
  for (const node of nodes) {
    if (node.id === id) return scope;
    const children = nestedLiveNodes(node);
    const found = submitScope(children, id, isLiveContainer(node) ? children : scope);
    if (found) return found;
  }
  return undefined;
}

/** Every input value a submit sends. A secret the host already holds stays there. */
function liveSubmitValues(
  nodes: readonly LiveNode[],
  typed: Record<string, HumanInputValue>,
): Record<string, HumanInputValue> {
  return Object.fromEntries(
    liveInputNodes(nodes)
      .filter((node) => Object.hasOwn(typed, node.id) || !node.is_set)
      .map((node) => [node.id, liveInputValue(node, typed)]),
  );
}

/** A form input inside a live view: the same control a question uses. */
function LiveInput({
  node,
  presentation,
  isInline = false,
}: {
  node: LiveInputNode;
  presentation: NodePresentation;
  /** The input is in the app header or a diff toolbar. */
  isInline?: boolean;
}) {
  const { onChange, onCommit } = presentation;
  return (
    <div className="min-w-0" onBlur={() => onCommit?.(node.id)}>
      <HumanInputFieldRow
        isCompact
        isInline={isInline}
        field={node.field}
        selectDisplay={node.display}
        values={{ [node.field.id]: liveInputValue(node, presentation.values) }}
        errors={presentation.errors?.[node.id] ? { [node.field.id]: presentation.errors[node.id] } : {}}
        disabled={presentation.isSettled || !onChange}
        onChange={(_, value) => onChange?.(node.id, value)}
        onSubmit={() => onCommit?.(node.id)}
      />
    </div>
  );
}

/** A choice tile. A selectable card sends one click, like a button. */
function CardTile({
  node,
  onActivate,
  isSettled,
  shortcut,
}: {
  node: LiveCardNode;
  onActivate?: NodePresentation['onActivate'];
  isSettled: boolean;
  shortcut?: LiveShortcut;
}) {
  const [pending, setPending] = useState(false);
  const tone = node.tone ?? 'idle';
  const body = (
    <>
      <span className="flex min-w-0 items-center gap-(--layout-gap)">
        {node.tone && <ToneMark tone={tone} />}
        <span className="min-w-0 truncate type-media-copy emphasis-heading text-white">{node.title}</span>
        <NodeKey shortcut={shortcut} />
      </span>
      {node.text && (
        <span className="block type-media-detail text-dialog-foreground [overflow-wrap:anywhere]">
          <InlineMarkdown>{node.text}</InlineMarkdown>
        </span>
      )}
      {node.meta && (
        <span className="block face-app type-media-caption text-dialog-hint [overflow-wrap:anywhere]">
          {node.meta}
        </span>
      )}
    </>
  );
  // A card that takes a click uses the same frame and fill as other controls.
  const frame = 'block w-full min-w-0 space-y-(--layout-xs) border border-edge-strong px-(--layout-md) py-(--layout-control) text-left';
  if (!node.is_selectable) return <div className={frame}>{body}</div>;
  return (
    <ItemChoice
      checked={false}
      mark={null}
      variant="card"
      data-node-id={node.id}
      aria-keyshortcuts={shortcut ? ariaShortcut(shortcut.key) : undefined}
      disabled={isSettled || pending || !onActivate}
      aria-busy={pending}
      onClick={async () => {
        if (!onActivate || pending) return;
        setPending(true);
        await (async () => {
          await onActivate(node.id);
        })().finally(() => {
          setPending(false);
        });
      }}
    >
      <span className="block space-y-(--layout-xs)">{body}</span>
    </ItemChoice>
  );
}

/**
 * The control rank of each wire variant (#430). A fill shows the primary rank
 * without color. A destructive action uses the error ink.
 */
const BUTTON_RANK = {
  primary: 'default',
  secondary: 'outline',
  destructive: 'destructive',
} as const satisfies Record<ViewButtonVariant, ComponentProps<typeof Button>['variant']>;

function buttonLabel(node: Extract<LiveNode, { type: 'button' }>, shortcut: LiveShortcut | undefined, isBare: boolean) {
  return {
    // The key cap is decorative: the name stays the label, never `Nextn`.
    'aria-label': shortcut || isBare ? node.label : undefined,
    'aria-keyshortcuts': shortcut ? ariaShortcut(shortcut.key) : undefined,
    title: node.hint ?? (isBare ? node.label : undefined),
  };
}

function ActionButton({
  node,
  onActivate,
  isSettled,
  shortcut,
  isIconOnly = false,
}: {
  node: Extract<LiveNode, { type: 'button' }>;
  onActivate?: NodePresentation['onActivate'];
  isSettled: boolean;
  shortcut?: LiveShortcut;
  /** In a compact slot the icon replaces the words. */
  isIconOnly?: boolean;
}) {
  const [pending, setPending] = useState(false);
  const Icon = node.icon ? COMMAND_ICONS[node.icon] : undefined;
  const isBare = Boolean(Icon) && isIconOnly;
  const accessible = buttonLabel(node, shortcut, isBare);
  const activate = async () => {
    if (!onActivate || pending) return;
    setPending(true);
    await (async () => {
      await onActivate(node.id);
    })().finally(() => {
      setPending(false);
    });
  };
  const control = {
    ...accessible,
    'data-node-id': node.id,
    'aria-busy': pending,
    disabled: isSettled || node.is_disabled || pending || !onActivate,
    onClick: activate,
  };
  if (isIconOnly && Icon) {
    return (
      <Button {...control} variant={node.is_selected === undefined ? BUTTON_RANK[node.variant] : 'ghost'}
        size="icon" aria-pressed={node.is_selected} className="aria-pressed:text-accent-ink">
        <Icon className="size-4" />
        <NodeKey shortcut={shortcut} />
      </Button>
    );
  }
  const content = <>{Icon && <Icon className="size-4" />}{node.label}<NodeKey shortcut={shortcut} /></>;
  if (node.is_selected !== undefined) return <Toggle {...control} pressed={node.is_selected}>{content}</Toggle>;
  return (
    <Button {...control} variant={BUTTON_RANK[node.variant]} className={isIconOnly ? 'flex items-center justify-center' : undefined}>
      {content}
    </Button>
  );
}

function ViewDialog({
  node,
  load,
  onSelect,
  presentation,
}: {
  node: Extract<LiveContainerNode, { type: 'dialog' }>;
  load?: (nodeId: string, from: number, limit: number, query?: string) => Promise<LiveLogPage>;
  onSelect?: (nodeId: string, itemIds: string[]) => void;
  presentation: NodePresentation;
}) {
  if (!node.is_open || presentation.isSettled) return null;
  const close = () => void presentation.onActivate?.(node.id);
  const content = (
    <DialogContent title={node.label} subtitle={node.description} describeWithSubtitle onClose={close} manageFocus>
      <div title={node.hint} className="min-h-0 flex-1 overflow-auto p-(--layout-lg) sm:p-(--layout-xxl)">
        <ViewFlex>
          {node.children.map((child) => (
            <NodeCell key={child.id} node={child} load={load} onSelect={onSelect} presentation={presentation} />
          ))}
        </ViewFlex>
      </div>
    </DialogContent>
  );
  return node.side && node.side !== 'center'
    ? <Sheet side={node.side} onOpenChange={close}>{content}</Sheet>
    : <Dialog variant="fit" onOpenChange={close}>{content}</Dialog>;
}

type NodeCellProps = {
  node: LiveNode;
  load?: (nodeId: string, from: number, limit: number, query?: string) => Promise<LiveLogPage>;
  onSelect?: (nodeId: string, itemIds: string[]) => void;
  presentation: NodePresentation;
  /** A control that stands under the headline and its detail, or under a leading bar. */
  statusAction?: ReactNode;
  inRow?: boolean;
  compact?: boolean;
};

function EachRows({ node, load, onSelect, presentation }: Pick<NodeCellProps, 'load' | 'onSelect' | 'presentation'> & { node: Extract<LiveContainerNode, { type: 'each' }> }) {
  const rows = presentation.entryFor(node)?.each;
  const reorder = useReorder(node.id, rows?.map((row) => row.id) ?? [], presentation.seq, presentation.onReorder);
  if (!node.children.length && !reorder) return node.empty && <Empty>{node.empty}</Empty>;
  const cell = (child: LiveNode) => (
    <div key={child.id} className="min-w-0"><NodeCell {...{ node: child, load, onSelect, presentation }} /></div>
  );
  return <ViewFlex>{reorder && rows ? rows.map(({ id, children }) => (
    <div key={id} {...reorder(id)} className="min-w-0 cursor-grab">
      <ViewFlex>{children.map(cell)}</ViewFlex>
    </div>
  )) : node.children.map(cell)}</ViewFlex>;
}

function NodeLayout({ node, load, onSelect, presentation }: Pick<NodeCellProps, 'load' | 'onSelect' | 'presentation'> & { node: Exclude<LiveContainerNode, { type: 'dialog' }> }) {
  if (node.type === 'each') return <EachRows {...{ node, load, onSelect, presentation }} />;
  const children = node.children.map((child) => (
    <div key={child.id} className={node.type === 'flex' ? viewFlexChildClass(node.direction, child.type, child.is_growing) : 'min-w-0'}>
      <NodeCell node={child} load={load} onSelect={onSelect} presentation={presentation} inRow={node.type === 'flex' && node.direction === 'row'} />
    </div>
  ));
  if (node.type === 'tabs') {
    const tabs = presentation.entryFor(node)?.tabs;
    if (!tabs) return null;
    return <Tabs label={node.label} choices={tabs.choices} selected={tabs.selected}
      onSelect={(id) => presentation.onTab(node.id, id)}>{children}</Tabs>;
  }
  if (node.type === 'flex') return <ViewFlex direction={node.direction} is_wrapping={node.is_wrapping} gap={node.gap} align={node.align} justify={node.justify}>{children}</ViewFlex>;
  if (node.type === 'grid') return <ViewGrid columns={node.columns} min_width={node.min_width} gap={node.gap}>{children}</ViewGrid>;
  const Icon = node.icon && COMMAND_ICONS[node.icon];
  const icon = Icon && <Icon className="size-4 shrink-0" />;
  if (node.type === 'section') {
    return <ViewSection label={node.label} description={node.description} icon={icon}><ViewFlex>{children}</ViewFlex></ViewSection>;
  }
  const open = presentation.expanded[node.id] ?? (!presentation.isSettled && node.default_expanded === true);
  return <ViewCollapsible label={node.label} description={node.description} icon={icon} isOpen={open} onToggle={() => presentation.toggle(node.id, !open)}><ViewFlex>{children}</ViewFlex></ViewCollapsible>;
}

const NodeCell = memo(function NodeCell(props: NodeCellProps) {
  const { node } = props;
  const body = <NodeBody {...props} />;
  if (!node.hint || node.type === 'button' || node.type === 'dialog' || node.type === 'menu') return body;
  return <div title={node.hint} className="min-w-0">{body}</div>;
});

function buttonPress(node: Extract<LiveNode, { type: 'button' }>, presentation: NodePresentation) {
  if (node.is_local) return presentation.onLocalPress;
  const entry = presentation.entryFor(node);
  return (node.action === 'submit' && !entry?.item ? presentation.onSubmit : presentation.onActivate)
    ?? (entry?.actions ? presentation.onLocalPress : undefined);
}

function TextNode({ node, inRow, presentation }: Pick<NodeCellProps, 'node' | 'inRow' | 'presentation'>) {
  return (
    <>
      {/* A divider is vertical in a flex row. */}
      {node.type === 'divider' &&
        (inRow ? (
          <div
            role="separator"
            aria-orientation="vertical"
            className="flex h-[1lh] items-center face-app type-media-copy"
          >
            <span className="h-full w-px bg-edge-strong" />
          </div>
        ) : (
          <hr className="m-0 w-full border-0 border-t border-edge-strong" />
        ))}
      {node.type === 'paragraph' && (
        <ViewParagraph>
          <InlineMarkdown>{node.text}</InlineMarkdown>
        </ViewParagraph>
      )}
      {node.type === 'heading' && (
        <ViewHeading level={node.level}>
          <InlineMarkdown>{node.text}</InlineMarkdown>
        </ViewHeading>
      )}
      {node.type === 'code' &&
        (node.start_line !== undefined || node.marks?.length ? (
          <NumberedCode {...node} />
        ) : (
          <div className="min-w-0 border border-edge-strong bg-code px-(--layout-md) py-(--layout-sm)">
            {node.language && (
              <span className="block pb-(--layout-xs) face-app type-media-caption text-dialog-hint">
                {node.language}
              </span>
            )}
            <pre
              tabIndex={0}
              aria-label={node.label || 'Code'}
              className="max-h-64 overflow-auto whitespace-pre face-app type-media-copy text-code-foreground"
            >
              <code>{node.text}</code>
            </pre>
          </div>
        ))}
      {node.type === 'spinner' && (
        <p className="flex items-center gap-(--layout-gap) face-app type-media-copy text-white">
          {node.is_active && !presentation.isSettled && (
            <Spinner pattern={node.variant} variant="accent" />
          )}
          <span>{node.text}</span>
        </p>
      )}
    </>
  );
}

function ActionNodes({ node, presentation, statusAction, compact }: Pick<NodeCellProps, 'node' | 'presentation' | 'statusAction' | 'compact'>) {
  return (
    <>
      {node.type === 'button' && (
        <ActionButton
          node={node}
          isSettled={presentation.isSettled}
          onActivate={buttonPress(node, presentation)}
          shortcut={presentation.keys?.get(node.id)}
          isIconOnly={compact}
        />
      )}
      {node.type === 'card' && (
        <CardTile
          node={node}
          isSettled={presentation.isSettled}
          onActivate={presentation.onActivate}
          shortcut={presentation.keys?.get(node.id)}
        />
      )}
      {node.type === 'status' && <StatusRow node={node} action={statusAction} />}
      {node.type === 'progress' && <ProgressRow node={node} />}
      {node.type === 'progress' && statusAction && (
        <div className="flex pt-(--layout-lg)">{statusAction}</div>
      )}
      {node.type === 'tally' && <TallyBar {...node} />}
      {node.type === 'compare' && <CompareGrid rows={node.rows} />}
      {node.type === 'steps' && <StepsRows steps={node.steps} />}
      {node.type === 'timeline' && (
        <TimelineRows node={node} isSettled={presentation.isSettled} />
      )}
      {node.type === 'badge' && <BadgeRow badges={node.badges} />}
      {node.type === 'list' && <ListRows node={node} />}
      {node.type === 'chart' && <ChartView node={node} />}
    </>
  );
}

function MediaNodes({ node, onSelect, presentation }: Pick<NodeCellProps, 'node' | 'onSelect' | 'presentation'>) {
  return (
    <>
      {node.type === 'table' && <TableRows node={node} onSelect={onSelect} onReorder={presentation.entryFor(node)?.item ? undefined : presentation.onReorder} seq={presentation.seq} />}
      {node.type === 'link' && <LinkRows node={node} />}
      {node.type === 'diff' && (
        <DiffNodeView
          node={node}
          heading={node.label ? <NodeLabel>{node.label}</NodeLabel> : undefined}
          actions={presentation.app}
          commands={{
            onActivate: presentation.onActivate,
            keys: presentation.keys,
            isSettled: presentation.isSettled,
            renderToggle: (toggle) => <LiveInput node={toggle} presentation={presentation} isInline />,
          }}
        />
      )}
      {node.type === 'thread' && <ThreadNodeView node={node} actions={presentation.app} />}
      {node.type === 'scene' && <LiveScene node={node} />}
      {node.type === 'canvas' &&
        (node.cards.length === 0 ? (
          <Empty>{EMPTY_LINE.canvas}</Empty>
        ) : (
          <LiveCanvas node={node} mark={canvasMark} onSelect={onSelect} app={presentation.app} />
        ))}
      {node.type === 'image' && <ImageNodeView node={node} />}
      {node.type === 'media' && <MediaNodeView node={node} />}
      {node.type === 'avatar' && <Avatar name={node.text} size={node.size} className={node.tone && rowInk(node.tone)} />}
      {node.type === 'skeleton' && <Skeleton lines={node.lines} variant={node.variant} />}
    </>
  );
}

function LogDisclosure({ node, load, presentation }: Pick<NodeCellProps, 'load' | 'presentation'> & { node: LiveLogNode }) {
  const contentId = useId();
  const isOpen = Object.hasOwn(presentation.expanded, node.id)
    ? presentation.expanded[node.id]
    : !presentation.isSettled && node.default_expanded === true;
  const label = node.label || 'Output';
  return (
    <>
      <CollapsibleTrigger
        className="max-w-fit"
        open={isOpen}
        variant="branch"
        inlineChevron
        size="lg"
        aria-label={label}
        aria-controls={isOpen ? contentId : undefined}
        onClick={() => presentation.toggle(node.id, !isOpen)}
        tally={<span className="emphasis-regular type-media-detail text-dialog-hint">{node.total_lines} lines</span>}
      >
        <NodeLabel>{label}</NodeLabel>
      </CollapsibleTrigger>
      {!isOpen && <LogErrors node={node} label={label} />}
      <CollapsibleContent open={isOpen}>
        <div id={contentId} className="min-w-0">
          <LogRows
            node={node}
            load={
              load &&
              ((from, limit, query) =>
                query === undefined
                  ? load(node.id, from, limit)
                  : load(node.id, from, limit, query))
            }
          />
        </div>
      </CollapsibleContent>
    </>
  );
}

function NodeBody({
  node,
  load,
  onSelect,
  presentation,
  statusAction,
  inRow = false,
  compact = false,
}: NodeCellProps) {
  if (node.type === 'dialog') {
    return <ViewDialog node={node} load={load} onSelect={onSelect} presentation={presentation} />;
  }
  if (node.type === 'menu') {
    return <AppCommandMenu node={node} isSettled={presentation.isSettled} onActivate={presentation.onActivate} keys={presentation.keys} />;
  }
  if (isLiveContainer(node)) return <NodeLayout {...{ node, load, onSelect, presentation }} />;
  return (
    <div className="min-w-0 space-y-(--layout-sm)">
      {isLiveInputNode(node) ? (
        <LiveInput node={node} presentation={presentation} isInline={compact} />
      ) : node.type === 'log' ? (
        <LogDisclosure {...{ node, load, presentation }} />
      ) : (
        <>
          {node.label && node.type !== 'button' && node.type !== 'card' &&
            node.type !== 'diff' && <NodeLabel>{node.label}</NodeLabel>}
          <div className="min-w-0">
            <TextNode {...{ node, inRow, presentation }} />
            <ActionNodes {...{ node, presentation, statusAction, compact }} />
            <MediaNodes {...{ node, onSelect, presentation }} />
          </div>
        </>
      )}
    </div>
  );
}

/**
 * The one line a run is worth while its picture is folded away: the newest status
 * it carries, else how far it has come. The terminal's collapsed row reads the
 * same way (`live-view/status-summary`), so a run says the same thing on both
 * surfaces.
 */
export function runSummary(nodes: LiveNode[]): string {
  const status = findNode(
    nodes,
    (node): node is LiveStatusNode => node.type === 'status' && node.text.trim() !== '',
  );
  if (status) return status.text;
  const progress = findNode(nodes, (node): node is LiveProgressNode => node.type === 'progress');
  const fraction = progress ? liveFraction(progress) : null;
  return fraction === null ? '' : `${livePercent(fraction)}%`;
}

/** The tone of the newest status, the state a pin or a folded row shows. */
export function runTone(nodes: LiveNode[]): LiveTone {
  return findNode(nodes, (node): node is LiveStatusNode => node.type === 'status')?.tone ?? 'idle';
}

/** Depth first, because a status inside a group still says what the run is doing. */
function findNode<T extends LiveNode>(
  nodes: LiveNode[],
  pick: (node: LiveNode) => node is T,
): T | undefined {
  for (const node of nodes) {
    if (pick(node)) return node;
    const inner = findNode(nestedLiveNodes(node), pick);
    if (inner) return inner;
  }
  return undefined;
}

function useLiveLogic(view: LiveViewModel, isSettled: boolean) {
  const [held, setHeld] = useState(() => ({ id: view.id, initial: view.state, store: new LiveState(view.state ?? {}) }));
  if (held.id !== view.id || !jsonEqual(held.initial, view.state)) {
    setHeld({ id: view.id, initial: view.state, store: new LiveState(view.state ?? {}) });
  }
  const store = held.store;
  const getProjection = useCallback(() => store.project(view.nodes, isSettled), [store, view.nodes, isSettled]);
  const { nodes } = useSyncExternalStore(store.subscribe, getProjection, getProjection);
  return { nodes, getProjection, store };
}

const NO_TYPED_VALUES: Record<string, HumanInputValue> = {};

/** Paint one view from its definition and the local state of this panel. */
export function LiveViewPanel({
  view,
  onInterrupt,
  onSelect,
  onActivate,
  onReorder,
  onChange,
  onSubmit,
  isInterrupting = false,
  error,
  load,
  isSettled = false,
  embedded = false,
  inDialog = false,
  app,
  errors,
}: {
  view: LiveViewModel;
  /** Stop the view, carrying the comment the human left — `null` when they left none. */
  onInterrupt?: (note: string | null) => void;
  /** Live selection, or local snapshot browsing in a receipt; omit when unavailable. */
  onSelect?: (nodeId: string, itemIds: string[]) => void;
  onActivate?: (nodeId: string, copy?: ViewCopy) => Promise<void> | void;
  onReorder?: Reorder;
  /**
   * Send one input's new value. The panel waits for a pause in the typing. An app
   * answers the state version that holds the value: from there the view's value shows.
   */
  onChange?: (nodeId: string, value: HumanInputValue) => Promise<number | void> | number | void;
  /** Send every input value with the submit button `nodeId`. */
  onSubmit?: (nodeId: string, values: Record<string, HumanInputValue>) => Promise<void> | void;
  isInterrupting?: boolean;
  error?: string | null;
  load?: (nodeId: string, from: number, limit: number, query?: string) => Promise<LiveLogPage>;
  /**
   * The run is OVER and this is its record. Nothing spins, and the section stops
   * being a live region: a picture that cannot change again must not announce
   * itself to a screen reader as one that can.
   */
  isSettled?: boolean;
  /** Frame RUN below ACTIVITY without enclosing the other execution content. */
  embedded?: boolean;
  /**
   * The run fills its own dialog. The dialog's band already names it, so the panel
   * paints no second title and no frame: a box inside the dialog's box.
   */
  inDialog?: boolean;
  /** The Save and Send actions of an app attachment. */
  app?: AppNodeActions;
  /** The host's refusal of each input value, by node id. */
  errors?: Readonly<Record<string, string>>;
}) {
  // The stop is ARMED before it is sent, exactly as Escape arms it in the
  // terminal: the comment travels WITH the interrupt, so the run reads WHY it
  // was stopped and not merely that it was. `null` is "not armed" — an empty
  // string is an armed stop nobody has typed into yet.
  const phase = `${view.id}:${isSettled}`;
  const { nodes, getProjection, store } = useLiveLogic(view, isSettled);
  // The header nodes that an app declares stand in its band, when the frame has one.
  const band = useContext(BandSlotContext);
  const headerNodes = band
    ? (view.header ?? []).flatMap((id) => nodes.filter((node) => node.id === id))
    : [];
  const inBand = new Set(headerNodes.map((node) => node.id));
  const { presentation } = useNodePresentation({
    phase, onChange, view, nodes, isSettled, store, getProjection, onReorder, app, onActivate, errors,
    onSubmit,
  });
  const [opened, setOpened] = useState(false);
  // What the row SAYS while the picture is folded away — see `runSummary`.
  const summary = embedded ? runSummary(nodes) : '';
  const {
    setNote, isArmed, noteText, sendStop, canInterrupt, isCard, headlineHoldsStop, stopButton,
    stopInHeadline,
  } = useRunInterrupt({
    isSettled, onInterrupt, embedded, inDialog, nodes, isInterrupting,
  });
  return (
    <>
      {/* Embedded, a run is a band like the TUI draws it: no frame of its own, the
          execution group's column, and the same row rhythm as the CODE and ACTIVITY
          bands beside it. Only the standalone dialog keeps a frame. */}
      <section
        className={`live-view-panel min-w-0 overflow-clip ${
          isCard ? 'bg-panel outline -outline-offset-1 outline-edge-strong' : ''
        }`}
        data-execution-run={embedded || undefined}
        data-live-view-id={view.id}
        tabIndex={-1}
        role={isSettled ? undefined : 'status'}
        aria-live={isSettled ? undefined : 'polite'}
      >
        <RunControls {...{
          inDialog, canInterrupt, headlineHoldsStop, embedded, view, setOpened, summary, isCard, stopButton,
          setNote, isInterrupting, isSettled, onInterrupt, isArmed, sendStop, noteText, error,
        }} />
        {/* THE TRANSCRIPT STATES A RUN; IT DOES NOT PAINT IT. A build observation
            painted in place stood taller than the turn that opened it and pushed the
            answer off the screen — the same rule a settled run obeys one row above
            (`LiveRunRow`). The picture is one press away, in the run's own screen. */}
        {/* SPACE separates the sections, not a rule under every node: a hairline between
            each pair fenced the run into a stack of boxes. Only the log, the secondary
            reading, keeps a rule above it. */}
        {!embedded && (
          <RunNodes {...{ inDialog, nodes, inBand, load, onSelect, presentation, stopInHeadline }} />
        )}
        <RunBand {...{ band, headerNodes, load, onSelect, presentation }} />
      </section>
      {embedded && opened && (
        <OpenedRun
          view={view}
          onInterrupt={onInterrupt}
          onSelect={onSelect}
          onActivate={onActivate}
          onReorder={onReorder}
          onChange={onChange}
          onSubmit={onSubmit}
          error={error}
          isInterrupting={isInterrupting}
          load={load}
          isSettled={isSettled}
          onClose={() => setOpened(false)}
        />
      )}
    </>
  );
}

/** An opened run: its panel in the session's dialog. Its row and a closed step digest open it. */
function OpenedRun({
  onClose,
  ...panel
}: Omit<Parameters<typeof LiveViewPanel>[0], 'embedded'> & { onClose: () => void }) {
  return (
    <RunDialog
      title={panel.view.title}
      subtitle={
        panel.view.description ? <InlineMarkdown>{panel.view.description}</InlineMarkdown> : undefined
      }
      onClose={onClose}
    >
      <div className="min-h-0 flex-1 overflow-y-auto py-(--layout-md)">
        <LiveViewPanel {...panel} inDialog />
      </div>
    </RunDialog>
  );
}

/**
 * AN OPENED RUN IS A DIALOG, NOT THE WHOLE APPLICATION.
 *
 * A run used to open in the artifact overlay — the viewport-pinned layer a document
 * opens in — which is right for a document and wrong for a run: on a desktop one
 * click papered the session list, the transcript and the composer with a single
 * view. It opens in the app's ONE dialog instead (`Modal` + `DialogFrame`), and that
 * dialog belongs to the session it came from (`within="session"`): the whole glass on
 * a phone, the whole chat pane on a desk, with the list beside it neither dimmed nor
 * covered. It FILLS that pane: held to the desktop question box it opened as a small
 * window in the middle of the session it reports on.
 *
 * The run paints no frame and no second title in here (`inDialog`): the dialog is
 * its box, and the dialog's band is its one title.
 */
export function RunDialog({
  title,
  subtitle,
  footer,
  closeLabel,
  within = 'session',
  wrapActions,
  actions,
  leading,
  onClose,
  children,
}: {
  title: string;
  /** What the band REPORTS under the run's name — a settled run's verdict. */
  subtitle?: ReactNode;
  /** A docked strip under the body, such as the key legend of an app. */
  footer?: ReactNode;
  /** The name of the way out, when it is not "Close <title>". */
  closeLabel?: string;
  /** What the dialog stands over: its session pane, or the whole shell for a global app. */
  within?: 'app' | 'session';
  wrapActions?: boolean;
  /** `BandButton` cells in the band, before the way out. */
  actions?: ReactNode;
  leading?: ReactNode;
  onClose: () => void;
  children: ReactNode;
}) {
  // Escape is the way out a keyboard has. An ARMED interrupt inside the run stops the
  // key before it reaches here, so Escape sends that stop rather than closing the run.
  const isActive = useSessionActive();
  const escape = useEffectEvent(onClose);
  useEffect(() => {
    if (!isActive) return;
    function onKey(event: KeyboardEvent) {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      escape();
    }
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [isActive]);
  return (
    <Dialog within={within} onOpenChange={onClose}>
      <DialogContent
        title={title}
        leading={leading}
        subtitle={subtitle}
        actions={actions}
        wrapActions={wrapActions}
        footer={footer}
        closeLabel={closeLabel}
        onClose={onClose}
      >
        {/* The run keeps the band's rail: each node brings its own `--layout-live-inset`, so
            a second gutter here doubled the side margin on a phone (user report). */}
        <div className="flex min-h-0 min-w-0 flex-1 flex-col">{children}</div>
      </DialogContent>
    </Dialog>
  );
}

/** Open views as one-line runs, or in the session's dialog when `onClose` is given. */
function submitFailure(outcome: { errors?: Record<string, string>; reason?: string }) {
  return Object.values(outcome.errors ?? {})[0] ?? outcome.reason ?? 'The view did not accept these values.';
}

export function LiveView({
  views,
  client,
  sid,
  onClose,
  inPanel = false,
}: {
  views: LiveViewModel[];
  client: GatewayClient;
  /** The session that shows the views. */
  sid: string;
  /** Paint each view without a frame or a title, inside the side panel. */
  inPanel?: boolean;
  /** Show the views already opened in the session's dialog, and call this when it closes. */
  onClose?: () => void;
}) {
  const [stopping, setStopping] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);

  if (views.length === 0) return null;

  const send = (viewId: string, action: ViewAction) => client.viewAction(sid, viewId, action);

  // The note the human typed rides WITH the stop: one call, so the run never
  // resumes on an interrupt whose reason is still in flight behind it.
  const interrupt = (viewId: string, note: string | null) => {
    setStopping(viewId);
    setError(null);
    send(viewId, {
        action: 'interrupt',
        ...(note ? { note } : {}),
      })
      .catch(() => setError('That view would not stop. It may have just finished.'))
      .finally(() => setStopping(null));
  };

  const select = (viewId: string, nodeId: string, itemIds: string[]) => {
    setError(null);
    send(viewId, {
        action: 'select',
        node_id: nodeId,
        item_ids: itemIds,
      })
      .catch(() => setError('That job could not be selected. It may have just finished.'));
  };

  const activate = async (viewId: string, nodeId: string, copy?: ViewCopy) => {
    setError(null);
    const action: ViewAction = { action: 'activate', node_id: nodeId, ...(copy ? { copy } : {}) };
    try {
      const outcome = await send(viewId, action);
      if (!outcome.is_accepted)
        setError('That action is unavailable. The button may be disabled or the run finished.');
    } catch {
      setError('That action could not be confirmed. Check the run before trying again.');
    }
  };

  const reorder = async (viewId: string, action: ViewReorderAction) => {
    setError(null);
    try {
      const outcome = await send(viewId, action);
      if (!outcome.is_accepted) setError('That item could not be moved. Check the current order and try again.');
    } catch {
      setError('That move could not be confirmed. Check the connection and try again.');
    }
  };

  const change = async (viewId: string, nodeId: string, value: HumanInputValue) => {
    try {
      const outcome = await send(viewId, { action: 'change', node_id: nodeId, value });
      if (!outcome.is_accepted) setError('That value was refused, or the view has ended.');
    } catch {
      setError('That value could not be sent. Check the connection and try again.');
    }
  };

  const submit = async (viewId: string, nodeId: string, values: Record<string, HumanInputValue>) => {
    setError(null);
    try {
      const outcome = await send(viewId, { action: 'submit', node_id: nodeId, values });
      if (!outcome.is_accepted) {
        setError(submitFailure(outcome));
      }
    } catch {
      setError('These values could not be sent. Check the connection and try again.');
    }
  };

  const readLog = (viewId: string) => (nodeId: string, from: number, limit: number, query?: string) =>
    client.liveViewLog(sid, viewId, nodeId, from, limit, query);

  const panels = views.map((view) => {
    const panel = {
      view,
      error: stopping === null ? error : null,
      isInterrupting: stopping === view.id,
      // A panel is the tool surface of an extension, not a run: it has nothing to stop.
      onInterrupt:
        livePlacement(view) === 'panel'
          ? undefined
          : (note: string | null) => interrupt(view.id, note),
      onSelect: (nodeId: string, itemIds: string[]) => select(view.id, nodeId, itemIds),
      onActivate: (nodeId: string, copy?: ViewCopy) => activate(view.id, nodeId, copy),
      onReorder: (action: ViewReorderAction) => { void reorder(view.id, action); },
      onChange: (nodeId: string, value: HumanInputValue) => change(view.id, nodeId, value),
      onSubmit: (nodeId: string, values: Record<string, HumanInputValue>) =>
        submit(view.id, nodeId, values),
      load: readLog(view.id),
    };
    if (inPanel) return <LiveViewPanel key={view.id} {...panel} inDialog />;
    return onClose ? (
      <OpenedRun key={view.id} {...panel} onClose={onClose} />
    ) : (
      <LiveViewPanel key={view.id} {...panel} embedded />
    );
  });
  return panels;
}

function LogSearchResults({ search, isSearching, result, load, node, searchError, find, clearSearch, previous, next }: {
  search: string | null;
  isSearching: boolean;
  result: { page: LiveLogPage; window: string[]; } | null;
  load: ((from: number, limit: number, query?: string) => Promise<LiveLogPage>) | undefined;
  node: LiveLogNode;
  searchError: boolean;
  find: (query: string, from?: number) => Promise<void>;
  clearSearch: () => void;
  previous: number | null;
  next: number | null;
}) {
  return (
    <>
      {search && (
        <div className="space-y-(--layout-sm)">
          <p role="status" className="break-words face-app type-media-detail text-dialog-hint">
            {`“${search}”: `}
            {isSearching
              ? 'Searching…'
              : result
                ? `${result.page.matched} matches in ${result.page.total} recorded lines`
                : 'Search results'}
            {!load && '. Loaded lines only'}
          </p>
          {result && result.window !== node.lines && (
            <p className="face-app type-media-detail text-dialog-hint">Log changed. Refresh results.</p>
          )}
          {searchError && (
            <p role="alert" className="face-app type-media-detail text-err">
              Could not read log. Try again.
            </p>
          )}
          <div className="flex flex-wrap gap-x-(--layout-gap) gap-y-(--layout-xl)">
            <Button variant="outline" onClick={() => void find(search)}>
              Refresh results
            </Button>
            <Button variant="outline" onClick={clearSearch}>
              Clear search
            </Button>
            {(previous !== null || next !== null) && (
              <>
                <Button variant="outline" disabled={isSearching || previous === null} onClick={() => void find(search, previous ?? 0)}>
                  Previous matches
                </Button>
                <Button variant="outline" disabled={isSearching || next === null} onClick={() => void find(search, next ?? 0)}>
                  Next matches
                </Button>
              </>
            )}
          </div>
          {result && result.page.lines.length === 0 && <Empty>No matching lines.</Empty>}
        </div>
      )}
    </>
  );
}

function LogReadStatus({ search, isReading, readError, setReadAttempt, node, head }: {
  search: string | null;
  isReading: boolean;
  readError: boolean;
  setReadAttempt: React.Dispatch<React.SetStateAction<number>>;
  node: LiveLogNode;
  head: LogHistory | null;
}) {
  return (
    <>
      {!search && isReading && (
        <p role="status" className="face-app type-media-detail text-dialog-hint">
          Reading earlier lines…
        </p>
      )}
      {!search && readError && (
        <div className="flex flex-wrap items-baseline gap-x-(--layout-gap) gap-y-(--layout-xl)">
          <p role="alert" className="face-app type-media-detail text-err">
            Could not read the earlier lines.
          </p>
          <Button variant="outline" onClick={() => setReadAttempt((count) => count + 1)}>
            Try again
          </Button>
        </div>
      )}
      {!search && node.lines.length === 0 && !head && <Empty>{EMPTY_LINE.log}</Empty>}
    </>
  );
}

function RunHeader({
  embedded, inDialog, view, setOpened, summary, isCard, canInterrupt, stopButton, setNote,
  isInterrupting, isSettled, onInterrupt, isArmed,
}: {
  embedded: boolean;
  inDialog: boolean;
  view: LiveViewModel;
  setOpened: React.Dispatch<React.SetStateAction<boolean>>;
  summary: string;
  isCard: boolean;
  canInterrupt: boolean;
  stopButton: React.JSX.Element;
  setNote: React.Dispatch<React.SetStateAction<string | null>>;
  isInterrupting: boolean;
  isSettled: boolean;
  onInterrupt: ((note: string | null) => void) | undefined;
  isArmed: boolean;
}) {
  return (
    <header
      className={
        embedded
          ? 'flex min-h-9 min-w-0 items-center gap-(--layout-gap) mouse:min-h-7'
          : inDialog
            ? 'flex min-w-0 items-center gap-(--layout-gap) px-(--layout-live-inset) pb-(--layout-sm)'
            : 'flex items-start gap-(--layout-gap) border-b border-edge-strong px-(--layout-live-inset) py-(--layout-control)'
      }
    >
      <RunTitle {...{ embedded, view, setOpened, summary, isCard, canInterrupt, stopButton }} />
      {canInterrupt &&
        !isCard &&
        (embedded ? (
          <Button
            variant="link-band"
            className="shrink-0 self-center"
            onClick={() => setNote('')}
            disabled={isInterrupting}
          >
            {isInterrupting ? 'Stopping...' : 'Interrupt'}
          </Button>
        ) : (
          stopButton
        ))}
      {/* The band ends INTERRUPT | LIVE: the verb, the rule a terminal prints between two
          words, and the run's state last. Both words PRESS — LIVE opens the run the row is
          reporting — and each keeps its 44px reach in an invisible pseudo-element, so the
          row stays a line of text under the finger too. */}
      {embedded && !isSettled && (
        <>
          {onInterrupt && !isArmed && (
            <span
              aria-hidden="true"
              className="shrink-0 select-none face-app type-media-detail text-dialog-hint"
            >
              |
            </span>
          )}
          <Button
            variant="link-band"
            className="shrink-0"
            aria-label={`Open the live run ${view.title}`}
            onClick={() => setOpened(true)}
          >
            LIVE
          </Button>
        </>
      )}
    </header>
  );
}

function InterruptForm({ embedded, sendStop, onInterrupt, noteText, setNote, view, isInterrupting }: {
  embedded: boolean;
  sendStop: (send: (note: string | null) => void) => void;
  onInterrupt: (note: string | null) => void;
  noteText: string;
  setNote: React.Dispatch<React.SetStateAction<string | null>>;
  view: LiveViewModel;
  isInterrupting: boolean;
}) {
  return (
    <form
      className={`flex flex-wrap items-center gap-x-(--layout-gap) gap-y-(--layout-xl) py-(--layout-sm) ${
        embedded ? '' : 'px-(--layout-live-inset)'
      }`}
      onSubmit={(event) => {
        event.preventDefault();
        sendStop(onInterrupt);
      }}
      onKeyDown={(event) => {
        // Escape STOPS. It is the key that ARMED the interrupt, so it is the
        // key that sends it, note and all — the terminal answers the same
        // key the same way. `Keep watching` is the way back here, because a
        // phone has no Backspace to fall out of an empty line with.
        if (event.key !== 'Escape') return;
        event.preventDefault();
        event.stopPropagation();
        sendStop(onInterrupt);
      }}
    >
      <Input
        autoFocus
        className="min-w-40 flex-1"
        value={noteText}
        maxLength={LIVE_NOTE_CHARS}
        onChange={(event) => setNote(event.target.value)}
        placeholder="why stop it? (optional)"
        aria-label={`Why are you stopping ${view.title}?`}
      />
      <Button type="submit" variant="default" disabled={isInterrupting}>
        Interrupt
      </Button>
      <Button type="button" variant="outline" onClick={() => setNote(null)}>
        Keep watching
      </Button>
    </form>
  );
}

function RunNodes({ inDialog, nodes, inBand, load, onSelect, presentation, stopInHeadline }: {
  inDialog: boolean;
  nodes: LiveNode[];
  inBand: Set<string>;
  load: ((nodeId: string, from: number, limit: number, query?: string) => Promise<LiveLogPage>) | undefined;
  onSelect: ((nodeId: string, itemIds: string[]) => void) | undefined;
  presentation: NodePresentation;
  stopInHeadline: React.JSX.Element | undefined;
}) {
  return (
    <ul className={`space-y-(--layout-xxl) ${inDialog ? 'pt-(--layout-sm) pb-(--layout-lg)' : 'py-(--layout-lg)'}`}>
      {nodes.map((node, index) => {
        if (inBand.has(node.id)) return null;
        return (
          <li
            key={node.id}
            className={`min-w-0 ${node.type === 'divider' || node.type === 'diff' ? '' : 'px-(--layout-live-inset)'} ${
              node.type === 'log' && index > 0
                ? 'relative pt-(--layout-lg) before:absolute before:inset-x-(--layout-live-inset) before:top-0 before:border-t before:border-edge-strong'
                : ''
            }`}
          >
            <NodeCell
              node={node}
              load={load}
              onSelect={onSelect}
              presentation={presentation}
              statusAction={index === 0 ? stopInHeadline : undefined}
            />
          </li>
        );
      })}
    </ul>
  );
}

function useNodePresentation({
  phase, onChange, view, nodes, isSettled, store, getProjection, onReorder, app, onActivate, errors,
  onSubmit,
}: {
  phase: string;
  onChange: ((nodeId: string, value: HumanInputValue) => Promise<number | void> | number | void) | undefined;
  view: LiveViewModel;
  nodes: LiveNode[];
  isSettled: boolean;
  store: LiveState;
  getProjection: ReturnType<typeof useLiveLogic>['getProjection'];
  onReorder: Reorder | undefined;
  app: AppNodeActions | undefined;
  onActivate: ((nodeId: string, copy?: ViewCopy) => Promise<void> | void) | undefined;
  errors: Readonly<Record<string, string>> | undefined;
  onSubmit: ((nodeId: string, values: Record<string, HumanInputValue>) => Promise<void> | void) | undefined;
}) {
  const [disclosures, setDisclosures] = useState<{
    phase: string;
    values: Record<string, boolean>;
  }>({ phase, values: {} });
  // `until` is the state version that holds the value: from there the view's own value shows.
  const [typed, setTyped] = useState<Record<string, { value: HumanInputValue; until?: number }>>({});
  const unsent = useRef(new Map<string, { value: HumanInputValue; timer: ReturnType<typeof setTimeout> }>());
  const sendRef = useRef(onChange);
  useEffect(() => {
    sendRef.current = onChange;
  });
  const sendChange = useCallback((id: string) => {
    const held = unsent.current.get(id);
    if (!held) return;
    clearTimeout(held.timer);
    unsent.current.delete(id);
    const value = held.value;
    void Promise.resolve(sendRef.current?.(id, value)).then((seq) => {
      if (typeof seq !== 'number') return;
      setTyped((typedNow) =>
        typedNow[id]?.value === value && !unsent.current.has(id)
          ? { ...typedNow, [id]: { value, until: seq } }
          : typedNow,
      );
    });
  }, []);
  useEffect(() => {
    const held = unsent.current;
    return () => {
      for (const id of [...held.keys()]) {
        const entry = held.get(id);
        if (entry) clearTimeout(entry.timer);
        held.delete(id);
        if (entry) void sendRef.current?.(id, entry.value);
      }
    };
  }, []);
  const keys = useMemo(() => nodeShortcuts(view.shortcuts ?? []), [view.shortcuts]);
  // A typed value shows until the view reaches the state version that holds it. The
  // engine answers each accepted `change` with a `set-value` patch at that version,
  // so from there the view's own value shows, and an app can clear its own input,
  // as a todo list does after Add. A secret input gets no such patch: the host
  // keeps no value of it, so its typed value stays.
  const shown = useMemo(() => {
    if (!Object.keys(typed).length) return NO_TYPED_VALUES;
    const secrets = new Set(
      liveInputNodes(nodes)
        .filter(isLiveSecretInput)
        .map((node) => node.id),
    );
    return Object.fromEntries(
      Object.entries(typed)
        .filter(
          ([id, entry]) =>
            entry.until === undefined || view.seq < entry.until || secrets.has(id),
        )
        .map(([id, entry]) => [id, entry.value]),
    ) as Record<string, HumanInputValue>;
  }, [typed, view.seq, nodes]);
  const presentation = useMemo<NodePresentation>(() => ({
    isSettled,
    entryFor: store.entryFor,
    onTab: (id, child) => store.tab(getProjection().entries.get(id), child),
    onLocalPress: (id) => { if (!isSettled) store.press(getProjection().entries.get(id)); },
    onReorder: isSettled ? undefined : onReorder,
    seq: view.seq,
    app,
    keys,
    onActivate: onActivate
      ? async (id) => {
          const entry = getProjection().entries.get(id);
          if (!isSettled) store.press(entry);
          if (entry?.node.type === 'button' && entry.node.is_local) return;
          // The owner reads every typed value before the press that follows it.
          for (const held of [...unsent.current.keys()]) sendChange(held);
          if (entry?.item) await onActivate(entry.templateId, entry.item.copy);
          else await onActivate(id);
        }
      : undefined,
    values: shown,
    errors,
    onChange: onChange
      ? (id, value) => {
          setTyped((held) => ({ ...held, [id]: { value } }));
          const held = unsent.current.get(id);
          if (held) clearTimeout(held.timer);
          unsent.current.set(id, {
            value,
            timer: setTimeout(() => sendChange(id), LIVE_CHANGE_DEBOUNCE_MS),
          });
        }
      : undefined,
    onCommit: sendChange,
    onSubmit: onSubmit
      ? async (id) => {
          const { nodes, entries } = getProjection();
          if (!isSettled) store.press(entries.get(id));
          for (const held of [...unsent.current.keys()]) sendChange(held);
          await onSubmit(id, liveSubmitValues(submitScope(nodes, id) ?? nodes, shown));
        }
      : undefined,
    expanded: disclosures.phase === phase ? disclosures.values : {},
    toggle: (id, value) =>
      setDisclosures((held) => ({
        phase,
        values: { ...(held.phase === phase ? held.values : {}), [id]: value },
      })),
  }), [store, getProjection, isSettled, onReorder, view.seq, app, keys, onActivate, shown, errors, onChange,
    sendChange, onSubmit, disclosures, phase]);
  return { presentation };
}

function RunTitle({ embedded, view, setOpened, summary, isCard, canInterrupt, stopButton }: {
  embedded: boolean;
  view: LiveViewModel;
  setOpened: React.Dispatch<React.SetStateAction<boolean>>;
  summary: string;
  isCard: boolean;
  canInterrupt: boolean;
  stopButton: React.JSX.Element;
}) {
  return (
    <>
      {embedded ? (
        <Button
          variant="execution"
          className="min-w-0 flex-1"
          aria-label={`Open run ${view.title}`}
          onClick={() => setOpened(true)}
        >
          {/* The band's own word never gives way: a squeezed row printed "R…" and spent the
              width on the name beside it. Furniture keeps its width; the PROSE truncates. */}
          <Text variant="band-label" className="shrink-0">RUN</Text>
          <span className="min-w-0 shrink truncate">{view.title}</span>
          {summary && (
            <span className="min-w-0 flex-1 truncate text-dialog-hint">{summary}</span>
          )}
        </Button>
      ) : (
        isCard && (
          <span className="min-w-0 flex-1">
            <span className="block face-app type-media-title emphasis-strong text-white [overflow-wrap:anywhere]">
              {view.title}
            </span>
            {view.description && (
              <span className="block face-app type-media-detail text-dialog-hint [overflow-wrap:anywhere]">
                <InlineMarkdown>{view.description}</InlineMarkdown>
              </span>
            )}
            {/* The stop follows the title and the description, never beside them. */}
            {canInterrupt && <span className="flex pt-(--layout-lg)">{stopButton}</span>}
          </span>
        )
      )}
    </>
  );
}

function useRunInterrupt({ isSettled, onInterrupt, embedded, inDialog, nodes, isInterrupting }: {
  isSettled: boolean;
  onInterrupt: ((note: string | null) => void) | undefined;
  embedded: boolean;
  inDialog: boolean;
  nodes: LiveNode[];
  isInterrupting: boolean;
}) {
  const [note, setNote] = useState<string | null>(null);
  const isArmed = note !== null;
  const noteText = note ?? '';
  // One armed stop, however it is sent: the comment travels trimmed, and an
  // empty line is no comment at all rather than an empty one.
  const sendStop = (send: (note: string | null) => void) => {
    setNote(null);
    send(noteText.trim() === '' ? null : noteText.trim());
  };
  const canInterrupt = !isSettled && Boolean(onInterrupt) && !isArmed;
  const isCard = !embedded && !inDialog;
  // In the dialog the band names the run, so the stop stands under the headline
  // (or a leading bar, user report) instead of on an empty header row above it.
  // Otherwise it leads the body on the left, not alone at the far edge.
  const headlineHoldsStop =
    inDialog &&
    canInterrupt &&
    (nodes[0]?.type === 'status' || nodes[0]?.type === 'progress');
  const stopButton = (
    <Button
      variant="outline"
      className="shrink-0"
      onClick={() => setNote('')}
      disabled={isInterrupting}
    >
      {isInterrupting ? 'Stopping...' : 'Interrupt'}
    </Button>
  );
  const stopInHeadline = headlineHoldsStop ? stopButton : undefined;
  return { setNote, isArmed, noteText, sendStop, canInterrupt, isCard, headlineHoldsStop, stopButton, stopInHeadline };
}

function RunBand({ band, headerNodes, load, onSelect, presentation }: {
  band: Element | null;
  headerNodes: LiveNode[];
  load: ((nodeId: string, from: number, limit: number, query?: string) => Promise<LiveLogPage>) | undefined;
  onSelect: ((nodeId: string, itemIds: string[]) => void) | undefined;
  presentation: NodePresentation;
}) {
  return (
    <>
      {band &&
        headerNodes.length > 0 &&
        createPortal(
          headerNodes.map((node) => (
            <div
              key={node.id}
              data-app-header={node.id}
              className={node.type === 'plaintext' ? 'app-header-input flex w-48 min-w-32 max-w-xs flex-1 items-center [&>*]:w-full' : 'app-header-control flex shrink-0 items-center whitespace-nowrap'}
            >
              <NodeCell node={node} load={load} onSelect={onSelect} presentation={presentation} compact />
            </div>
          )),
          band,
        )}
    </>
  );
}

function RunControls({
  inDialog, canInterrupt, headlineHoldsStop, embedded, view, setOpened, summary, isCard, stopButton,
  setNote, isInterrupting, isSettled, onInterrupt, isArmed, sendStop, noteText, error,
}: {
  inDialog: boolean;
  canInterrupt: boolean;
  headlineHoldsStop: boolean;
  embedded: boolean;
  view: LiveViewModel;
  setOpened: React.Dispatch<React.SetStateAction<boolean>>;
  summary: string;
  isCard: boolean;
  stopButton: React.JSX.Element;
  setNote: React.Dispatch<React.SetStateAction<string | null>>;
  isInterrupting: boolean;
  isSettled: boolean;
  onInterrupt: ((note: string | null) => void) | undefined;
  isArmed: boolean;
  sendStop: (send: (note: string | null) => void) => void;
  noteText: string;
  error: string | null | undefined;
}) {
  return (
    <>
      {(!inDialog || (canInterrupt && !headlineHoldsStop)) && (
      <RunHeader {...{
        embedded, inDialog, view, setOpened, summary, isCard, canInterrupt, stopButton, setNote,
        isInterrupting, isSettled, onInterrupt, isArmed,
      }} />
      )}
      {!isSettled && isArmed && onInterrupt && (
        <InterruptForm {...{ embedded, sendStop, onInterrupt, noteText, setNote, view, isInterrupting }} />
      )}
      {error && (
        <p
          className={`py-(--layout-sm) face-app type-media-detail text-err ${
            embedded ? '' : 'px-(--layout-live-inset)'
          }`}
        >
          {error}
        </p>
      )}
    </>
  );
}
