/**
 * The session navigator's feature vocabulary. These pieces belong to the session list,
 * not to the app-wide control vocabulary in `ui/button.tsx`.
 */
import {
  forwardRef,
  useLayoutEffect,
  useRef,
  useState,
  type ButtonHTMLAttributes,
  type InputHTMLAttributes,
  type MouseEvent,
  type MouseEventHandler,
  type ReactNode,
  type Ref,
} from 'react';

import { useClock } from '../lib/clock';
import { shortAge } from '../lib/fleet';
import type { PullPhase } from '../lib/pull-to-search';
import {
  ChevronIcon,
  CollapseAllIcon,
  ExpandAllIcon,
  LoadingIcon,
  NewSessionIcon,
  PlusIcon,
  SearchIcon,
  DropdownChevronIcon,
  FolderIcon,
  FolderPlusIcon,
} from './icons';
import { DropdownMenu } from '@/components/ui/dropdown-menu';
import { Button } from '@/components/ui/button';
import { overlayLayer } from '@/components/ui/layers';
import { cn } from '@/lib/utils';

// Put the focus ring around the full project title cell.
const PROJECT_DISCLOSURE_CLASS =
  'absolute inset-0 focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-white';

// The strip clips the tab, so put the focus outline inside its frame.
const MACHINE_TAB_CLASS =
  "relative inline-flex h-8 shrink-0 items-center gap-(--layout-compact) rounded-none px-(--layout-sm) first:pl-0 face-app type-navigation-caption transition-colors duration-150 after:absolute after:inset-x-0 after:-inset-y-1.5 after:content-[''] focus-visible:outline-2 focus-visible:-outline-offset-1 motion-reduce:transition-none mouse:h-7 mouse:after:content-none";

const HEADER_TYPE = 'type-navigation-title';

/**
 * Project headings stay taller than their groups and session rows.
 * A lower rule separates each sticky heading from the content below.
 */
const HEADER_BAND = 'project-row-height items-stretch z-10';

/**
 * The session list's pull gesture takes over the app bar with the action a release would take.
 * Its overlay frame clips the band at the safe-area edge: a touch at the top writes an inline
 * -100% translation before we know whether it is a pull or a normal scroll, which would
 * otherwise override the idle offset and expose a strip above the app bar.
 */
export function PullToSearchHint({ phase, ref }: { phase: PullPhase; ref?: Ref<HTMLDivElement> }) {
  const isShown = phase !== 'none';
  const isArmed = phase === 'armed';
  const { position } = overlayLayer();
  return (
    <div
      aria-hidden="true"
      className={`pointer-events-none ${position} inset-x-0 top-[env(safe-area-inset-top)] z-40 h-12 overflow-hidden`}
    >
      <div
        ref={ref}
        className={`flex h-full items-center justify-center gap-(--layout-gap) border-b border-edge-strong face-app type-navigation-caption transition-[translate] duration-150 motion-reduce:transition-none ${
          isShown ? 'translate-y-0' : '-translate-y-full'
        } ${isArmed ? 'bg-accent-surface text-accent-ink' : 'bg-level-project text-dialog-hint'}`}
      >
        <SearchIcon
          className={`size-3.5 shrink-0 transition-transform duration-150 motion-reduce:transition-none ${
            isArmed ? 'scale-125' : 'scale-100'
          }`}
        />
        {isArmed ? 'Release to search' : 'Pull to search'}
      </div>
    </div>
  );
}

/**
 * THE INNER EDGE OF A PRESSABLE ROW, and the other half of `LIST_EDGE`.
 *
 * A row's pressable half is a HOVER SLAB: it fills the row from the leading edge up to
 * the trailing control cluster, and it PAINTS. Measured on a 390px iPhone, the session
 * row's own facts — the status badge, the timestamp — ended at 340 and the slab ended
 * at 340 too, so on hover the ink sat exactly on the boundary of its own highlight.
 * A slab needs the same air inside its trailing edge that `LIST_EDGE` gives its
 * leading one; the gap BETWEEN the slab and the cluster stays `LIST_TRAIL`'s business.
 */
export const LIST_EDGE_END = 'pr-(--layout-gutter)';

/**
 * A row's disclosure sits just inside its separate menu cell. A small end inset
 * pulls the disclosure right and gives the pressable slab (including its status and
 * timestamp) that width, without moving the menu or shrinking either hit target.
 * Touch has no menu cell, so there the disclosure ends on the shared edge.
 */
const LIST_TRAIL = 'flex shrink-0 items-stretch gap-(--layout-gap) self-stretch pr-(--layout-fixed-7) mouse:gap-(--layout-control) mouse:pr-(--layout-hairline)';

export const ICON_END = LIST_EDGE_END;

// A right-click opens the same menu. Keep the trigger for touch and keyboard focus.
export const CONTEXT_TRIGGER = 'mouse:not-focus-visible:sr-only mouse:not-focus-visible:pointer-events-none';

/** Header menus sit centered in the band, with the glyph on the shared edge. */
export const HEADER_TRAIL = `flex shrink-0 items-center gap-(--layout-gap) self-stretch mouse:gap-(--layout-control) ${ICON_END}`;

/** Machine and project headers align their identity and disclosure marks. */
export const LIST_MARK = 'grid size-(--layout-icon) shrink-0 place-items-center';

/** A mark a pointer sees only while it is over its header (`group/header`), or focused in it. */
export const HOVER_MARK =
  'mouse:opacity-0 mouse:group-hover/header:opacity-100 mouse:group-focus-within/header:opacity-100';

/** Keep compact project and group counts on one line beside the name. */
export const HEADER_COUNTS =
  'flex shrink-0 items-center justify-end gap-(--layout-xs) whitespace-nowrap face-app type-navigation-badge text-dialog-hint mouse:gap-(--layout-gap)';

/**
 * One heading, standing in the band that carries the boundary (`HEADER_BAND`).
 *
 * Its border remains the same in every fold state. In light mode, the chevron alone
 * shows which projects are open; other themes also tint an expanded header. Every
 * session is in a project, so the list has ONE kind of section.
 *
 * A SECTION'S OWN CONTROLS OWN ITS TRAILING EDGE, AND A PAGER IS NOT ONE OF THEM.
 * Reported over the project header while the pager stood on that edge: a paged project
 * put its plus and its menu in the middle of the band while an unpaged one kept them
 * flush right, so the same two buttons sat at two distances from the same screen edge.
 * The steps stand over the SET they move instead — the bands over a project's groups,
 * the page over its sessions (`SetHeader`) — which leaves this band one shape, and the
 * row menu last on it, paged or not.
 */
export function SectionHeader({
  children,
  isSelected = false,
  onContextMenu,
}: {
  children: ReactNode;
  isExpanded?: boolean;
  /** The project is in a Shift or Command selection. The band stays opaque, because it is sticky. */
  isSelected?: boolean;
  /** A pointer's secondary click opens the band's own menu, the same one as its `⋯`. */
  onContextMenu?: MouseEventHandler<HTMLElement>;
}) {
  const headerRef = useRef<HTMLElement>(null);
  useLayoutEffect(() => {
    const header = headerRef.current;
    const project = header?.closest<HTMLElement>('[data-project-root]');
    if (!header || !project) return;
    // Keep sticky set headings below the project's measured height.
    const measure = () => project.style.setProperty('--project-header-height', `${header.offsetHeight}px`);
    measure();
    const observer = new ResizeObserver(measure);
    observer.observe(header);
    return () => {
      observer.disconnect();
      project.style.removeProperty('--project-header-height');
    };
  }, []);
  return (
    <header
      ref={headerRef}
      className={`${HEADER_BAND} group/header sticky top-0 flex ${
        isSelected
          ? 'bg-[color-mix(in_srgb,var(--color-accent)_15%,var(--color-project-header))] [--hover:color-mix(in_srgb,var(--color-accent)_20%,var(--color-project-header))]'
          : 'bg-panel [--hover:color-mix(in_srgb,var(--fg)_5%,var(--color-panel))]'
      } mouse:focus-within:bg-hover mouse:has-[[aria-haspopup=dialog][aria-expanded=true]]:bg-hover`}
      onContextMenu={onContextMenu}
    >
      {children}
    </header>
  );
}

/**
 * Separate machines more strongly than projects. Project groups use a compact gap
 * and a heading rule; machines retain their larger, unpainted break.
 */
export function MachineGap() {
  return <div aria-hidden="true" className="h-8" />;
}

/**
 * The bare field underneath every name edited directly on a navigator face.
 *
 * It removes only browser furniture. The caller supplies the name's existing type face,
 * while `fit` says whether sibling ink must stay beside a word-sized field or the title owns
 * the whole track. This became shared when session titles joined header names: two hand-stripped
 * inputs would be two subtly different definitions of direct editing.
 */
export const EditableNameField = forwardRef<
  HTMLInputElement,
  Omit<InputHTMLAttributes<HTMLInputElement>, 'className'> & {
    face: string;
    fit?: 'content' | 'track';
  }
>(function EditableNameField({ face, fit = 'content', ...props }, ref) {
  return (
    <input
      ref={ref}
      className={`${face} appearance-none border-0 bg-transparent p-0 focus:outline-none ${
        fit === 'track' ? 'min-w-0 w-full' : ''
      }`}
      {...props}
    />
  );
});

/**
 * A name that edits IN PLACE, and does not move when it does.
 *
 * The resting name and the field it becomes are the same box: the same class list,
 * and a field stripped of the browser defaults the FACE does not speak (`border-0`, no
 * ring, no native appearance) — paper and padding belong to the face, or a name that is
 * a coloured tag loses its colour the moment a caret arrives — sized by `size` in
 * CHARACTERS — the header is a mono
 * face, so one character is one column and the field is exactly as wide as the word it
 * replaced. Anything width-guessing (a `w-full` field, a measured span) shifts the
 * qualifier beside it the moment the caret arrives, which is the jump this exists to
 * refuse.
 *
 * Enter commits, Escape restores, and leaving commits too — a phone keyboard is
 * dismissed far more often than Enter is pressed.
 */
export function EditableName({
  value,
  label,
  face,
  onCommit,
}: {
  value: string;
  label: string;
  /**
   * The TYPE the name is set in — required, and spelled `face` rather than
   * `className` because it is not a call site positioning a control: this field
   * has to read as the heading it replaces, in the heading's own ink, or the
   * screen changes shape the moment a caret arrives.
   */
  face: string;
  onCommit: (name: string) => void;
}) {
  const [draft, setDraft] = useState<string | null>(null);
  if (draft === null)
    return (
      <Button
        variant="plain"
        nativeClick
        // The title keeps its text style when it becomes an input.
        type="button"
        aria-label={label}
        title={label}
        onClick={() => setDraft(value)}
        className={cn('text-left mouse:hover:text-accent-ink focus-visible:outline-none focus-visible:underline', face)}
      >
        {value}
      </Button>
    );
  const commit = () => {
    setDraft(null);
    if (draft.trim() !== value) onCommit(draft.trim());
  };
  return (
    <EditableNameField
      autoFocus
      aria-label={label}
      value={draft}
      size={Math.max(draft.length, 1)}
      onChange={(event) => setDraft(event.target.value)}
      onBlur={commit}
      onKeyDown={(event) => {
        if (event.key === 'Enter') commit();
        if (event.key === 'Escape') {
          event.preventDefault();
          setDraft(null);
        }
      }}
      face={face}
    />
  );
}

/**
 * The leading half of a header that only NAMES its section: an optional mark, then the
 * name, and under the name whatever qualifies it. It takes the width the trailing
 * cluster leaves and no more, and it spends that width on one thing at a time.
 */
export function HeaderTitle({
  mark,
  name,
  qualifier,
  qualifierTitle,
  onRename,
  renameLabel,
}: {
  mark?: ReactNode;
  name: ReactNode;
  /**
   * Makes the NAME itself the rename control: press it, type, Enter saves and
   * Escape puts it back. A machine's name is the one thing on this band a human
   * owns, and sending them into a settings screen to change a word is a trip.
   */
  onRename?: (name: string) => void;
  /** What the pressable name is called to a screen reader. */
  renameLabel?: string;
  /**
   * What the name alone cannot settle — the path behind a project's folder name,
   * the address behind a machine's label. It rides UNDER the name, never beside it.
   *
   * Beside the name it was the half that lost: the header's trailing cluster takes
   * its width first, so a qualifier shared what was left of ONE line with the name
   * and truncated mid-token — `~/vis/apps/vis-c…` on a 390px phone, and the name
   * itself capped at 60% of that remainder to make room. The two say different
   * things, so they are two lines: the name reads first, the path reads whole
   * under it, and neither is rationed against the other. Rendered nothing when a
   * machine has no label of its own, because then the address IS the name and
   * printing it twice is not a hierarchy.
   */
  qualifier?: ReactNode;
  qualifierTitle?: string;
}) {
  return (
    // The glyph centres against the STACK (`items-center`), which is the whole block
    // it marks — a fold owns both lines of the name it folds. Baseline-aligning the
    // mark alongside them drops a 10px block below the ink it belongs to.
    <span className="flex min-w-0 flex-1 items-center gap-(--layout-gap) overflow-hidden pl-(--layout-gutter)">
      {/* The column is RESERVED, marked or not: the machine header wears a hue
          block here and the project header below it wears nothing, and a column
          that only exists when it is filled put the machine's name at x=36 and
          the project's at x=14 on a 390px iPhone — the deeper row starting
          further left, which is hierarchy read backwards. */}
      <span className={LIST_MARK}>{mark}</span>
      {/* The column takes exactly what the trailing cluster leaves. `items-start` keeps
          each line as wide as its own ink and no wider, while `max-w-[100%]` caps that
          ink at the column so both lines truncate before the controls. */}
      <span className="flex min-w-0 flex-1 flex-col items-start overflow-hidden">
        {onRename ? (
          <EditableName
            face={`max-w-[100%] min-w-0 truncate bg-transparent p-0 emphasis-strong text-white ${HEADER_TYPE}`}
            label={renameLabel ?? 'Rename'}
            value={typeof name === 'string' ? name : ''}
            onCommit={onRename}
          />
        ) : (
          <span className={`max-w-[100%] min-w-0 truncate emphasis-strong text-white ${HEADER_TYPE}`}>
            {name}
          </span>
        )}
        {qualifier && (
          <span
            className="max-w-[100%] min-w-0 truncate face-app type-compact-control text-dialog-hint"
            title={qualifierTitle}
          >
            {qualifier}
          </span>
        )}
      </span>
    </span>
  );
}

/** Keep the project name left and its counts right. The name is the whole title: never a path. */
export function ProjectCrumb({
  name,
  counts,
  disclosure,
}: {
  name: string;
  counts?: ReactNode;
  /** The fold to expose, or null when this project has no session list. */
  disclosure: {
    isOpen: boolean;
    /** Takes the click, so a Shift or Command click can select the project instead. */
    onToggle: (event: MouseEvent<HTMLButtonElement>) => void;
    /** What the fold is called to a screen reader: `Collapse vis`. */
    label: string;
  } | null;
}) {
  return (
    <span className="relative flex min-w-0 flex-1 items-center py-(--layout-xs) pl-(--layout-gutter) pr-(--layout-xs)">
      {disclosure && (
        <Button
          variant="plain"
          nativeClick
          className={PROJECT_DISCLOSURE_CLASS}
          type="button"
          aria-expanded={disclosure.isOpen}
          aria-label={disclosure.label}
          onClick={disclosure.onToggle}
        />
      )}
      <span aria-hidden className={`pointer-events-none mr-(--layout-gap) ${LIST_MARK} [&_svg]:size-3.5`}>
        <FolderIcon open={disclosure?.isOpen ?? false} />
      </span>
      <span className="pointer-events-none relative mr-auto min-w-0 max-w-[var(--project-title-width)] flex-1 truncate type-navigation-detail emphasis-heading text-white" title={name}>
        {name}
      </span>
      {counts && (
        <span className={`pointer-events-none relative ml-(--layout-sm) ${HEADER_COUNTS}`}>
          {counts}
        </span>
      )}
    </span>
  );
}

/**
 * Compact navigation over ONE set — a project's sessions, or its wall of bands:
 * previous, current / total, next.
 * Edit the current number to jump; Enter or blur commits, Escape restores it.
 * Under a pointer the whole cluster steps onto the band's 24px rhythm and its
 * metadata type, so it reads as header chrome; touch keeps its 44px targets.
 * The counter reserves its final width and centers its ink so neither arrow moves.
 * Disabled navigation keeps its place and its width, so a set that cannot move right
 * now does not move its steps.
 */
export function Pager({
  page,
  pageCount,
  onPage,
  label,
  disabled = false,
}: {
  /** 1-based, so it reads the way it is printed. */
  page: number;
  pageCount: number;
  onPage: (page: number) => void;
  /** What is being paged, for the screen reader: "vis sessions". */
  label: string;
  disabled?: boolean;
}) {
  const [draft, setDraft] = useState<string | null>(null);
  const cancelled = useRef(false);
  if (disabled && draft !== null) setDraft(null);
  if (pageCount <= 1) return null;
  const step = (target: number, isBack: boolean) => (
    <Button
      variant="ghost"
      size="icon-band"
      aria-label={isBack ? 'Previous page' : 'Next page'}
      onClick={() => onPage(target)}
      disabled={disabled || target < 1 || target > pageCount}
    >
      <ChevronIcon back={isBack} className="mx-auto size-3.5" />
    </Button>
  );
  return (
    <nav
      aria-label={`Pages of ${label}`}
      aria-disabled={disabled || undefined}
      className="flex shrink-0 items-center justify-end gap-(--layout-gap) whitespace-nowrap mouse:gap-(--layout-xs)"
    >
      <span aria-live="polite" className="sr-only">
        Page {page} of {pageCount}
      </span>
      {step(page - 1, true)}
      <label
        className={`group grid min-h-11 min-w-11 items-center face-app type-compact-control figures-table mouse:min-h-6 mouse:min-w-6 ${disabled ? 'cursor-not-allowed text-muted' : 'cursor-text text-white'}`}
      >
        <span aria-hidden="true" className="invisible col-start-1 row-start-1">
          {pageCount}/{pageCount}
        </span>
        <span className="col-start-1 row-start-1 flex min-w-0 items-center justify-center">
          <span className="relative">
            <span aria-hidden="true" className="invisible">
              {(draft ?? String(page)).slice(0, String(pageCount).length) || '0'}
            </span>
            <EditableNameField
              aria-label="Current page"
              aria-description={`Enter a page from 1 to ${pageCount}`}
              inputMode="numeric"
              enterKeyHint="go"
              autoComplete="off"
              spellCheck={false}
              fit="track"
              disabled={disabled}
              value={draft ?? String(page)}
              onFocus={(event) => event.currentTarget.select()}
              onClick={(event) => event.currentTarget.select()}
              onChange={(event) => setDraft(event.currentTarget.value)}
              onBlur={(event) => {
                const value = event.currentTarget.value.trim();
                setDraft(null);
                if (disabled || cancelled.current) {
                  cancelled.current = false;
                  return;
                }
                if (!/^\d+$/.test(value)) return;
                const target = Math.min(pageCount, Math.max(1, Number(value)));
                if (target !== page) onPage(target);
              }}
              onKeyDown={(event) => {
                if (event.nativeEvent.isComposing) return;
                if (event.key === 'Enter' || event.key === 'Escape') {
                  event.preventDefault();
                  event.stopPropagation();
                  cancelled.current = event.key === 'Escape';
                  event.currentTarget.blur();
                }
              }}
              face="absolute inset-0 text-center focus:underline focus:underline-offset-2 disabled:cursor-not-allowed mouse:group-hover:enabled:not-focus:text-accent-ink"
            />
          </span>
          <span aria-hidden="true">/{pageCount}</span>
        </span>
      </label>
      {step(page + 1, false)}
    </nav>
  );
}

/**
 * The trailing half of a row: what it REPORTS, then what it OFFERS.
 *
 * It owns the right edge of every row in the list — headers and session rows alike —
 * which is why no row pads that side itself. A machine header padded its own right
 * edge while the project header one row below it ended flush, so the two `⋯` that were
 * finally the same button still sat at two different distances from the same screen
 * edge; the session rows below them then ran their disclosure flush to the screen, a
 * third distance. One component decides all of it now, on every header and every row:
 * the cluster keeps the trailing edge even where a pager stands, and the pager takes
 * the cell just inside it.
 *
 * A row stretches its trailing target through its height. A header instead centres its
 * compact controls through the full band, so neither is pinned to the title's first line.
 */
export function HeaderActions({
  children,
  align = 'stretch',
}: {
  children: ReactNode;
  align?: 'center' | 'stretch';
}) {
  return <span className={align === 'center' ? HEADER_TRAIL : LIST_TRAIL}>{children}</span>;
}

/**
 * "There is more inside this row", and there is only one of it.
 *
 * Quiet ink and an explicit expanded state keep it readable without hover.
 */
export const RowDisclosure = forwardRef<
  HTMLButtonElement,
  Omit<ButtonHTMLAttributes<HTMLButtonElement>, 'children'> & {
    /** It carries no word, so it names its row: `Show details for <session>`. */
    label: string;
    isOpen: boolean;
  }
>(function RowDisclosure({ label, isOpen, className = '', ...props }, ref) {
  return (
    <Button
      size="icon"
      ref={ref}
      aria-label={label}
      variant="ghost"
      aria-expanded={isOpen}
      className={className}
      {...props}
    >
      <ChevronIcon open={isOpen} className="size-3.5" />
    </Button>
  );
});

/**
 * The count beside a set or group label. Group bands use the small, muted voice; set
 * headings use a larger foreground voice to remain legible on their tinted or neutral
 * surface. `HeaderTally` has no step or weight of its own.
 *
 * IT OPENS WITH THE DOT THAT JOINS THE COUNT TO ITS LABEL, the same joint a project header
 * already sets between its total and the states beside it. Reported from a screenshot of the
 * list: that header read `1679 Sessions · 1 live` while the bands under it ran `GROUPS 2
 * Groups` together, so the count stood as a second label instead of answering the first.
 */
export function HeaderMeta({
  children,
  variant = 'band',
}: {
  children: ReactNode;
  variant?: 'band' | 'set';
}) {
  return (
    <span
      className={`flex items-center gap-(--layout-gap) face-app emphasis-strong ${variant === 'set' ? 'type-navigation-caption text-white' : 'type-navigation-badge text-dialog-hint'}`}
    >
      {/* Hidden from a reader who HEARS the line: the dot is punctuation between two runs of
          text, and "Groups dot 2 groups" is not what the eye is being told. */}
      <span aria-hidden>·</span>
      {children}
    </span>
  );
}

/**
 * A header's own count, standing beside the word over the set it counts (`SetHeader`'s
 * label) — `GROUPS · 2 Groups`. THE LABEL SHOUTS AND THE COUNT ANSWERS: the label names the
 * set and is set in small caps, while the count is a phrase about that set, so it is set in
 * title case and reads as words rather than as a second label beside the first.
 *
 * IT CARRIES NEITHER STEP NOR WEIGHT OF ITS OWN: the header line sets both. In a group
 * band that line is the small `HeaderMeta`; a named set has a larger label and count. In
 * a project header it is `ProjectCrumb`'s counts, shared with the states and an
 * arrival so the whole line stays on the total's baseline.
 *
 * A count is a NUMBER AND ITS NOUN, on every screen. A bare `725` over a list of
 * rows says nothing about what was counted, and the phone is exactly where the
 * reader has the least context to supply it from — so the noun is never dropped to
 * win back width. What gives way instead is the project's own name, which
 * truncates with its full name on its `title` — or, where a caller's own row is
 * fuller than its column, the whole count: `className` positions this span, so a
 * header may let the total ellipsise and keep an arrival beside it whole.
 */
export function HeaderTally({
  count,
  unit,
  className = '',
}: {
  count: number;
  unit: string;
  className?: string;
}) {
  const noun = count === 1 ? unit : `${unit}s`;
  return (
    <span className={`whitespace-nowrap face-app spacing-group capitalize ${className}`}>
      {count} {noun}
    </span>
  );
}

/** Use the same status colors in session rows, group headers, and project headers. */
export function sessionStatusTone(status: string): string {
  switch (status.trim().split(/\s+/, 1)[0]?.toUpperCase()) {
    // One hue per state: a row says its status with a dot alone, so no two may look alike.
    case 'HITL': return 'text-status-input';
    case 'LIVE': return 'text-ok';
    case 'STOPPED': return 'text-err';
    case 'NEW': return 'text-status-new';
    case 'DIRTY': return 'text-status-draft';
    case 'ARCHIVED': return 'text-muted';
    default: return 'text-dialog-hint';
  }
}

/**
 * Count sessions with each status. A session waiting for input does not also count as LIVE,
 * and a stopped session does not also count as NEW: `live` holds `awaiting` and `unread`
 * holds `stopped`, as the gateway counts them.
 */
export function ProjectStatusCounts({
  live,
  awaiting = 0,
  stopped = 0,
  unread = 0,
  isAfterTotal = false,
  renderLive,
}: {
  live: number;
  awaiting?: number;
  stopped?: number;
  unread?: number;
  isAfterTotal?: boolean;
  renderLive?: (label: ReactNode) => ReactNode;
}) {
  const running = Math.max(0, live - awaiting);
  const statuses = [
    { label: 'HITL', count: awaiting },
    { label: 'LIVE', count: running },
    { label: 'STOPPED', count: stopped },
    { label: 'NEW', count: Math.max(0, unread - stopped) },
  ].filter((status) => status.count > 0);

  return statuses.map((status, index) => {
    const label = (
      <span className={`emphasis-strong ${sessionStatusTone(status.label)}`}>
        {status.count} {status.label}
      </span>
    );
    return (
      <span key={status.label} className="inline-flex items-center gap-(--layout-xs) whitespace-nowrap mouse:gap-(--layout-gap)">
        {(index > 0 || isAfterTotal) && (
          <span aria-hidden="true">·</span>
        )}
        {status.label === 'LIVE' && renderLive ? renderLive(label) : label}
      </span>
    );
  });
}

/**
 * A flat tab strip of machine identities, one tab for each machine. Overflow scrolls.
 * It has no track or fill: a frame inside a tinted track read as a shadow.
 */
export function MachineSwitcher({ children }: { children: ReactNode }) {
  return (
    // The strip scrolls, so it clips: its own 6px of room keeps the 44px hit area inside.
    <div className="-my-(--layout-compact) flex min-w-0 shrink items-center gap-(--layout-compact) overflow-x-auto py-(--layout-compact)">
      {children}
    </div>
  );
}

/** How often a machine tab moves its age on, so "now" turns into "1 min" by itself. */
const MACHINE_AGE_TICK_MS = 30_000;

/**
 * The chosen machine has bold ink and a green mark; the others use muted ink and a grey mark.
 * Yellow means news only: a square counts the conversations with unread answers, full amber
 * on the chosen machine and pale on the others. The age of the newest activity is in the
 * tooltip and the description, not on the tab. A machine known down becomes a retry action
 * with no pressed state, count or age.
 */
export function MachineTab({
  isOn,
  unread = 0,
  lastActivityAt,
  isDown,
  note,
  isNoteError,
  label,
  title,
  onClick,
  children,
}: {
  isOn: boolean;
  /** Conversations on this machine with an answer nobody has read. */
  unread?: number;
  /** When this machine last moved (epoch ms), told in the tooltip; absent tells no time. */
  lastActivityAt?: number | null;
  /** Not answering: retry instead of selecting; an error-toned name replaces the removed mark. */
  isDown?: boolean;
  /**
   * What this machine is doing, beside its name: connecting, reconnecting after a press,
   * or the failure that press came back with. It is the ONLY place a touch device can
   * read that — `title` is a pointer affordance and does not exist under a finger.
   */
  note?: string | null;
  /** That word is a FAILURE: error ink, because a quiet failure reads as chrome. */
  isNoteError?: boolean;
  /** The verb's accessible name, when the press is no longer "show me this machine". */
  label?: string;
  title?: string;
  onClick: () => void;
  children: ReactNode;
}) {
  const hasUnread = !isDown && unread > 0;
  const isAgeShown = !isDown && !note && lastActivityAt != null;
  const now = useClock(isAgeShown, MACHINE_AGE_TICK_MS);
  const age = isAgeShown && lastActivityAt != null ? shortAge(lastActivityAt, now) : null;
  const ageSentence = age ? (age === 'now' ? 'Active now' : `Last activity ${age} ago`) : undefined;
  return (
    <Button
      variant="plain"
      nativeClick
      // Keep the frame width when the tab gains a fill. Use error ink for the reconnect action and its outline.
      className={cn(
        MACHINE_TAB_CLASS,
        // The status mark is a pseudo-element, so the name stays the tab's first child.
        "before:size-1.5 before:shrink-0 before:content-['']",
        isDown
          ? 'before:bg-err text-err-ink focus-visible:outline-err-ink'
          : isOn
            ? 'before:bg-ok emphasis-strong text-white focus-visible:outline-white'
            : 'before:bg-machine-tab-mark emphasis-label text-muted hover:bg-machine-tab-hover hover:text-white focus-visible:outline-white',
      )}
      type="button"
      aria-pressed={isDown ? undefined : isOn}
      aria-label={label}
      title={title ?? ageSentence}
      // The age is a description, so the tab keeps its name while the clock moves.
      aria-description={ageSentence}
      // The tile answers its own press, so it is the live region: `Reconnecting…`
      // and what came back are read out where the finger already is.
      aria-live={isDown ? 'polite' : undefined}
      onClick={onClick}
    >
      {children}
      {hasUnread && (
        <span
          aria-hidden="true"
          className={cn(
            'inline-flex h-4 min-w-4 items-center justify-center px-(--layout-xs) type-navigation-caption',
            isOn ? 'bg-accent emphasis-strong text-accent-foreground' : 'bg-machine-tab-news emphasis-heading text-white',
          )}
        >
          {unread}
        </span>
      )}
      {hasUnread && <span className="sr-only">{unread} unread</span>}
      {note && <span className={isNoteError ? 'text-err' : 'opacity-80'}>{note}</span>}
    </Button>
  );
}

/**
 * The verb of one project: start a session in it.
 *
 * Repeated project actions use neutral ink without a border or a circular fill.
 * The compact 32px layout box keeps a 44px touch target through `IconButton`.
 * `where` stays in the tooltip and `machine` in the accessible name, unless the
 * button belongs to a `group`: a band's plus is named for the band it starts in, so the
 * plus on the loose set's own header stays a different control. Creation replaces the
 * plus with a spinner without changing the header's width.
 *
 * It shares the list's trailing rail: before the menu on a group's band, or at the
 * right edge of the Sessions strip after its page controls. The layout box stays the
 * same in both places.
 */
export function NewSessionButton({
  machine,
  where,
  group,
  disabled,
  isBusy = false,
  onPress,
}: {
  machine: string;
  where?: string | null;
  /** The session group this plus starts INSIDE, when it stands on a group's band. */
  group?: string;
  disabled?: boolean;
  isBusy?: boolean;
  onPress: (anchor: HTMLElement) => void;
}) {
  const label = group ? `New session in ${group}` : `New session on ${machine}`;
  const title = group
    ? `${label}, on ${machine}`
    : where
      ? `New session on ${machine}, in ${where}`
      : label;
  return (
    <Button
      size="icon"
      variant="outline"
      disabled={disabled || isBusy}
      aria-busy={isBusy || undefined}
      aria-live="polite"
      aria-label={label}
      title={title}
      onClick={(event) => onPress(event.currentTarget)}
    >
      {isBusy ? <LoadingIcon className="size-4" /> : <PlusIcon className="size-4" />}
    </Button>
  );
}

/**
 * ADD A PROJECT to one machine, from the strip that names that machine.
 *
 * It opens that machine's folder browser (`ProjectFolderSheet`) straight away. There is
 * no inventory behind it: each project's own menu renames it, moves it to another
 * folder or deletes it, so the list itself is the inventory.
 *
 * It names the machine for assistive technology and anchors the
 * sheet without changing the measured box on press.
 */
export function MachineProjectsButton({
  machine,
  onPress,
}: {
  machine: string;
  onPress: (anchor: HTMLElement) => void;
}) {
  const label = `New project on ${machine}`;
  const title = `New project on ${machine} — choose its folder`;
  return (
    <Button
      size="icon"
      variant="ghost"
      aria-label={label}
      title={title}
      onClick={(event) => onPress(event.currentTarget)}
    >
      <FolderPlusIcon className="size-3.5" />
    </Button>
  );
}

/**
 * START A SESSION, the first row of the list, as in every chat sidebar. A thumb finds
 * it without opening a menu. It starts in the project that moved last.
 */
export function NewSessionRow({
  where,
  isBusy = false,
  disabled = false,
  onPress,
}: {
  /** The project it starts in, said in its tooltip. */
  where: string | null;
  isBusy?: boolean;
  disabled?: boolean;
  onPress: () => void;
}) {
  return (
    <Button
      variant="plain"
      nativeClick
      type="button"
      disabled={disabled || isBusy}
      aria-busy={isBusy || undefined}
      title={where ? `New session in ${where}` : 'New session'}
      onClick={onPress}
      className="flex min-h-11 w-full items-center gap-(--layout-gap) bg-panel px-(--layout-gutter) text-left type-navigation-copy emphasis-label text-white active:bg-hover disabled:opacity-60 mouse:min-h-8 mouse:hover:bg-hover"
    >
      <span className={LIST_MARK}>
        {isBusy ? <LoadingIcon className="size-3.5" /> : <NewSessionIcon className="size-3.5" />}
      </span>
      New session
    </Button>
  );
}

/**
 * THE ONE SEARCH, at the top of the list beside New session. It opens the search
 * dialog, which lists the open session's hits first.
 */
export function SearchRow({ onPress }: { onPress: (() => void) | null }) {
  return (
    <Button
      variant="plain"
      nativeClick
      type="button"
      disabled={!onPress}
      aria-label="Search sessions"
      aria-keyshortcuts="/"
      title="Search sessions"
      onClick={() => onPress?.()}
      className="flex min-h-10 w-full items-center gap-(--layout-gap) bg-panel px-(--layout-gutter) text-left type-navigation-copy emphasis-label text-white active:bg-hover pointer-fine:min-h-7 pointer-fine:hover:bg-hover"
    >
      <span className={LIST_MARK}>
        <SearchIcon className="size-3.5" />
      </span>
      Search
    </Button>
  );
}

/**
 * The caption over every project, with the list's own verbs beside it: its view options
 * and the plus that adds a project. The plus lives here, over the list it adds to.
 */
export function ProjectsHeader({
  onFoldAll,
  children,
}: {
  /** Fold or open every project on the list. */
  onFoldAll: (open: boolean) => void;
  /** The add-project button, when a machine can take one. */
  children?: ReactNode;
}) {
  return (
    <div
      role="group"
      aria-label="Projects"
      className="flex min-h-10 shrink-0 items-center gap-(--layout-xs) bg-panel pl-(--layout-sm) mouse:min-h-8"
    >
      <span className="flex min-w-0 flex-1 items-center">
        <DropdownMenu
          label="Project list options"
          variant="band"
          align="start"
          className="gap-(--layout-xs) face-app type-navigation-section emphasis-label text-dialog-hint"
          icon={<span className="flex items-center gap-(--layout-xs)">Projects<DropdownChevronIcon className="size-3" /></span>}
          items={[
            { id: 'collapse', label: 'Collapse all projects', icon: <CollapseAllIcon className="size-3.5" /> },
            { id: 'expand', label: 'Expand all projects', icon: <ExpandAllIcon className="size-3.5" /> },
          ]}
          onSelect={(id) => onFoldAll(id === 'expand')}
        />
      </span>
      <span className="flex shrink-0 items-center pr-(--layout-gutter)">
        {children}
      </span>
    </div>
  );
}
