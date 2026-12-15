import { useCallback, useEffect, useRef, useState } from 'react';
import { GOAL_STATUSES } from '../lib/gateway-vocabulary.generated';
import type { SessionGoal } from '../lib/types';
import { SwipeTitle } from './SwipeTitle';
import { PathStep, type AgentPath } from './AgentCrumb';
import { menuPosition, type AnchorBox, type MenuPosition } from '../lib/anchored-menu';
import { useDeskRail } from '../lib/fit-rows';
import { useClock } from '../lib/clock';
import { appStateWord, canOpenApp } from '../lib/app-view';
import { isIosNativeApp } from '../lib/host';
import { markSessionId } from '../lib/session-id';
import { DropdownMenu, DropdownMenuContent, DropdownMenuItem } from '@/components/ui/dropdown-menu';
import { MENU_WIDTH } from '@/components/ui/menu-sizes';
import {
  AlertIcon,
  AppIcon,
  CheckIcon,
  ChevronIcon,
  ClipIcon,
  CopyIcon,
  DotsIcon,
  DownloadIcon,
  LivePanelIcon,
  LogIcon,
  SearchIcon,
  SettingsIcon,
} from './icons';
import { Button, SidebarToggle } from '@/components/ui/button';
import { BAND_EDGE_CLASS } from '@/components/ui/classes';

// Hover on the chevron or path underlines the parent path.
const PARENT_PATH_CLASS =
  'block max-w-full truncate rounded-none text-left group-has-[[data-parent-link]:hover]/parent:underline focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-accent';

const GOAL_STATUS = Object.fromEntries(GOAL_STATUSES.map(({ status, title }) => [status, title]));


/** Active wall time includes tools; inactive goals keep their persisted duration. */
function GoalTime({ goal }: { goal: SessionGoal }) {
  const now = useClock(goal.status === 'active');
  const elapsed =
    goal.time_used_ms + (goal.status === 'active' ? Math.max(0, now - goal.updated_at) : 0);
  const seconds = Math.floor(elapsed / 1_000);
  const hours = Math.floor(seconds / 3_600);
  const minutes = Math.floor(seconds / 60) % 60;
  const duration = `${hours ? `${hours}h ` : ''}${hours || minutes ? `${minutes}m ` : ''}${seconds % 60}s`;
  return duration;
}

/**
 * THE WAY BACK, and there is only one of it.
 *
 * On a phone a session stands ON its list, so it leaves by the leading half of its own
 * title band: the band's edge column carrying one chevron. A subagent session goes back to
 * its parent instead, by `ParentMark`, the same on a phone and a desk.
 */
function BackButton({ label, onClick }: { label: string; onClick: () => void }) {
  return (
    <Button variant="plain" nativeClick className={BAND_EDGE_CLASS} type="button" aria-label={label} onClick={onClick}>
      <ChevronIcon back className="size-4" aria-hidden />
    </Button>
  );
}

/**
 * The way to the parent of a subagent session: one large chevron beside both lines of the title.
 * The path in the title is the same control for keys and screen readers, so this mark is for the
 * pointer only. The mark and the path are one link to the eye: a hover on either one underlines
 * the path. Its right padding is the gap to the title, so a thumb gets the gap too.
 */
function ParentMark({ onClick }: { onClick: () => void }) {
  return (
    <Button
      variant="plain"
      nativeClick
      // The parent chevron includes the gap beside the title in its hit area.
      className="flex shrink-0 items-center self-stretch pl-[calc(0.75rem+env(safe-area-inset-left))] pr-2 text-white"
      type="button"
      tabIndex={-1}
      aria-hidden
      title="Open the parent session"
      data-parent-link
      onClick={onClick}
    >
      <ChevronIcon back className="size-6" />
    </Button>
  );
}

/**
 * The band at the top of the transcript column. The empty pane uses it too, so its rule
 * meets the list's rule when no session is open.
 */
export const PANE_BAR =
  'flex min-h-13 shrink-0 items-stretch border-b border-edge-strong bg-panel-2 box-content pt-[env(safe-area-inset-top)]';

export type SessionHeaderModel = Readonly<{
  title: string;
  /** The path of a subagent session from its leader. It replaces the title, like the TUI header. */
  agentPath?: AgentPath;
  sessionId: string;
  swipeKey?: string;
  connected: boolean;
  goal?: SessionGoal | null;
  artifacts: Readonly<{ count: number; hasHistory?: boolean; isOpen: boolean }>;
}>;

export type SessionHeaderCommands = Readonly<{
  back: () => void;
  toggleArtifacts: () => void;
  find?: { open: () => void; isOpen: boolean };
  /** Show the export formats under `anchor`. Absent for a session without turns. */
  exportSession?: (anchor: AnchorBox) => void;
  onMenuOpen?: () => void;
  promptAudit?: () => void;
  settings?: () => void;
  /** Open the session that started this subagent session. */
  openParent?: (sid: string) => void;
  /** Back to the session that opened this one. A subagent goes to its parent instead. */
  returnTo?: () => void;
}>;

/**
 * The row that lists what the session keeps in secret. It stands as its own component so
 * the menu around it stays a list of rows: the surface decides whether it offers the row
 * at all, and this one only knows the verb and the count.
 */
/**
 * The session's navigation and connection state. What this session IS — its id — and
 * what it has PRODUCED both stand behind one trailing kebab, so the band itself carries
 * only the sentence the screen is about. Behind it they are two rows, each a mark and
 * then a verb, in the same menu every row in the app hangs off the same mark.
 */
export function SessionHeader({
  model,
  commands,
  sidebar,
  panel,
  apps,
}: {
  model: SessionHeaderModel;
  commands: SessionHeaderCommands;
  /** The live view panel of this session, when the session has panel views. */
  panel?: { isOpen: boolean; onToggle: () => void };
  /** The apps of this session. The session menu has one row with the name of each app. */
  apps?: {
    items: readonly {
      id: string;
      title: string;
      icon?: import('../lib/view').AppIconName;
      is_closed?: boolean;
      is_archived?: boolean;
      /** A disconnected app shows its state and its row cannot open it. */
      is_disconnected?: boolean;
      /** The open of this disconnected app connects it again. */
      is_reconnectable?: boolean;
    }[];
    /** The app that is open now. A press on its row closes it. */
    openId: string | null;
    onPick: (id: string) => void;
    onClose: () => void;
    /** The app that ⌘/Ctrl+D toggles. */
    reviewId?: string;
    /** A count that changes when a command asks for the app rows. */
    asked?: number;
  };
  /**
   * The desk's list toggle, when the shell has a list beside this transcript to
   * put away: it stands on the band's leading edge, where the phone's arrow does.
   */
  sidebar?: { isShown: boolean; onToggle: () => void };
}) {
  // ON A DESK THE LIST IS BESIDE THIS HEADER, not behind it: there is nothing to go
  // back to, so the arrow goes. Its edge is not left bare, though — the toggle that
  // puts the list away, or brings it back, takes that leading column; only a desk
  // with no list to toggle lets the title claim the edge.
  const isDesk = useDeskRail();
  const nativeIos = isIosNativeApp();
  /** Where the session's own menu hangs, and `null` while it is closed. */
  const [menu, setMenu] = useState<MenuPosition | null>(null);
  const kebab = useRef<HTMLButtonElement>(null);
  // The session apps command opens this menu: the app rows are in it.
  const asked = apps?.asked ?? 0;
  const review = apps?.items.find((item) => item.id === apps.reviewId);
  const isReviewOpen = review !== undefined && review.id === apps?.openId;
  const answered = useRef(asked);
  useEffect(() => {
    if (answered.current === asked) return;
    answered.current = asked;
    if (kebab.current) setMenu(menuPosition(kebab.current.getBoundingClientRect(), MENU_WIDTH));
  }, [asked]);
  // WHAT THE CLIPBOARD ANSWERED, worn by the row that asked it. Copying is silent, so
  // the row leaves the menu standing and reports in its own mark for a moment; a verb
  // that closes the panel under the thumb that pressed it reports nothing at all.
  const [copy, setCopy] = useState<'copied' | 'failed' | null>(null);
  const copyReset = useRef<number | undefined>(undefined);
  useEffect(() => () => window.clearTimeout(copyReset.current), []);
  const closeMenu = useCallback(() => {
    window.clearTimeout(copyReset.current);
    setCopy(null);
    setMenu(null);
  }, []);
  // ESCAPE BELONGS TO THE OPEN MENU. The screen under this header reads Escape as
  // "cancel the running turn", so the key is caught before it reaches that listener
  // and spent on the panel the reader can actually see.
  useEffect(() => {
    if (!menu) return;
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      event.stopPropagation();
      closeMenu();
    };
    window.addEventListener('keydown', onKey, true);
    return () => window.removeEventListener('keydown', onKey, true);
  }, [menu, closeMenu]);
  // ONE DOOR, not a row of chips: the count the artifacts chip used to paint out loud
  // rides the trigger's own NAME, so a session that produced something still says so
  // to a reader who never sees the band.
  const produced = model.artifacts.count;
  const menuLabel = produced
    ? `Session actions, ${produced} artifact${produced === 1 ? '' : 's'}`
    : 'Session actions';
  // The first block of the id is what a reader recognises a session by, and it rides
  // the copy row's own line. The clipboard still gets the MARKED form: a bare uuid
  // pasted into a chat or an issue could be any identifier at all.
  const shortId = model.sessionId.slice(0, 8);
  async function copySessionId() {
    window.clearTimeout(copyReset.current);
    try {
      await navigator.clipboard.writeText(markSessionId(model.sessionId));
      setCopy('copied');
    } catch {
      setCopy('failed');
    }
    copyReset.current = window.setTimeout(() => setCopy(null), 1_500);
  }
  // A cleared goal was forgotten. It stays only so that its revision keeps older snapshots out.
  // A complete goal leaves the header: the transcript keeps the final reply of the model.
  const goal = model.goal?.status === 'cleared' || model.goal?.status === 'complete' ? null : model.goal;
  const path = model.agentPath;
  const openParent = commands.openParent;
  const backToParent = path && openParent ? () => openParent(path.parentId) : commands.returnTo;
  return (
    /* On iPhone the entire session row sits below the island, with the header
       background extending behind it. iPad has no island; browsers keep their
       visible status-bar inset. */
    <header
      data-session-header
      className={`group/parent z-10 gap-0 ${PANE_BAR} ${nativeIos ? 'sm:pt-0' : 'mouse:pt-0'}`}
    >
      {/* A subagent session has one way back, to its parent, so a phone shows no way to the list.
          On a desk the edge column holds the list toggle, and the parent mark follows it. */}
      {!isDesk && !backToParent && <BackButton label="Back to sessions" onClick={commands.back} />}
      {isDesk && sidebar && <SidebarToggle open={sidebar.isShown} onOpenChange={sidebar.onToggle} />}
      {backToParent && <ParentMark onClick={backToParent} />}
      <SwipeTitle
        swipeKey={model.swipeKey}
        menuOpen={menu !== null || commands.find?.isOpen === true}
        className={`min-w-0 flex-1 self-center ${backToParent ? '' : 'pl-4'} pr-4 py-1.5 mouse:py-1`}
      >
        {/* The title is the sentence the screen is about. It stays one step above
            the connection line by size and weight — all in the app's one mono face. */}
        <h1 className="truncate text-title font-semibold text-white mouse:text-body">
          {/* A subagent session names its path from the leader instead of its title, and the
              path opens the parent session. */}
          {path && openParent ? (
            <Button
              variant="plain"
              nativeClick
              className={PARENT_PATH_CLASS}
              type="button"
              title="Open the parent session"
              data-parent-link
              onClick={backToParent}
            >
              <PathStep step={path.parent} />
              {' → '}
              <PathStep step={path.self} />
            </Button>
          ) : (
            model.title
          )}
        </h1>
        <div className="flex min-w-0 items-center gap-1.5 font-mono text-ui text-dialog-hint mouse:text-meta">
          <span
            className={`size-1.5 shrink-0 ${
              model.connected ? 'bg-ok' : 'animate-pulse bg-turn-edge motion-reduce:animate-none'
            }`}
          />
          <span className="shrink-0">{model.connected ? 'Connected' : 'Reconnecting'}</span>
          {goal && (
            <>
              <span aria-hidden="true" className="shrink-0">
                |
              </span>
              <span className="min-w-0 truncate">
                Goal: {GOAL_STATUS[goal.status]} - <GoalTime key={goal.id} goal={goal} />
              </span>
            </>
          )}
        </div>
      </SwipeTitle>
      <div className="flex min-w-0 shrink items-center gap-2 self-center pl-1 pr-[max(1rem,env(safe-area-inset-right))]">
        {apps && review && (
          <Button
            size="icon"
            variant={isReviewOpen ? 'default' : 'ghost'}
            aria-label="Review"
            aria-pressed={isReviewOpen}
            aria-keyshortcuts="Meta+D Control+D"
            title="Review (⌘/Ctrl+D)"
            disabled={!isReviewOpen && !canOpenApp(review)}
            onClick={() => isReviewOpen ? apps.onClose() : apps.onPick(review.id)}
          >
            <AppIcon name="review" className="size-3.5" />
          </Button>
        )}
        {commands.find && (
          <Button size="icon" variant="ghost" aria-label="Find in transcript" aria-expanded={commands.find.isOpen} onClick={commands.find.open}>
            <SearchIcon className="size-3.5" />
          </Button>
        )}
        {panel && (
          <Button
            size="icon"
            aria-label={panel.isOpen ? 'Hide live views' : 'Show live views'}
            variant={panel.isOpen ? 'default' : 'ghost'}
            aria-pressed={panel.isOpen}
            onClick={panel.onToggle}
          >
            <LivePanelIcon className="size-3.5" />
          </Button>
        )}
        {/* The kebab takes back its empty face as the app bar's last mark does, so
            both trailing glyphs stand in one column on the same inset. */}
        <Button
          size="icon"
          ref={kebab}
          aria-label={menuLabel}
          variant="ghost"
          className="-mr-2 mouse:-mr-1.5"
          aria-haspopup="dialog"
          aria-expanded={menu !== null}
          onClick={(event) => {
            commands.onMenuOpen?.();
            setMenu(menuPosition(event.currentTarget.getBoundingClientRect(), MENU_WIDTH));
          }}
        >
          <DotsIcon className="size-3.5" />
        </Button>
      </div>
      {menu && (
        <DropdownMenu open onOpenChange={closeMenu}><DropdownMenuContent label="Session actions" at={menu}>
          {apps?.items.map((app) => {
            const isOpen = app.id === apps.openId;
            // An open app can always close. A closed row opens only an app that can open.
            const isRefused = !isOpen && !canOpenApp(app);
            return (
              <DropdownMenuItem
                key={app.id}
                title={app.title}
                meta={app.id === apps.reviewId ? '⌘/Ctrl+D' : undefined}
                badge={isOpen ? 'open' : isRefused ? appStateWord(app) : undefined}
                icon={<AppIcon name={app.icon} className="size-3.5" />}
                disabled={isRefused}
                onSelect={() => {
                  if (isRefused) return;
                  closeMenu();
                  if (isOpen) apps.onClose();
                  else apps.onPick(app.id);
                }}
              />
            );
          })}
          {(model.artifacts.count > 0 || model.artifacts.hasHistory || model.artifacts.isOpen) && (
            <DropdownMenuItem
              // The row NAMES what pressing it does, and the count rides that name
              // rather than a badge: "Artifacts" with a bare "3" welded to it is what a
              // screen reader would have read out as one token.
              title={`${model.artifacts.isOpen ? 'Hide' : 'Open'} artifacts${produced ? ` (${produced})` : ''}`}
              icon={<ClipIcon className="size-3.5" />}
              onSelect={() => {
                closeMenu();
                commands.toggleArtifacts();
              }}
            />
          )}
          {/* THE ID IS A VERB HERE, not a caption with a chip beside it. Every row in
              this menu is a mark and then the thing pressing it does, one under the
              other; the id itself rides this row's own line as the fact it copies. */}
          <DropdownMenuItem
            title="Copy session id"
            meta={shortId}
            icon={
              copy === 'copied' ? (
                <CheckIcon className="size-3.5 text-ok" />
              ) : copy === 'failed' ? (
                <AlertIcon className="size-3.5 text-err-ink" />
              ) : (
                <CopyIcon className="size-3.5" />
              )
            }
            onSelect={() => {
              void copySessionId();
            }}
          />
          {/* The mark is the only visible answer; a screen reader hears it here. */}
          <span role="status" className="sr-only">
            {copy === 'copied' ? 'Session id copied' : copy === 'failed' ? 'Could not copy the session id' : ''}
          </span>
          {commands.exportSession && (
            <DropdownMenuItem
              title="Export"
              icon={<DownloadIcon className="size-3.5" />}
              isNavigation
              onSelect={() => {
                // The formats hang from the same control as this menu, which stays on screen.
                const anchor = kebab.current?.getBoundingClientRect();
                closeMenu();
                if (anchor) commands.exportSession?.(anchor);
              }}
            />
          )}
          {commands.promptAudit && (
            <DropdownMenuItem
              title="Prompt audit"
              icon={<LogIcon className="size-3.5" />}
              onSelect={() => {
                closeMenu();
                commands.promptAudit?.();
              }}
            />
          )}
          {commands.settings && (
            <DropdownMenuItem title="Settings" icon={<SettingsIcon className="size-3.5" />} onSelect={() => { closeMenu(); commands.settings?.(); }} />
          )}
        </DropdownMenuContent></DropdownMenu>
      )}
    </header>
  );
}
