import type { GatewayClient } from '../lib/gateway';
import { SessionAttachments } from './SessionAttachments';
import { SessionSpaceActions, type SessionSpaces } from './SessionSpaceActions';
import { GoalList } from './GoalList';
import { StateIcon } from './StateIcon';
import { goalDuration, GOAL_MARKS } from './goal-marks';
import { PANEL_SIZES } from '@/components/ui/menu-sizes';
import { Popover, PopoverContent } from '@/components/ui/popover';
import { sessionBarClass } from './session-bar';
import { Input } from '@/components/ui/input';
import { type MouseEvent, type ReactNode, type Ref, useCallback, useEffect, useEffectEvent, useRef, useState } from 'react';
import { GOAL_STATUSES } from '../lib/gateway-vocabulary.generated';
import type { SessionGoal } from '../lib/wire.generated';
import { EDGE_MARGIN, menuPosition, type AnchorBox, type MenuPosition } from '../lib/anchored-menu';
import { useClock } from '../lib/clock';
import { appStateWord, canOpenApp } from '../lib/app-view';
import { copiedSessionId } from '../lib/session-id';
import { DropdownMenu, DropdownMenuContent, DropdownMenuItem, DropdownMenuSeparator } from '@/components/ui/dropdown-menu';
import { layoutViewport } from '../lib/viewport-metrics';
import {
  AlertIcon,
  AppIcon,
  CheckIcon,
  ClipIcon,
  CopyIcon,
  DownloadIcon,
  LivePanelIcon,
  LogIcon,
  SettingsIcon,
  PinIcon,
  PencilIcon,
  ForkIcon,
  ArchiveIcon,
  TrashIcon,
  DropdownChevronIcon,
} from './icons';
import { Button } from '@/components/ui/button';
import { iconSize } from '@/components/ui/classes';

const titleTypography = 'type-navigation-heading emphasis-heading';
const GOAL_STATUS = Object.fromEntries(GOAL_STATUSES.map(({ status, title }) => [status, title]));


/** The state of the present goal as one icon. Its panel lists the goals of the session. */
function GoalMark({ goal, commands }: {
  goal: SessionGoal; commands: SessionHeaderCommands;
}) {
  const [panel, setPanel] = useState<{ at: MenuPosition | null } | null>(null);
  const [goals, setGoals] = useState<SessionGoal[] | 'failed'>([]);
  const now = useClock(goal.status === 'active' || (!!panel && ['paused', 'blocked'].includes(goal.status)));
  const trigger = useRef<HTMLButtonElement>(null);
  const details = useRef<HTMLDivElement>(null);
  const read = useEffectEvent(() => void commands.goals?.().then(setGoals, () => setGoals('failed')));
  // A new goal makes the last one an earlier goal.
  useEffect(() => read(), [goal.id]);
  useEffect(() => {
    if (!panel) return;
    details.current?.focus({ preventScroll: true });
    const close = (event: KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      event.stopPropagation();
      setPanel(null);
      trigger.current?.focus();
    };
    window.addEventListener('keydown', close, true);
    return () => window.removeEventListener('keydown', close, true);
  }, [panel]);
  const open = (event: MouseEvent<HTMLButtonElement>) => {
    const box = (event.currentTarget.parentElement ?? event.currentTarget).getBoundingClientRect();
    const bottom = event.currentTarget.closest('header')?.getBoundingClientRect().bottom || box.bottom;
    setPanel({ at: menuPosition({ top: box.top, bottom, right: box.right }, PANEL_SIZES.rows.width) });
    void commands.goals?.().then(setGoals, () => setGoals('failed'));
  };
  const jump = commands.jumpToGoalTurn && ((id: string) => {
    setPanel(null);
    commands.jumpToGoalTurn?.(id);
  });
  // The live goal is newer than its row in the list.
  const line = [...(goals === 'failed' ? [] : goals.filter(({ id }) => id !== goal.id)), goal];
  return (
    <div className="flex shrink-0 items-center">
      <GoalTrigger ref={trigger} goal={goal} now={now} isOpen={!!panel} onClick={open} />
      <Popover open={!!panel} onOpenChange={() => setPanel(null)}>
        <PopoverContent ref={details} tabIndex={-1} label="Goal" size="rows" at={panel?.at ?? null}
          className="overflow-x-hidden overflow-y-auto overscroll-contain py-(--layout-xs) outline-none">
          <GoalList goals={line} now={now} jump={jump} />
          {goals === 'failed' && <p className="px-(--layout-md) py-(--layout-compact) face-app type-trace-copy text-dialog-hint">Earlier goals unavailable</p>}
        </PopoverContent>
      </Popover>
    </div>
  );
}

function GoalTrigger({ ref, goal, now, isOpen, onClick }: {
  ref: Ref<HTMLButtonElement>; goal: SessionGoal; now: number; isOpen: boolean;
  onClick: (event: MouseEvent<HTMLButtonElement>) => void;
}) {
  const { state, ink } = GOAL_MARKS[goal.status];
  const label = `Goal: ${GOAL_STATUS[goal.status]} - ${goalDuration(goal, now)}`;
  return (
    <Button ref={ref} size="icon" variant="ghost" title={label} aria-label={label}
      aria-haspopup="dialog" aria-expanded={isOpen} className={ink} onClick={onClick}>
      <StateIcon state={state} size="action" />
    </Button>
  );
}

export type SessionHeaderModel = Readonly<{
  title: string;
  sessionId: string;
  /** `provider@label/model`, when the session runs on one of several accounts of a provider. */
  route?: string | null;
  goal?: SessionGoal | null;
  artifacts: Readonly<{ count: number; hasHistory?: boolean; isOpen: boolean }>;
}>;

export type SessionHeaderCommands = Readonly<{
  toggleArtifacts?: () => void;
  /** The goals of the session, oldest first. */
  goals?: () => Promise<SessionGoal[]>;
  jumpToGoalTurn?: (id: string) => void;
  /** Show the export formats under `anchor`. Absent for a session without turns. */
  exportSession?: (anchor: AnchorBox, onBack: () => void) => void;
  onMenuOpen?: () => void;
  promptAudit?: () => void;
  settings?: () => void;
  spaces?: SessionSpaces;
  /** Pin or unpin: a pinned session leads the list. */
  pin?: Readonly<{ isPinned: boolean; toggle: () => void }>;
  rename?: (title: string) => void;
  fork?: () => void;
  archive?: Readonly<{ isArchived: boolean; toggle: () => void }>;
  /** Delete for good. The row asks twice. */
  remove?: () => void;
}>;

function SessionTitle({ model, rename, stopRename, openMenu, expanded }: {
  model: SessionHeaderModel;
  rename?: (title: string) => void;
  stopRename: () => void;
  openMenu: () => void;
  expanded: boolean;
}) {
  return (
    <h1 className={`flex min-w-0 items-center ${titleTypography} text-white`}>
      {rename ? (
        <Input
          autoFocus
          aria-label="Session title"
          defaultValue={model.title}
          className="min-w-0 flex-1"
          onFocus={(event) => event.currentTarget.select()}
          onBlur={() => stopRename()}
          onKeyDown={(event) => {
            if (event.key === 'Escape') { event.preventDefault(); event.stopPropagation(); stopRename(); }
            if (event.key !== 'Enter') return;
            event.preventDefault();
            const next = event.currentTarget.value.trim();
            stopRename();
            if (next && next !== model.title) rename(next);
          }}
        />
      ) : (
        <Button type="button" variant="plain" className="relative flex min-w-0 items-center text-left"
          aria-haspopup="dialog" aria-expanded={expanded} onClick={openMenu}>
          <span className="truncate">{model.title}</span>
        </Button>
      )}
    </h1>
  );
}

function sessionMenuPosition(trigger: HTMLButtonElement) {
  const box = trigger.getBoundingClientRect();
  const viewport = layoutViewport();
  const width = Math.min(240, viewport.width - 2 * EDGE_MARGIN);
  const right = box.left + width <= viewport.width - EDGE_MARGIN ? box.left + width : box.right;
  const bottom = trigger.closest('header')?.getBoundingClientRect().bottom || box.bottom;
  const at = menuPosition({ top: box.top, bottom, right }, width, viewport);
  return at && { ...at, width };
}

/**
 * The row that lists what the session keeps in secret. It stands as its own component so
 * the menu around it stays a list of rows: the surface decides whether it offers the row
 * at all, and this one only knows the verb and the count.
 */
/**
 * The session's navigation and connection state. What this session IS — its id — and
 * what it has PRODUCED both stand behind one chevron beside the title, so the band itself carries
 * only the sentence the screen is about. Behind it they are two rows, each a mark and
 * then a verb, in the same menu every row in the app hangs off the same mark.
 */
export function SessionHeader({
  navigation,
  model,
  commands,
  panel,
  sentAttachments,
  apps,
}: {
  navigation?: ReactNode;
  model: SessionHeaderModel;
  commands: SessionHeaderCommands;
  /** The signed-in connection for reading and sharing sent files from this session. */
  sentAttachments?: GatewayClient;
  /** The right sidebar of this session. */
  panel?: { isOpen: boolean; onToggle: () => void };
  /** The apps of this session. The session menu has one row with the name of each app. */
  apps?: {
    items: readonly {
      id: string;
      title: string;
      icon?: import('../lib/wire.generated').ViewAppIcon;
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
    /** A count that changes when a command asks for the app rows. */
    asked?: number;
  };
}) {
  /** Where the session's own menu hangs, and `null` while it is closed. */
  const [menu, setMenu] = useState<MenuPosition | null>(null);
  const kebab = useRef<HTMLButtonElement>(null);
  const menuOpen = menu !== null;
  useEffect(() => {
    const trigger = kebab.current;
    if (!menuOpen || !trigger) return;
    const place = () => setMenu(sessionMenuPosition(trigger));
    const observer = new ResizeObserver(place);
    observer.observe(trigger.closest('header') ?? trigger);
    window.addEventListener('resize', place);
    return () => {
      observer.disconnect();
      window.removeEventListener('resize', place);
    };
  }, [menuOpen]);
  const [attachmentSession, setAttachmentSession] = useState<{ client: GatewayClient; sid: string } | null>(null);
  if (attachmentSession && (attachmentSession.sid !== model.sessionId || attachmentSession.client !== sentAttachments)) {
    setAttachmentSession(null);
  }
  // The session apps command opens this menu: the app rows are in it.
  const asked = apps?.asked ?? 0;
  const answered = useRef(asked);
  useEffect(() => {
    if (answered.current === asked) return;
    answered.current = asked;
    if (kebab.current) setMenu(sessionMenuPosition(kebab.current));
  }, [asked]);
  // WHAT THE CLIPBOARD ANSWERED, worn by the row that asked it. Copying is silent, so
  // the row leaves the menu standing and reports in its own mark for a moment; a verb
  // that closes the panel under the thumb that pressed it reports nothing at all.
  const [copy, setCopy] = useState<'copied' | 'failed' | null>(null);
  const copyReset = useRef<number | undefined>(undefined);
  useEffect(() => () => window.clearTimeout(copyReset.current), []);
  const [renaming, setRenaming] = useState(false);
  const [deleteArmed, setDeleteArmed] = useState(false);
  const openMenu = () => {
    if (!kebab.current) return;
    commands.onMenuOpen?.();
    setDeleteArmed(false);
    setMenu(sessionMenuPosition(kebab.current));
  };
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
      // A letter runs its row, as the menu shows beside it.
      const key = event.key.toLowerCase();
      const run = event.metaKey || event.ctrlKey || event.altKey ? undefined
        : key === 'p' ? commands.pin?.toggle
        : key === 'r' && commands.rename ? () => setRenaming(true)
        : key === 'a' ? commands.archive?.toggle
        : undefined;
      if (run) {
        event.preventDefault();
        closeMenu();
        run();
        return;
      }
      if (event.key !== 'Escape') return;
      event.preventDefault();
      event.stopPropagation();
      closeMenu();
    };
    window.addEventListener('keydown', onKey, true);
    return () => window.removeEventListener('keydown', onKey, true);
  }, [menu, closeMenu, commands.pin, commands.rename, commands.archive]);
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
      await navigator.clipboard.writeText(copiedSessionId(model.sessionId));
      setCopy('copied');
    } catch {
      setCopy('failed');
    }
    copyReset.current = window.setTimeout(() => setCopy(null), 1_500);
  }
  return (
    /* On iPhone the entire session row sits below the island, with the header
       background extending behind it. iPad has no island; browsers keep their
       visible status-bar inset. */
    <header
      data-session-header
      data-tauri-drag-region
      className={`z-10 pane-header-height gap-0 window-top:min-h-(--layout-touch) ${sessionBarClass()}`}
    >
      {navigation}
      <div className="flex min-w-0 flex-1 items-center gap-(--layout-xs) px-(--layout-md) py-(--layout-xs) mouse:py-0">
        <div className="flex min-w-0 items-center gap-(--layout-xs)" data-session-title>
          <SessionTitle model={model} rename={renaming ? commands.rename : undefined}
            stopRename={() => setRenaming(false)} openMenu={openMenu} expanded={menu !== null} />
        <Button
          size="icon"
          ref={kebab}
          aria-label={menuLabel}
          variant="ghost"
          aria-haspopup="dialog"
          aria-expanded={menu !== null}
          className="shrink-0"
          onClick={openMenu}
        >
          <DropdownChevronIcon className="size-(--vis-icon-row)!" />
        </Button>
        </div>
        {model.route && (
          <div className="max-w-[35%] shrink-0 truncate face-app type-compact-control text-dialog-hint" title={model.route}>
            {model.route}
          </div>
        )}
      </div>
      <div className="edge-end flex min-w-0 max-w-1/2 shrink items-center gap-(--layout-icon-gap) self-center pl-(--layout-xs)">
        {model.goal && <GoalMark key={model.sessionId} goal={model.goal} commands={commands} />}
        {model.goal && panel && <span aria-hidden="true" data-goal-rule className="h-3.5 shrink-0 border-l border-field-edge" />}
        {panel && (
          <Button size="icon" variant="ghost"
            nativeClick aria-label="Right sidebar" title="Right sidebar" aria-expanded={panel.isOpen} onClick={panel.onToggle}>
            <LivePanelIcon className={iconSize.action} />
          </Button>
        )}
      </div>
      {menu && (
        <DropdownMenu open onOpenChange={closeMenu}><DropdownMenuContent label="Session actions" at={menu}>
          <SessionMenuLinks {...{ commands, closeMenu, setRenaming, apps }} />
          {sentAttachments && (
            <DropdownMenuItem
              size="sm"
              title="Attachments"
              icon={<ClipIcon className="size-(--vis-icon-row)" />}
              onSelect={() => {
                closeMenu();
                setAttachmentSession({ client: sentAttachments, sid: model.sessionId });
              }}
            />
          )}
          <SessionMenuArtifacts {...{ model, produced, closeMenu, commands, shortId, copy, copySessionId }} />
          <SessionMenuActions {...{ commands, kebab, openMenu, closeMenu, deleteArmed, setDeleteArmed }} />
        </DropdownMenuContent></DropdownMenu>
      )}
      {attachmentSession && (
        <SessionAttachments {...attachmentSession} onClose={() => setAttachmentSession(null)} />
      )}
    </header>
  );
}

function SessionMenuLinks({ commands, closeMenu, setRenaming, apps }: {
  commands: SessionHeaderCommands;
  closeMenu: () => void;
  setRenaming: React.Dispatch<React.SetStateAction<boolean>>;
  apps: Parameters<typeof SessionHeader>[0]['apps'];
}) {
  return (
    <>
      {commands.pin && (
        <DropdownMenuItem size="sm" title={commands.pin.isPinned ? 'Unpin' : 'Pin'} meta="P"
          icon={<PinIcon filled={commands.pin.isPinned} className="size-(--vis-icon-row)" />}
          onSelect={() => { closeMenu(); commands.pin?.toggle(); }} />
      )}
      {commands.spaces && (
        <SessionSpaceActions
          key={JSON.stringify([commands.spaces.client.base, commands.spaces.session.id])}
          spaces={commands.spaces}
          onClose={closeMenu}
        />
      )}
      {commands.rename && (
        <DropdownMenuItem size="sm" title="Rename" meta="R" icon={<PencilIcon className="size-(--vis-icon-row)" />}
          onSelect={() => { closeMenu(); setRenaming(true); }} />
      )}
      {(commands.pin || commands.rename) && <DropdownMenuSeparator />}
      {apps?.items.map((app) => {
        const isOpen = app.id === apps.openId;
        // An open app can always close. A closed row opens only an app that can open.
        const isRefused = !isOpen && !canOpenApp(app);
        return (
          <DropdownMenuItem
            size="sm"
            key={app.id}
            title={app.title}
            badge={isOpen ? 'open' : isRefused ? appStateWord(app) : undefined}
            icon={<AppIcon name={app.icon} className="size-(--vis-icon-row)" />}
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
    </>
  );
}

function SessionMenuArtifacts({ model, produced, closeMenu, commands, shortId, copy, copySessionId }: {
  model: SessionHeaderModel;
  produced: number;
  closeMenu: () => void;
  commands: SessionHeaderCommands;
  shortId: string;
  copy: "failed" | "copied" | null;
  copySessionId: () => Promise<void>;
}) {
  return (
    <>
      {commands.toggleArtifacts && (model.artifacts.count > 0 || model.artifacts.hasHistory || model.artifacts.isOpen) && (
        <DropdownMenuItem
          size="sm"
          // The row NAMES what pressing it does, and the count rides that name
          // rather than a badge: "Artifacts" with a bare "3" welded to it is what a
          // screen reader would have read out as one token.
          title={`${model.artifacts.isOpen ? 'Hide' : 'Open'} artifacts${produced ? ` (${produced})` : ''}`}
          icon={<ClipIcon className="size-(--vis-icon-row)" />}
          onSelect={() => {
            closeMenu();
            commands.toggleArtifacts?.();
          }}
        />
      )}
      {/* THE ID IS A VERB HERE, not a caption with a chip beside it. Every row in
          this menu is a mark and then the thing pressing it does, one under the
          other; the id itself rides this row's own line as the fact it copies. */}
      <DropdownMenuItem
        size="sm"
        title="Copy session id"
        meta={shortId}
        icon={
          copy === 'copied' ? (
            <CheckIcon className="size-(--vis-icon-row) text-ok" />
          ) : copy === 'failed' ? (
            <AlertIcon className="size-(--vis-icon-row) text-err-ink" />
          ) : (
            <CopyIcon className="size-(--vis-icon-row)" />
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
    </>
  );
}

function SessionMenuActions({ commands, kebab, openMenu, closeMenu, deleteArmed, setDeleteArmed }: {
  commands: SessionHeaderCommands;
  kebab: React.RefObject<HTMLButtonElement | null>;
  openMenu: () => void;
  closeMenu: () => void;
  deleteArmed: boolean;
  setDeleteArmed: React.Dispatch<React.SetStateAction<boolean>>;
}) {
  return (
    <>
      {commands.exportSession && (
        <DropdownMenuItem
          size="sm"
          title="Export"
          icon={<DownloadIcon className="size-(--vis-icon-row)" />}
          isNavigation
          onSelect={() => {
            // The formats hang from the same control as this menu, which stays on screen.
            const anchor = kebab.current?.getBoundingClientRect();
            closeMenu();
            if (anchor) commands.exportSession?.(anchor, openMenu);
          }}
        />
      )}
      {commands.fork && (
        <>
          <DropdownMenuSeparator />
          <DropdownMenuItem size="sm" title="Fork" icon={<ForkIcon className="size-(--vis-icon-row)" />}
            onSelect={() => { closeMenu(); commands.fork?.(); }} />
        </>
      )}
      {(commands.promptAudit || commands.settings) && <DropdownMenuSeparator />}
      {commands.promptAudit && (
        <DropdownMenuItem
          size="sm"
          title="Prompt audit"
          icon={<LogIcon className="size-(--vis-icon-row)" />}
          onSelect={() => {
            closeMenu();
            commands.promptAudit?.();
          }}
        />
      )}
      {commands.settings && (
        <DropdownMenuItem size="sm" title="Settings" icon={<SettingsIcon className="size-(--vis-icon-row)" />} onSelect={() => { closeMenu(); commands.settings?.(); }} />
      )}
      {(commands.archive || commands.remove) && <DropdownMenuSeparator />}
      {commands.archive && (
        <DropdownMenuItem size="sm" title={commands.archive.isArchived ? 'Unarchive' : 'Archive'} meta="A"
          icon={<ArchiveIcon className="size-(--vis-icon-row)" />}
          onSelect={() => { closeMenu(); commands.archive?.toggle(); }} />
      )}
      {/* Delete asks twice in place: the first press arms it, the second deletes. */}
      {commands.remove && (
        <DropdownMenuItem size="sm" variant="destructive"
          title={deleteArmed ? 'Delete for good?' : 'Delete'}
          icon={<TrashIcon className="size-(--vis-icon-row)" />}
          onSelect={() => {
            if (!deleteArmed) { setDeleteArmed(true); return; }
            closeMenu();
            commands.remove?.();
          }} />
      )}
    </>
  );
}
