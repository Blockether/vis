import { useEffect, useState } from 'react';
import { ShareSpaceDialog } from '../../components/ShareSpaceDialog';
import { readerAt, ROLE } from '../../lib/identity-transport';
import {
  DropdownMenu,
  DropdownMenuBack,
  DropdownMenuContent,
  DropdownMenuItem,
  DropdownMenuNote,
  DropdownMenuSeparator,
} from '@/components/ui/dropdown-menu';
import { COMPACT_MENU, PANEL_SIZES } from '@/components/ui/menu-sizes';
import {
  ArchiveIcon,
  FolderPlusIcon,
  NewSpaceIcon,
  NewSessionIcon,
  PaletteIcon,
  PencilIcon,
  SelectIcon,
  ProjectsIcon,
  SettingsIcon,
  ShareIcon,
  TrashIcon,
  UploadIcon,
} from '../../components/icons';
import { Button } from '@/components/ui/button';
import { Input } from '@/components/ui/input';
import { menuPosition, pointerAnchor } from '../../lib/anchored-menu';
import { sessionTitle } from '../../lib/draft-messages';
import { sessionIsArchived } from '../../lib/fleet';
import { SPACE_COLORS, spaceColor, spaceSwatch } from '../../lib/space-colors';
import { ProjectList } from '../../components/ProjectList';
import { SpaceChoices, SpaceList } from '../../components/SessionSpaceActions';
import { creationKey, isCreatingInSpace } from './creation-key';
import { fromProjectMenu, type MenuStep } from './project-actions';
import type { Session } from '../../lib/wire.generated';
import type { ProjectView } from './SessionProjectGroups';

const projectItem = { size: 'sm', className: COMPACT_MENU.item } as const;

/** What a session is called in a list of choices. */
function rowTitle(session: Session): string {
  return sessionTitle(session.title);
}

/** The one field a Space action needs, committed by Enter or by the cell beside it. */
function NameForm({
  label,
  value,
  commit,
  isBusy,
  onChange,
  onCommit,
}: {
  /** What is being typed, for a reader who cannot see the field: `Space name`. */
  label: string;
  value: string;
  /** The verb on the commit: `Create`. */
  commit: string;
  isBusy: boolean;
  onChange: (value: string) => void;
  onCommit: () => void;
}) {
  return (
    <form
      className="flex items-center gap-(--layout-gap) border-b border-edge px-(--layout-md) py-(--layout-compact) mouse:py-(--layout-xs)"
      onSubmit={(event) => {
        event.preventDefault();
        if (value.trim() !== '') onCommit();
      }}
    >
      <Input
        autoFocus
        aria-label={label}
        placeholder={label}
        value={value}
        className="flex-1"
        onChange={(event) => onChange(event.target.value)}
      />
      <Button type="submit" variant="default" disabled={isBusy || value.trim() === ''}>
        {commit}
      </Button>
    </form>
  );
}

export function SessionSpacesMenu({ view }: { view: ProjectView }) {
  const { conn, getClient } = view.projectSource;
  const { spaceMenu, setSpaceMenu, spaceSource } = view.spaceMenu;
  if (!spaceSource || !spaceMenu) return null;
  return (
    <DropdownMenu open onOpenChange={() => setSpaceMenu(null)}>
      <DropdownMenuContent label={`Spaces of ${rowTitle(spaceSource)}`} at={spaceMenu.at}>
        {spaceMenu.onBack && <DropdownMenuBack onSelect={() => {
          setSpaceMenu(null);
          spaceMenu.onBack?.();
        }} />}
        <SpaceChoices client={getClient(conn)} session={spaceSource} update={() => {}} />
      </DropdownMenuContent>
    </DropdownMenu>
  );
}

function SelectionMenu({ view, step }: { view: ProjectView; step: Extract<MenuStep, { kind: 'bulk' | 'bulk-move' }> }) {
  const { conn, getClient } = view.projectSource;
  const { painted } = view.visibleRows;
  const { selectedIds, selecting, selectedSet } = view.rowSelection;
  const { requestBatchDelete } = view.selectionEvents;
  const { runBulk, goTo } = view.spaceActionsMenu;
  const { putAwaySession } = view.sessionFiling;
  const { archiveBulk, fileSessions } = view.bulkDrop;
  if (step.section !== selecting) return null;
  const hasSelection = selectedIds.length > 0;
  if (step.kind === 'bulk-move') return (
    <>
      <DropdownMenuBack onSelect={() => goTo({ kind: 'bulk', section: step.section })} />
      <SpaceList client={getClient(conn)} memberOf={step.section === null ? [] : [step.section]}
        onSelect={(space) => runBulk((ids) => void fileSessions(ids, space.id, true))} />
    </>
  );
  return (
    <>
      <DropdownMenuItem
        title="Add to Space…"
        icon={<FolderPlusIcon className="size-(--vis-icon-row)" />}
        isNavigation
        disabled={!hasSelection}
        onSelect={() => goTo({ kind: 'bulk-move', section: step.section })}
      />
      {step.section !== null && (
        <DropdownMenuItem
          title="Remove from Space"
          icon={<ProjectsIcon className="size-(--vis-icon-row)" />}
          disabled={!hasSelection}
          onSelect={() => runBulk((ids) => void fileSessions(ids, step.section!, false))}
        />
      )}
      <DropdownMenuItem
        title="Archive"
        icon={<ArchiveIcon className="size-(--vis-icon-row)" />}
        disabled={!hasSelection || !putAwaySession || !painted.some((row) => selectedSet.has(row.id) && !sessionIsArchived(row))}
        onSelect={() => runBulk((ids) => void archiveBulk(ids))}
      />
      <DropdownMenuItem
        title="Delete"
        icon={<TrashIcon className="size-(--vis-icon-row)" />}
        variant="destructive"
        disabled={!hasSelection}
        onSelect={() => runBulk((ids) => requestBatchDelete(ids, conn))}
      />
    </>
  );
}

function SpaceListMenu({ view, step }: { view: ProjectView; step: Extract<MenuStep, { kind: 'root' | 'new' }> }) {
  const { conn, getClient, hasOwnerControls } = view.projectSource;
  const { isSpaceRevealed } = view.pageWindow;
  const { revealSpaces } = view.spacePages;
  const { setMenu, typed, setTyped, failure, isBusy, goTo, attempt } = view.spaceActionsMenu;
  if (step.kind === 'root')
    return (
      <>
        <DropdownMenuItem
          title="New Space"
          icon={<NewSpaceIcon className="size-(--vis-icon-row)" />}
          onSelect={() => {
            setTyped('');
            goTo({ kind: 'new' });
          }}
        />
        {hasOwnerControls && <DropdownMenuItem
          title={isSpaceRevealed ? 'Hide archived Spaces' : 'Show archived Spaces'}
          icon={<ArchiveIcon className="size-(--vis-icon-row)" />}
          onSelect={() => {
            revealSpaces(!isSpaceRevealed);
            setMenu(null);
          }}
        />}
        {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
      </>
    );
  return (
    <>
      <DropdownMenuBack disabled={isBusy} onSelect={() => goTo({ kind: 'root' })} />
      <NameForm
        label="Space name"
        value={typed}
        commit="Create"
        isBusy={isBusy}
        onChange={setTyped}
        onCommit={() =>
          void attempt(
            () => getClient(conn).createSpace(typed.trim()),
            'close',
          )
        }
      />
      {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
    </>
  );
}

function workingSessions(count: number) {
  return `${count} working ${count === 1 ? 'session stays' : 'sessions stay'} in the list.`;
}

function ArchiveMenu({ view, step }: { view: ProjectView; step: Extract<MenuStep, { kind: 'archive-all' | 'archived-all' }> }) {
  const { failure, isBusy, goTo } = view.spaceActionsMenu;
  const { archiveAll } = view.spaceActions;
  if (step.kind === 'archived-all') {
    return (
      <DropdownMenuNote>
        {`Archived ${step.archived} ${step.archived === 1 ? 'session' : 'sessions'}. `}
        {workingSessions(step.working)}
      </DropdownMenuNote>
    );
  }
  const count = step.preview.length;
  const stay =
    step.working > 0
      ? workingSessions(step.working)
      : null;
  return (
    <>
      {count > 0 ? (
        <DropdownMenuItem
          title="Keep them"
          icon={<ArchiveIcon className="size-(--vis-icon-row)" />}
          disabled={isBusy}
          onSelect={() => goTo({ kind: 'project' })}
        />
      ) : <DropdownMenuBack disabled={isBusy} onSelect={() => goTo({ kind: 'project' })} />}
      {count > 0 ? (
        <DropdownMenuItem
          title={isBusy ? 'Archiving...' : `Archive ${count} ${count === 1 ? 'session' : 'sessions'}`}
          variant="destructive"
          icon={<ArchiveIcon className="size-(--vis-icon-row)" />}
          disabled={isBusy}
          onSelect={() => void archiveAll(step.ids, step.preview)}
        />
      ) : (
        <DropdownMenuNote>No sessions to archive.</DropdownMenuNote>
      )}
      {stay && <DropdownMenuNote>{stay}</DropdownMenuNote>}
      {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
    </>
  );
}

function ManageProjectMenu({ view }: { view: ProjectView }) {
  const { group, projectActions } = view.props;
  const { project, root, conn } = view.projectSource;
  const { setSettingsTarget, menu, setMenu, setIsRenamingProject, goTo } = view.spaceActionsMenu;
  if (!menu) return null;
  return (
    <>
      <DropdownMenuBack onSelect={() => goTo({ kind: 'project' })} />
      {projectActions && group.projectId && (
        <>
          <DropdownMenuItem {...projectItem}
            title="Rename project"
            icon={<PencilIcon className="size-(--vis-icon-row)" />}
            onSelect={() => {
              setMenu(null);
              setIsRenamingProject(true);
            }}
          />
          <DropdownMenuItem {...projectItem}
            title="Change folder"
            icon={<ProjectsIcon className="size-(--vis-icon-row)" />}
            onSelect={() => {
              // Place the wider browser from the same trigger, not the narrower menu's position.
              const width = PANEL_SIZES.browse.width;
              const at = menuPosition(
                menu.point ? pointerAnchor(menu.point, width) : menu.anchor,
                width,
              );
              setMenu(null);
              if (at) projectActions.move(conn, group, at);
            }}
          />
        </>
      )}
      <DropdownMenuItem {...projectItem}
        title="Settings"
        icon={<SettingsIcon />}
        onSelect={() => {
          setMenu(null);
          setSettingsTarget({ scope: 'project', target_id: root, label: project });
        }}
      />
    </>
  );
}

// Ask only for an open menu.
function useHasArchive(view: ProjectView) {
  const { root, conn, getClient } = view.projectSource;
  const [hasArchive, setHasArchive] = useState(false);
  useEffect(() => {
    const control = new AbortController();
    void getClient(conn)
      .listProjectPage(root, 1, '', new Map(), control.signal, false, 'only', undefined, false, 0)
      // A failed read cannot establish that the archive is empty.
      .then((page) => page.total > 0, () => true)
      .then((found) => {
        if (!control.signal.aborted) setHasArchive(found);
      });
    return () => control.abort();
  }, [root, conn, getClient]);
  return hasArchive;
}

function ArchivedItems({ view }: { view: ProjectView }) {
  const { isSessionRevealed } = view.pageWindow;
  const { revealSessions } = view.spacePages;
  const { setMenu } = view.spaceActionsMenu;
  const hasArchive = useHasArchive(view);
  if (!isSessionRevealed && !hasArchive) return null;
  return (
    <>
      <DropdownMenuSeparator />
      <DropdownMenuItem {...projectItem}
        title={isSessionRevealed ? 'Hide archived sessions' : 'Show archived sessions'}
        icon={<ArchiveIcon className="size-(--vis-icon-row)" />}
        onSelect={() => {
          revealSessions(!isSessionRevealed);
          setMenu(null);
        }}
      />
    </>
  );
}

function ProjectMenu({ view }: { view: ProjectView }) {
  const { projectActions } = view.props;
  const { root, sessions, conn, rowActions, importSnapshot } = view.projectSource;
  const { isSessionRevealing } = view.pageWindow;
  const { searching } = view.disclosure;
  const { listed } = view.selectionScope;
  const { setMenu, startSelectMode, failure, isBusy, goTo } = view.spaceActionsMenu;
  const { archiveAll } = view.spaceActions;
  const { batch } = view.projectPicks;
  const canArchive = rowActions.commands.archive && !isSessionRevealing &&
    (searching ? sessions.length : view.projectSource.tally.count) > 0;
  return (
    <>
      <DropdownMenuItem {...projectItem} title="Manage project" icon={<ProjectsIcon />} isNavigation
        onSelect={() => goTo({ kind: 'manage' })} />
      <DropdownMenuSeparator />
      {listed.length > 0 && (
        <DropdownMenuItem {...projectItem}
          title="Select sessions"
          icon={<SelectIcon className="size-(--vis-icon-row)" />}
          onSelect={() => startSelectMode(null)}
        />
      )}
      <DropdownMenuItem {...projectItem}
        title="Import snapshot"
        icon={<UploadIcon className="size-(--vis-icon-row)" />}
        onSelect={() => {
          setMenu(null);
          importSnapshot(conn, root);
        }}
      />
      <ArchivedItems view={view} />
      {(projectActions || canArchive) && (
        <DropdownMenuSeparator />
      )}
      {canArchive && (
        <DropdownMenuItem {...projectItem}
          title={searching ? 'Archive all matches' : 'Archive all'}
          icon={<ArchiveIcon className="size-(--vis-icon-row)" />}
          disabled={isBusy}
          onSelect={() =>
            void archiveAll(searching ? sessions.map((session) => session.id) : undefined)
          }
        />
      )}
      {projectActions && (
        <DropdownMenuItem {...projectItem}
          title={batch ? `Delete ${batch.length} projects` : 'Delete project'}
          variant="destructive"
          icon={<TrashIcon className="size-(--vis-icon-row)" />}
          onSelect={() => goTo({ kind: 'drop-project' })}
        />
      )}
      {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
    </>
  );
}

function RemoveProjectMenu({ view }: { view: ProjectView }) {
  const { projectActions } = view.props;
  const { goTo } = view.spaceActionsMenu;
  const { batch, removePicked } = view.projectPicks;
  return (
    <>
      <DropdownMenuItem
        title={batch ? 'Keep them' : 'Keep the project'}
        icon={<ProjectsIcon className="size-(--vis-icon-row)" />}
        onSelect={() => goTo({ kind: 'project' })}
      />
      {projectActions && (
        <DropdownMenuItem
          title="Delete"
          variant="destructive"
          icon={<TrashIcon className="size-(--vis-icon-row)" />}
          onSelect={removePicked}
        />
      )}
    </>
  );
}

type OpenSpaceShare = (local: string) => void;

function SpaceActionsMenu({ view, step, openSpaceShare }: {
  view: ProjectView;
  step: Extract<MenuStep, { kind: 'space' | 'delete' | 'colour' | 'pick-project' }>;
  openSpaceShare?: OpenSpaceShare;
}) {
  const { conn, getClient, creating, onNewSession, importSnapshot, base, hasOwnerControls } = view.projectSource;
  const { spacesRead, setSpaceArchive } = view.spacePages;
  const { setSpaces } = view.spacePages;
  const { bands } = view.spaceBands;
  const { filed } = view.filedRows;
  const {
    setRenamingSpaceId, setMenu, startSelectMode, failure, isBusy, goTo, attempt,
  } = view.spaceActionsMenu;
  const { deleteSpace } = view.spaceActions;
  const band = bands.find((one) => one.id === step.id);
  // The Space was deleted under the sheet, or by another client of the
  // machine: the step says so instead of offering verbs with nothing behind them.
  if (!band) return <DropdownMenuNote>That Space is gone.</DropdownMenuNote>;
  const here: MenuStep = { kind: 'space', id: band.id };
  const bandArchived = band.archived;
  const rename = <DropdownMenuItem
    title="Rename Space"
    icon={<PencilIcon className="size-(--vis-icon-row)" />}
    onSelect={() => {
      setMenu(null);
      setRenamingSpaceId(band.id);
    }}
  />;
  if (!hasOwnerControls) return step.kind === 'space' ? rename : null;
  // DELETING ASKS. A Space is a folder to some people and a batch of work to
  // others, so both answers are offered and the destructive one is second, in
  // the app's red behind the bin. Like the verbs this step was chosen from, it
  // wears no band spelling the name the reader just pressed, and no sentence
  // under a title that already says what the row does.
  if (step.kind === 'delete') {
    const drop = (sessions: 'detach' | 'with-sessions') => deleteSpace(band.id, sessions);
    return (
      <>
        <DropdownMenuItem
          title="Keep its sessions"
          icon={<ProjectsIcon className="size-(--vis-icon-row)" />}
          onSelect={() => drop('detach')}
        />
        <DropdownMenuItem
          title="Delete its sessions too"
          variant="destructive"
          icon={<TrashIcon className="size-(--vis-icon-row)" />}
          onSelect={() => drop('with-sessions')}
        />
        {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
      </>
    );
  }
  // A Space has no folder, so the reader names the project of a new session.
  if (step.kind === 'pick-project')
    return (
      <>
        <DropdownMenuBack onSelect={() => goTo(here)} />
        <ProjectList
          client={getClient(conn)}
          isDisabled={({ root }) => creating?.at === creationKey(base, root, band.id)}
          onSelect={({ id, root }) => {
            setMenu(null);
            if (step.to === 'import') importSnapshot(conn, root, band.id);
            else void onNewSession(conn, root, band.id, id);
          }}
        />
      </>
    );
  if (step.kind === 'colour')
    return (
      <>
        <DropdownMenuBack disabled={isBusy} onSelect={() => goTo(here)} />
        <div
          role="group"
          aria-label={`Colour for ${band.name}`}
          className="grid grid-cols-4 justify-items-center gap-(--layout-xs) p-(--layout-sm)"
        >
          {SPACE_COLORS.map((color) => (
            <Button
              key={color}
              variant="plain"
              nativeClick
              // The palette tile gives the swatch room for a touch target.
              className="flex min-h-11 min-w-11 shrink-0 items-center justify-center mouse:min-h-9 mouse:min-w-9"
              type="button"
              aria-label={`${color[0].toUpperCase()}${color.slice(1)}`}
              aria-pressed={color === spaceColor(band.color)}
              onClick={() =>
                void attempt(
                  () => getClient(conn).updateSpace(band.id, { color }),
                  here,
                )
              }
            >
              <span
                className={`size-7 rounded-none border border-field-edge ${spaceSwatch(color)} ${
                  color === spaceColor(band.color) ? 'ring-2 ring-inset ring-accent' : ''
                }`}
              />
            </Button>
          ))}
        </div>
        {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
      </>
    );
  return (
    <>
      {!bandArchived && (
        <DropdownMenuItem
          title="New session…"
          icon={<NewSessionIcon className="size-(--vis-icon-row)" />}
          disabled={isCreatingInSpace(creating?.at, base, band.id)}
          onSelect={() => goTo({ kind: 'pick-project', id: band.id, to: 'create' })}
        />
      )}
      <DropdownMenuItem
        title="Select sessions"
        icon={<SelectIcon className="size-(--vis-icon-row)" />}
        disabled={!filed.bySpace.get(band.id)?.length}
        onSelect={() => startSelectMode(band.id)}
      />
      {!bandArchived && (
        <DropdownMenuItem
          title="Import snapshot…"
          icon={<UploadIcon className="size-(--vis-icon-row)" />}
          onSelect={() => goTo({ kind: 'pick-project', id: band.id, to: 'import' })}
        />
      )}
      {openSpaceShare && <DropdownMenuItem
        title="Share Space"
        icon={<ShareIcon className="size-(--vis-icon-row)" />}
        onSelect={() => { setMenu(null); openSpaceShare(band.id); }}
      />}
      {rename}
      <DropdownMenuItem
        title="Choose colour"
        icon={<PaletteIcon className="size-(--vis-icon-row)" />}
        onSelect={() => goTo({ kind: 'colour', id: band.id })}
      />
      <DropdownMenuItem
        title={bandArchived ? 'Unarchive Space' : 'Archive Space'}
        icon={<ArchiveIcon className="size-(--vis-icon-row)" />}
        onSelect={() =>
          void attempt(async () => {
            const changed = await getClient(conn).updateSpace(band.id, {
              archived: !bandArchived,
            });
            setSpaces((current) =>
              current.map((space) => (space.id === changed.id ? changed : space)),
            );
            setSpaceArchive({
              id: band.id,
              archived: !bandArchived,
              refresh: spacesRead + 1,
            });
          }, 'close')
        }
      />
      <DropdownMenuItem
        title="Delete Space"
        variant="destructive"
        icon={<TrashIcon className="size-(--vis-icon-row)" />}
        // An empty Space, archived sessions included, has nothing to ask about (#361).
        onSelect={() =>
          band.count === 0
            ? deleteSpace(band.id, 'detach')
            : goTo({ kind: 'delete', id: band.id })
        }
      />
      {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
    </>
  );
}

function ProjectMenuItems({ view, step, openSpaceShare }: {
  view: ProjectView; step: MenuStep; openSpaceShare?: OpenSpaceShare;
}) {
  switch (step.kind) {
    case 'bulk':
    case 'bulk-move':
      return <SelectionMenu view={view} step={step} />;
    case 'root':
    case 'new':
      return <SpaceListMenu view={view} step={step} />;
    case 'archive-all':
    case 'archived-all':
      return <ArchiveMenu view={view} step={step} />;
    case 'manage':
      return <ManageProjectMenu view={view} />;
    case 'project':
      return <ProjectMenu view={view} />;
    case 'drop-project':
      return <RemoveProjectMenu view={view} />;
    default:
      return <SpaceActionsMenu view={view} step={step} openSpaceShare={openSpaceShare} />;
  }
}

export function ProjectActionsMenu({ view }: { view: ProjectView }) {
  const { project, base, hasOwnerControls } = view.projectSource;
  const { bands } = view.spaceBands;
  const { menu, setMenu, bulkMenu } = view.spaceActionsMenu;
  const reader = readerAt(base);
  const owner = hasOwnerControls && reader && localStorage.getItem(ROLE) === 'owner' ? reader : null;
  const [sharing, setSharing] = useState<{ local: string; owner: string }>();
  const openSpaceShare: OpenSpaceShare | undefined = owner
    ? (local) => setSharing({ local, owner }) : undefined;
  return (<>
    {sharing && sharing.owner === owner && <ShareSpaceDialog
      key={`${owner}:${sharing.local}`} local={sharing.local} owner={sharing.owner} onClose={() => setSharing(undefined)}
    />}
    {menu && <DropdownMenu open onOpenChange={() => setMenu(null)}>
      <DropdownMenuContent
        label={
          bulkMenu ? (bulkMenu.section === null ? 'Sessions' : bands.find((band) => band.id === bulkMenu.section)?.name ?? 'Space')
          : menu.step.kind === 'project' || fromProjectMenu(menu.step)
            ? project
            : 'Spaces'
        }
        at={menu.at}
      >
        <ProjectMenuItems view={view} step={menu.step} openSpaceShare={openSpaceShare} />
      </DropdownMenuContent>
    </DropdownMenu>}
  </>);
}
