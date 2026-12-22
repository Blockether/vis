import { useEffect, useState } from 'react';
import {
  DropdownMenu,
  DropdownMenuContent,
  DropdownMenuItem,
  DropdownMenuNote,
  DropdownMenuSeparator,
} from '@/components/ui/dropdown-menu';
import { COMPACT_MENU, PANEL_SIZES } from '@/components/ui/menu-sizes';
import {
  ArchiveIcon,
  ChevronIcon,
  FolderPlusIcon,
  NewGroupIcon,
  NewSessionIcon,
  PaletteIcon,
  PencilIcon,
  SelectIcon,
  ProjectsIcon,
  SettingsIcon,
  TrashIcon,
  UploadIcon,
} from '../../components/icons';
import { Button } from '@/components/ui/button';
import { Input } from '@/components/ui/input';
import { menuPosition, pointerAnchor } from '../../lib/anchored-menu';
import { sessionTitle } from '../../lib/draft-messages';
import { sessionIsArchived } from '../../lib/fleet';
import { GROUP_COLORS, groupColor, groupSwatch } from '../../lib/group-colors';
import { creationKey } from './creation-key';
import { fromProjectMenu, type MenuStep } from './project-actions';
import type { Session } from '../../lib/types';
import type { ProjectView } from './SessionProjectGroups';

/** Where the new-group form goes back to, and where it goes after it creates the group. */
function newGroupReturn(
  step: Extract<MenuStep, { kind: 'new' }>,
  project: string,
): { label: string; back: MenuStep; next: MenuStep | 'close' } {
  return step.from
    ? { label: `Back to ${project}`, back: { kind: 'manage' }, next: 'close' }
    : { label: `Back to Private Spaces in ${project}`, back: { kind: 'root' }, next: { kind: 'root' } };
}

const projectItem = { size: 'sm', className: COMPACT_MENU.item } as const;

/** What a session is called in a list of choices. */
function rowTitle(session: Session): string {
  return sessionTitle(session.title);
}

/** A group's colour where no rail carries it: one mark, beside a group's name in a menu. */
function Swatch({ color }: { color: string | null }) {
  return <span aria-hidden className={`size-2.5 shrink-0 ${groupSwatch(color)}`} />;
}

/** The one field a group action needs, committed by Enter or by the cell beside it. */
function NameForm({
  label,
  backLabel,
  value,
  commit,
  isBusy,
  onBack,
  onChange,
  onCommit,
}: {
  /** What is being typed, for a reader who cannot see the field: `Private Space name`. */
  label: string;
  backLabel: string;
  value: string;
  /** The verb on the commit: `Create`. */
  commit: string;
  isBusy: boolean;
  onBack: () => void;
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
      <Button size="icon" aria-label={backLabel} variant="outline" onClick={onBack}>
        <ChevronIcon back className="size-3.5" />
      </Button>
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

export function MoveSessionMenu({ view }: { view: ProjectView }) {
  const { bands } = view.groupBands;
  const {
    moveMenu, setMoveMenu, moveFailure, moveBusy, moving, moveSource, moveChoicesRef, moveSession,
  } = view.moveSession;
  if (!moveSource || !moveMenu) return null;
  return (
    <DropdownMenu open onOpenChange={() => {
      if (!moving.current) setMoveMenu(null);
    }}>
      <DropdownMenuContent
        label={`Move ${rowTitle(moveSource)} to Space`}
        at={moveMenu.at}
      >
        <div
          ref={moveChoicesRef}
          onKeyDown={(event) => {
            if (event.key === 'Escape' && !moveBusy) {
              event.preventDefault();
              setMoveMenu(null);
            }
          }}
          onBlur={(event) => {
            // Only focus taken by ANOTHER element closes the popup. WebKit never focuses
            // a pressed button, so a press on a choice blurs to nothing before its click
            // lands; the paper around the popup answers presses outside it.
            const next = event.relatedTarget;
            if (!moving.current && next !== null && !event.currentTarget.contains(next)) {
              setMoveMenu(null);
            }
          }}
        >
          {bands.filter((band) => band.id !== moveSource.group_id).map((band) => (
            <DropdownMenuItem
              key={band.id}
              title={band.name}
              icon={<Swatch color={band.color} />}
              disabled={moveBusy}
              onSelect={() => void moveSession(moveSource, band.id)}
            />
          ))}
          {moveSource.group_id && (
            <DropdownMenuItem
              title="Remove from Space"
              icon={<ProjectsIcon className="size-3.5" />}
              disabled={moveBusy}
              onSelect={() => void moveSession(moveSource, null)}
            />
          )}
          {moveFailure && <p role="status" className="px-(--layout-md) py-(--layout-sm) face-app type-caption text-err">{moveFailure}</p>}
        </div>
      </DropdownMenuContent>
    </DropdownMenu>
  );
}

function SelectionMenu({ view, step }: { view: ProjectView; step: Extract<MenuStep, { kind: 'bulk' | 'bulk-move' }> }) {
  const { conn } = view.projectSource;
  const { painted } = view.visibleRows;
  const { bands } = view.groupBands;
  const { selectedIds, selecting, selectedSet } = view.rowSelection;
  const { requestBatchDelete } = view.selectionEvents;
  const { runBulk, goTo } = view.groupMenu;
  const { putAwaySession } = view.sessionFiling;
  const { archiveBulk, dropSessions } = view.bulkDrop;
  if (step.section !== selecting) return null;
  const choices = bands.filter((band) => band.id !== step.section);
  const hasSelection = selectedIds.length > 0;
  if (step.kind === 'bulk-move') return (
    <>
      <DropdownMenuItem title="Back" variant="back" onSelect={() => goTo({ kind: 'bulk', section: step.section })} />
      {choices.map((band) => (
        <DropdownMenuItem
          key={band.id}
          title={band.name}
          icon={<Swatch color={band.color} />}
          disabled={!hasSelection}
          onSelect={() => runBulk((ids) => void dropSessions(ids, band.id))}
        />
      ))}
    </>
  );
  return (
    <>
      <DropdownMenuItem
        title="Move to Space…"
        icon={<FolderPlusIcon className="size-3.5" />}
        isNavigation
        disabled={!hasSelection || choices.length === 0}
        onSelect={() => goTo({ kind: 'bulk-move', section: step.section })}
      />
      {step.section !== null && (
        <DropdownMenuItem
          title="Remove from Space"
          icon={<ProjectsIcon className="size-3.5" />}
          disabled={!hasSelection}
          onSelect={() => runBulk((ids) => void dropSessions(ids, null))}
        />
      )}
      <DropdownMenuItem
        title="Archive"
        icon={<ArchiveIcon className="size-3.5" />}
        disabled={!hasSelection || !putAwaySession || !painted.some((row) => selectedSet.has(row.id) && !sessionIsArchived(row))}
        onSelect={() => runBulk((ids) => void archiveBulk(ids))}
      />
      <DropdownMenuItem
        title="Delete"
        icon={<TrashIcon className="size-3.5" />}
        variant="destructive"
        disabled={!hasSelection}
        onSelect={() => runBulk((ids) => requestBatchDelete(ids, conn))}
      />
    </>
  );
}

function GroupListMenu({ view, step }: { view: ProjectView; step: Extract<MenuStep, { kind: 'root' | 'new' }> }) {
  const { project, root, conn, getClient } = view.projectSource;
  const { isGroupRevealed } = view.pageWindow;
  const { revealGroups } = view.groupPages;
  const { setMenu, typed, setTyped, failure, isBusy, goTo, attempt } = view.groupMenu;
  if (step.kind === 'root')
    return (
      <>
        <DropdownMenuItem
          title="New Private Space"
          icon={<NewGroupIcon className="size-3.5" />}
          onSelect={() => {
            setTyped('');
            goTo({ kind: 'new' });
          }}
        />
        <DropdownMenuItem
          title={isGroupRevealed ? 'Hide archived Private Spaces' : 'Show archived Private Spaces'}
          icon={<ArchiveIcon className="size-3.5" />}
          onSelect={() => {
            revealGroups(!isGroupRevealed);
            setMenu(null);
          }}
        />
        {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
      </>
    );
    return (
      <>
        <NameForm
          label="Private Space name"
          backLabel={newGroupReturn(step, project).label}
          onBack={() => goTo(newGroupReturn(step, project).back)}
          value={typed}
          commit="Create"
          isBusy={isBusy}
          onChange={setTyped}
          onCommit={() =>
            void attempt(
              () => getClient(conn).createSessionGroup(root, typed.trim()),
              newGroupReturn(step, project).next,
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
  const { failure, isBusy, goTo } = view.groupMenu;
  const { archiveAll } = view.groupActions;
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
      <DropdownMenuItem
        title={count > 0 ? 'Keep them' : 'Back'}
        icon={<ArchiveIcon className="size-3.5" />}
        disabled={isBusy}
        onSelect={() => goTo({ kind: 'project' })}
      />
      {count > 0 ? (
        <DropdownMenuItem
          title={isBusy ? 'Archiving...' : `Archive ${count} ${count === 1 ? 'session' : 'sessions'}`}
          variant="destructive"
          icon={<ArchiveIcon className="size-3.5" />}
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
  const { setSettingsTarget, menu, setMenu, setTyped, setIsRenamingProject, goTo } = view.groupMenu;
  const { groupView } = view.projectLayout;
  if (!menu) return null;
  return (
    <>
      <DropdownMenuItem {...projectItem} title="Back" variant="back" icon={<ChevronIcon className="rotate-180" />}
        onSelect={() => goTo({ kind: 'project' })} />
      <DropdownMenuSeparator className={COMPACT_MENU.separator} />
      {projectActions && group.projectId && (
        <>
          <DropdownMenuItem {...projectItem}
            title="Rename project"
            icon={<PencilIcon className="size-3.5" />}
            onSelect={() => {
              setMenu(null);
              setIsRenamingProject(true);
            }}
          />
          <DropdownMenuItem {...projectItem}
            title="Change folder"
            icon={<ProjectsIcon className="size-3.5" />}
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
      {groupView.isInProjectMenu && (
        <DropdownMenuItem {...projectItem}
          title="New Private Space"
          icon={<NewGroupIcon />}
          onSelect={() => {
            setTyped('');
            goTo({ kind: 'new', from: 'project' });
          }}
        />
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

// Ask only for an open menu. One row and one shelf give both archive totals.
function useArchives(view: ProjectView) {
  const { root, conn, getClient } = view.projectSource;
  const { isInProjectMenu } = view.projectLayout.groupView;
  const [archives, setArchives] = useState({ sessions: false, groups: false });
  useEffect(() => {
    const control = new AbortController();
    const { signal } = control;
    const window = { limit: 1, offset: 0 };
    async function read() {
      const api = getClient(conn);
      const page = await api.listProjectPage(root, 1, '', new Map(), signal, false, 'only', window, false, 1);
      if (signal.aborted) return;
      const wall = isInProjectMenu
        ? page.groupPage ?? await api.listSessionGroups(root, signal, 'only', window)
        : null;
      if (!signal.aborted) setArchives({ sessions: page.total > 0, groups: (wall?.total ?? 0) > 0 });
    }
    void read().catch(() => {
      // A failed read cannot establish that the archive is empty.
      if (!signal.aborted) setArchives({ sessions: true, groups: true });
    });
    return () => control.abort();
  }, [root, conn, getClient, isInProjectMenu]);
  return archives;
}

function ProjectMenu({ view }: { view: ProjectView }) {
  const { projectActions } = view.props;
  const { root, sessions, conn, rowActions, importSnapshot } = view.projectSource;
  const { isSessionRevealed, isSessionRevealing } = view.pageWindow;
  const { revealGroups, revealSessions } = view.groupPages;
  const { searching } = view.disclosure;
  const { listed } = view.selectionScope;
  const { setMenu, startSelectMode, failure, isBusy, goTo } = view.groupMenu;
  const { archiveAll } = view.groupActions;
  const { batch } = view.projectPicks;
  const { groupView } = view.projectLayout;
  const archives = useArchives(view);
  const showSessions = isSessionRevealed || archives.sessions;
  const showGroups = groupView.isInProjectMenu && archives.groups;
  const canArchive = rowActions.commands.archive && !isSessionRevealing &&
    (searching ? sessions.length : view.projectSource.tally.count) > 0;
  return (
    <>
      <DropdownMenuItem {...projectItem} title="Manage project" icon={<ProjectsIcon />} isNavigation
        onSelect={() => goTo({ kind: 'manage' })} />
      <DropdownMenuSeparator className={COMPACT_MENU.separator} />
      {listed.length > 0 && (
        <DropdownMenuItem {...projectItem}
          title="Select sessions"
          icon={<SelectIcon className="size-3.5" />}
          onSelect={() => startSelectMode(null)}
        />
      )}
      <DropdownMenuItem {...projectItem}
        title="Import snapshot"
        icon={<UploadIcon className="size-3.5" />}
        onSelect={() => {
          setMenu(null);
          importSnapshot(conn, root);
        }}
      />
      {(showSessions || showGroups) && <DropdownMenuSeparator className={COMPACT_MENU.separator} />}
      {showSessions && (
        <DropdownMenuItem {...projectItem}
          title={isSessionRevealed ? 'Hide archived sessions' : 'Show archived sessions'}
          icon={<ArchiveIcon className="size-3.5" />}
          onSelect={() => {
            revealSessions(!isSessionRevealed);
            setMenu(null);
          }}
        />
      )}
      {showGroups && (
        <DropdownMenuItem {...projectItem}
          title="Show archived Private Spaces"
          icon={<ArchiveIcon />}
          onSelect={() => {
            revealGroups(true);
            setMenu(null);
          }}
        />
      )}
      {(projectActions || canArchive) && (
        <DropdownMenuSeparator className={COMPACT_MENU.separator} />
      )}
      {canArchive && (
        <DropdownMenuItem {...projectItem}
          title={searching ? 'Archive all matches' : 'Archive all'}
          icon={<ArchiveIcon className="size-3.5" />}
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
          icon={<TrashIcon className="size-3.5" />}
          onSelect={() => goTo({ kind: 'drop-project' })}
        />
      )}
      {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
    </>
  );
}

function RemoveProjectMenu({ view }: { view: ProjectView }) {
  const { projectActions } = view.props;
  const { goTo } = view.groupMenu;
  const { batch, removePicked } = view.projectPicks;
  return (
    <>
      <DropdownMenuItem
        title={batch ? 'Keep them' : 'Keep the project'}
        icon={<ProjectsIcon className="size-3.5" />}
        onSelect={() => goTo({ kind: 'project' })}
      />
      {projectActions && (
        <DropdownMenuItem
          title="Delete"
          variant="destructive"
          icon={<TrashIcon className="size-3.5" />}
          onSelect={removePicked}
        />
      )}
    </>
  );
}

function GroupActionsMenu({ view, step }: { view: ProjectView; step: Extract<MenuStep, { kind: 'group' | 'delete' | 'colour' }> }) {
  const { root, conn, getClient, creating, onNewSession, importSnapshot, base } = view.projectSource;
  const { groupsRead, setGroupArchive } = view.groupPages;
  const { setGroups } = view.groupPages;
  const { bands } = view.groupBands;
  const { filed } = view.filedRows;
  const {
    setRenamingGroupId, setSettingsTarget, setMenu, startSelectMode, failure, goTo, attempt,
  } = view.groupMenu;
  const { deleteGroup } = view.groupActions;
  const band = bands.find((one) => one.id === step.id);
  // The group was deleted under the sheet, or by another client of the
  // machine: the step says so instead of offering verbs with nothing behind them.
  if (!band) return <DropdownMenuNote>That Space is gone.</DropdownMenuNote>;
  const here: MenuStep = { kind: 'group', id: band.id };
  const bandArchived = band.archived;
  // DELETING ASKS. A group is a folder to some people and a batch of work to
  // others, so both answers are offered and the destructive one is second, in
  // the app's red behind the bin. Like the verbs this step was chosen from, it
  // wears no band spelling the name the reader just pressed, and no sentence
  // under a title that already says what the row does.
  if (step.kind === 'delete') {
    const drop = (sessions: 'detach' | 'with-sessions') => deleteGroup(band.id, sessions);
    return (
      <>
        <DropdownMenuItem
          title="Keep its sessions"
          icon={<ProjectsIcon className="size-3.5" />}
          onSelect={() => drop('detach')}
        />
        <DropdownMenuItem
          title="Delete its sessions too"
          variant="destructive"
          icon={<TrashIcon className="size-3.5" />}
          onSelect={() => drop('with-sessions')}
        />
        {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
      </>
    );
  }
  // COLOUR IS A PALETTE, NOT A COLUMN. Eight named rows stood as tall as the
  // verbs above them and read as eight more of them; a tile says what it does
  // by BEING the colour, so the choice is two rows of four and the group's own
  // is the one wearing the accent frame (the pen strip in `AnnotationLayer`).
  // Nothing is titled over it, either: a strip of colours under the row that
  // asked for them needs no band spelling this group's name a third time, and
  // a tile both picks and returns, so the step keeps its own way out.
  if (step.kind === 'colour')
    return (
      <>
        <div
          role="group"
          aria-label={`Colour for ${band.name}`}
          className="grid grid-cols-4 justify-items-center gap-(--layout-xs) p-(--layout-sm)"
        >
          {GROUP_COLORS.map((color) => (
            <Button
              key={color}
              variant="plain"
              nativeClick
              // The palette tile gives the swatch room for a touch target.
              className="flex min-h-11 min-w-11 shrink-0 items-center justify-center mouse:min-h-9 mouse:min-w-9"
              type="button"
              aria-label={`${color[0].toUpperCase()}${color.slice(1)}`}
              aria-pressed={color === groupColor(band.color)}
              onClick={() =>
                void attempt(
                  () => getClient(conn).updateSessionGroup(band.id, { color }),
                  here,
                )
              }
            >
              <span
                className={`size-7 rounded-none border border-field-edge ${groupSwatch(color)} ${
                  color === groupColor(band.color) ? 'ring-2 ring-inset ring-accent' : ''
                }`}
              />
            </Button>
          ))}
        </div>
        {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
      </>
    );
  // A group starts its own sessions from the same menu as its other actions.
  return (
    <>
      {!bandArchived && (
        <DropdownMenuItem
          title="New session"
           icon={<NewSessionIcon className="size-3.5" />}
          disabled={creating?.at === creationKey(base, root, band.id)}
          onSelect={() => {
            setMenu(null);
            void onNewSession(conn, root, band.id);
          }}
        />
      )}
      <DropdownMenuItem
        title="Select sessions"
        icon={<SelectIcon className="size-3.5" />}
        disabled={!filed.byGroup.get(band.id)?.length}
        onSelect={() => startSelectMode(band.id)}
      />
      {!bandArchived && (
        <DropdownMenuItem
          title="Import snapshot"
          icon={<UploadIcon className="size-3.5" />}
          onSelect={() => {
            setMenu(null);
            importSnapshot(conn, root, band.id);
          }}
        />
      )}
      <DropdownMenuItem
        title="Rename Space"
        icon={<PencilIcon className="size-3.5" />}
        onSelect={() => {
          setMenu(null);
          setRenamingGroupId(band.id);
        }}
      />
      <DropdownMenuItem
        title="Choose colour"
        icon={<PaletteIcon className="size-3.5" />}
        onSelect={() => goTo({ kind: 'colour', id: band.id })}
      />
      <DropdownMenuItem
        title={bandArchived ? 'Unarchive Space' : 'Archive Space'}
        icon={<ArchiveIcon className="size-3.5" />}
        onSelect={() =>
          void attempt(async () => {
            const changed = await getClient(conn).updateSessionGroup(band.id, {
              archived: !bandArchived,
            });
            setGroups((current) =>
              current.map((group) => (group.id === changed.id ? changed : group)),
            );
            setGroupArchive({
              id: band.id,
              archived: !bandArchived,
              refresh: groupsRead + 1,
            });
          }, 'close')
        }
      />
      <DropdownMenuItem title="Settings" icon={<SettingsIcon className="size-3.5" />} onSelect={() => { setMenu(null); setSettingsTarget({ scope: 'group', target_id: band.id, label: band.name }); }} />
      <DropdownMenuItem
        title="Delete Space"
        variant="destructive"
        icon={<TrashIcon className="size-3.5" />}
        // An empty group, archived sessions included, has nothing to ask about (#361).
        onSelect={() =>
          band.count === 0
            ? deleteGroup(band.id, 'detach')
            : goTo({ kind: 'delete', id: band.id })
        }
      />
      {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
    </>
  );
}

function ProjectMenuItems({ view, step }: { view: ProjectView; step: MenuStep }) {
  switch (step.kind) {
    case 'bulk':
    case 'bulk-move':
      return <SelectionMenu view={view} step={step} />;
    case 'root':
    case 'new':
      return <GroupListMenu view={view} step={step} />;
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
      return <GroupActionsMenu view={view} step={step} />;
  }
}

export function ProjectActionsMenu({ view }: { view: ProjectView }) {
  const { project } = view.projectSource;
  const { bands } = view.groupBands;
  const { menu, setMenu, bulkMenu } = view.groupMenu;
  if (!menu) return null;
  return (
    <DropdownMenu open onOpenChange={() => setMenu(null)}>
      <DropdownMenuContent
        label={
          bulkMenu ? (bulkMenu.section === null ? 'Sessions' : bands.find((band) => band.id === bulkMenu.section)?.name ?? 'Private Space')
          : menu.step.kind === 'project' || fromProjectMenu(menu.step)
            ? project
            : `Private Spaces in ${project}`
        }
        at={menu.at}
      >
        <ProjectMenuItems view={view} step={menu.step} />
      </DropdownMenuContent>
    </DropdownMenu>
  );
}
