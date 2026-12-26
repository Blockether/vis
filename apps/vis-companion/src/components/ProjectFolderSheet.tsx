/**
 * Choose a project folder on ONE machine: browse, create, and pick it.
 *
 * The same sheet adds a project (`add`) and gives an existing project another folder
 * (`move`). The machine's projects themselves are managed from each project's own menu.
 *
 * A machine owns its projects, so the only thing that knows which folders exist is
 * the machine: every row here comes from `GET /v1/fs` on that gateway. The sheet
 * commits a FOLDER and lets the gateway decide what that folder is (a repo or not),
 * which is why there is no "is this a git project?" question anywhere in it.
 *
 * One field says where you are AND what you look for. The crumbs lead the field and
 * the text after them filters that folder, so the place and the search read as one
 * path (`~/code/vis…`). Text that starts with `~` or `/` is a path instead. This
 * replaced a crumb bar over a separate search box, where the reader could not tell
 * which folder the search looked in.
 *
 * A new folder is the same text: a name that no folder here has shows one
 * `Create` button in the field. There is no separate mode, second field or undo for it.
 *
 * NOTHING in here paints its own box. It is `AnchoredPanel` + `MenuHeading` +
 * `MenuItem`, so it stays the app's anchored dialog on every width, never a sheet
 * that slides up from the bottom.
 */
import { useCallback, useEffect, useRef, useState, type KeyboardEvent, type MouseEvent } from 'react';
import { Button } from '@/components/ui/button';
import { Spinner } from '@/components/ui/spinner';
import { Text } from '@/components/ui/text';
import { Toggle } from '@/components/ui/toggle';
import { Alert } from '@/components/ui/alert';
import { DropdownMenuLabel, DropdownMenuItem, DropdownMenuNote } from '@/components/ui/dropdown-menu';
import { Popover, PopoverContent } from '@/components/ui/popover';
import type { MenuPosition } from '../lib/anchored-menu';
import { SearchInput } from './ui/search-input';
import { FolderPlusIcon, ProjectsIcon } from './icons';
import type { GatewayClient } from '../lib/gateway';
import { shellHost } from '../lib/host';
import type { FsEntry, FsListing } from '@/lib/wire.generated';
import { cn } from '@/lib/utils';
import {
  isPathQuery, isFolderName, type Crumb, crumbsOf, homeify, splitTyped, startingDir,
  projectPlaces,
} from './project-folders';

// The crumb has extra touch reach inside the path field.
const FOLDER_CRUMB_CLASS =
  'relative max-w-40 shrink-0 truncate px-(--layout-hairline) transition-colors duration-150 after:absolute after:inset-x-0 after:-top-1.5 after:-bottom-1.5 after:content-[""] focus-visible:bg-hover focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-accent-edge motion-reduce:transition-none mouse:after:content-none';

/** How many crumbs stay on screen. A path too long for 390px elides from the LEFT. */
const CRUMB_TAIL = 3;

/**
 * The sheet's own leading edge, shared by its bands, its rows and its footer, so a
 * path and the folder it lists start at the same x.
 */
const SHEET_EDGE = 'px-(--layout-gutter)';


/** The fact beside a folder's name: only that it is empty. */
/** The folder did not answer in time, as while macOS waits for a person to allow access. */
function isHeld(entry: FsEntry): boolean {
  return entry.access === 'pending';
}

/** A folder known to hold nothing; a held folder is not known empty. */
function isEmpty(entry: FsEntry): boolean {
  return !isHeld(entry) && entry.entry_count === 0;
}

/** Names the folders that macOS holds, and the two ways to let the gateway read them. */
function PendingNotice({ entries, label }: { entries: FsEntry[]; label: string }) {
  const held = entries.filter(isHeld);
  if (held.length === 0) return null;
  return (
    <Alert variant="warning" className={`border-x-0 border-t-0 ${SHEET_EDGE}`}>
      <span className="block emphasis-strong">macOS asks for access on {label}</span>
      {held.map((entry) => entry.name).join(', ')} wait for Allow on that Mac. Or grant vis-agent Full Disk
      Access in System Settings.
    </Alert>
  );
}

function entryMeta(entry: FsEntry): string | undefined {
  if (isHeld(entry)) return 'waiting for macOS';
  return entry.entry_count === 0 ? 'empty' : undefined;
}

/** How soon a listing with folders still waiting for macOS is read again. */
export const PENDING_RETRY_MS = 3000;

function folderKey(path: string) {
  return path.replace(/(.)\/+$/, '$1');
}

// The client can outlive a permission change. Only remember folders while
// this sheet is open so going back is fast without exposing a prior listing.
type FolderClient = Pick<GatewayClient, 'browse'> & Partial<Pick<GatewayClient, 'createDirectory'>>;

function useFolderListing(client: FolderClient, wanted: string, isTyping: boolean) {
  const [folders, setFolders] = useState(() => new Map<string, FsListing>());
  const [read, setRead] = useState<FsListing | null>(null);
  // The folder read fresh in THIS opening; a remembered listing still gets one read.
  const [freshFor, setFreshFor] = useState<string | null>(null);
  const [failure, setFailure] = useState<{ path: string; message: string } | null>(null);
  const [busy, setBusy] = useState(false);
  const remembered = folders.get(folderKey(wanted));
  const listing = remembered ?? read;
  // `~/vis/` names the very folder already on screen, so the fetch is skipped and the
  // rows never move.
  const settled =
    listing !== null && (wanted === listing.path || wanted === homeify(listing.path, listing.home));
  const isFresh = settled && freshFor === listing.path;
  const delay = isTyping && !remembered ? 180 : 0;
  useEffect(() => {
    if (isFresh) return;
    const controller = new AbortController();
    const timer = window.setTimeout(() => {
      setBusy(true);
      void client
        .browse(wanted, controller.signal)
        .then((rows) => {
          if (controller.signal.aborted) return;
          if (!rows || typeof rows.path !== 'string' || !rows.path || typeof rows.home !== 'string' || !Array.isArray(rows.entries)) {
            throw new Error('Invalid folder listing');
          }
          setFolders(previous => {
            const next = new Map(previous);
            for (const key of [wanted, rows.path, homeify(rows.path, rows.home)]) {
              next.set(folderKey(key), rows);
            }
            return next;
          });
          setRead(rows);
          setFreshFor(rows.path);
          setFailure(null);
        })
        .catch((cause: unknown) => {
          if (controller.signal.aborted) return;
          // A failed refresh invalidates cached aliases. A new path can be
          // denied while the current home listing is still valid.
          setFolders(previous => previous.has(folderKey(wanted)) ? new Map() : previous);
          setRead(null);
          setFreshFor(null);
          setFailure({ path: wanted, message: (cause as Error).message });
        })
        .finally(() => {
          if (!controller.signal.aborted) setBusy(false);
        });
    }, delay);
    return () => {
      window.clearTimeout(timer);
      controller.abort();
    };
  }, [client, wanted, isFresh, delay]);
  // A folder that macOS holds for a privacy prompt answers once a person allows it,
  // so a listing with pending rows is read again until none is left.
  const isPending = isFresh && !!listing?.entries.some((entry) => entry.access === 'pending');
  useEffect(() => {
    if (!isPending) return;
    const timer = window.setTimeout(() => setFreshFor(null), PENDING_RETRY_MS);
    return () => window.clearTimeout(timer);
  }, [isPending]);
  const error = failure?.path === wanted ? failure.message : null;
  return { listing, settled, busy, error };
}

/** What the sheet is for, as its band, its way out and its commit verbs say it. */
const WORDS = {
  add: { title: 'New project', close: 'new project', use: 'Use project', create: 'Create project' },
  move: { title: 'Change folder', close: 'change folder', use: 'Move here', create: 'Create and move' },
  pick: { title: 'Choose folder', close: 'choose folder', use: 'Use folder', create: 'Create folder' },
} as const;

type FolderProps = {
  /** The machine whose files these are — the title says it, so no row has to. */
  label: string;
  /**
   * `add` makes the chosen folder a project; `move` gives an existing project that folder.
   * `pick` only answers a folder, for a settings field such as a session root.
   */
  mode: 'add' | 'move' | 'pick';
  /** Where the panel hangs from `sm:` up — the control that opened it. */
  at: MenuPosition | null;
  client: FolderClient;
  /** Where browsing opens: the project's own folder, the machine's current one, or home. */
  startAt: string | null;
  /** Roots this machine already has as projects, so the common case is recognised. */
  knownRoots: Set<string>;
  onCancel: () => void;
  onChoose: (root: string) => void | Promise<void>;
};

export function ProjectFolderSheet(props: FolderProps) {
  const [scope, setScope] = useState({ client: props.client, key: 0 });
  if (scope.client !== props.client) {
    setScope({ client: props.client, key: scope.key + 1 });
    return null;
  }
  return <FolderBrowser key={scope.key} {...props} />;
}

function FolderBrowser({
  label,
  mode,
  at,
  client,
  startAt,
  knownRoots,
  onCancel,
  onChoose,
}: FolderProps) {
  const words = WORDS[mode];
  const [dir, setDir] = useState(() => startingDir(startAt) ?? '~');
  // The one field's text: a filter for the folder on screen, or a path (see `isPathQuery`).
  const [query, setQuery] = useState('');
  const [isGitOnly, setGitOnly] = useState(false);
  const [isEmptyHidden, setEmptyHidden] = useState(true);
  const [saving, setSaving] = useState(false);

  const scoped = !client.createDirectory;
  const typedSplit = !scoped && isPathQuery(query) ? splitTyped(query) : null;

  // One read path for both kinds of text: the directory being listed is a value, and a
  // typed path just moves it. A filter keystroke must not re-ask the gateway.
  const wanted = typedSplit ? typedSplit.dir : dir;
  const { listing, settled, busy, error: readError } = useFolderListing(client, wanted, typedSplit !== null);
  const [chooseError, setError] = useState<string | null>(null);
  const error = chooseError ?? readError;

  const {
    home, here, crumbs, shown, rows, repos, others, places, isPlacesShown,
    exact, target: folder, alreadyProject, createName, isCreatable: canCreate, createdPath, isEnterCreate,
  } = folderChoices(listing, settled, knownRoots, typedSplit, query, isGitOnly, isEmptyHidden);

  const target = scoped && (!settled || folder === '/' || query.trim()) ? '' : folder;
  const isCreatable = !scoped && canCreate;

  const fieldRef = useRef<HTMLInputElement>(null);
  const choose = useCallback(
    async (pick: () => Promise<string>) => {
      setSaving(true);
      try {
        const path = await pick();
        // Closing the sheet or switching clients detaches this opening's field.
        if (fieldRef.current) await onChoose(path);
      } catch (cause) {
        setError((cause as Error).message);
        setSaving(false);
      }
    },
    [onChoose],
  );

  const commit = () => {
    if (!target || alreadyProject || saving) return;
    void choose(async () => target);
  };

  const create = () => {
    if (!isCreatable || saving || !client.createDirectory) return;
    const mkdir = client.createDirectory.bind(client);
    void choose(async () => (await mkdir(here, createName)).path);
  };

  const enter = useCallback((path: string) => {
    setQuery('');
    setDir(path);
  }, []);

  useEffect(() => {
    const onKey = (event: globalThis.KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      onCancel();
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [onCancel]);

  // The sheet opens ready to type in, like a new session's composer: only where a
  // keyboard is already on screen, because on a phone the focus raises the virtual one.
  useEffect(() => {
    if (shellHost() === 'native' || window.matchMedia?.('(pointer: coarse)').matches) return;
    fieldRef.current?.focus({ preventScroll: true });
  }, []);

  // A press on a crumb, a chip or a folder keeps the caret in the field, so the next
  // keystroke filters the folder that the press opened.
  const holdField = (event: MouseEvent<HTMLDivElement>) => {
    if (event.target instanceof Element && event.target.closest('button')) event.preventDefault();
  };

  // The field's keys: Backspace on an empty field goes up one folder. Enter opens the
  // folder that the text names or matches first; with no such folder it creates the
  // name, and a typed path with no name commits the folder it lists.
  const onFieldKey = (event: KeyboardEvent<HTMLInputElement>) => {
    if (event.key === 'Backspace' && query === '' && crumbs.length > 1 && listing?.parent) {
      event.preventDefault();
      enter(listing.parent);
      return;
    }
    if (event.key !== 'Enter') return;
    const first = typedSplit ? exact : (repos[0] ?? others[0]);
    if (first && (typedSplit || query.trim())) enter(first.path);
    else if (isCreatable) create();
    else if (typedSplit) commit();
  };

  const row = (entry: FsEntry) => (
    <DropdownMenuItem
      key={entry.path}
      icon={<ProjectsIcon className="size-(--vis-icon-row)" />}
      title={`${entry.name}/`}
      meta={entryMeta(entry)}
      badge={knownRoots.has(entry.path) ? 'project' : undefined}
      isNavigation={!isHeld(entry)}
      // Opening a held folder would wait on the same prompt.
      disabled={isHeld(entry)}
      onSelect={() => enter(entry.path)}
    />
  );

  return (
    <Popover open onOpenChange={onCancel}>
    <PopoverContent
      size="browse"
      role="dialog"
      label={`${words.title} on ${label}`}
      at={at}
    >
      {/* Only `move` has a band: it names which project changes folder. `add` opens
          from the machine's own "New project" control, and a `pick` hangs from the
          field it fills, so neither repeats a title. Escape and the scrim close them;
          the machine stays in the panel's `aria-label`. */}
      {mode === 'move' && (
        <DropdownMenuLabel
          onClose={onCancel}
          closeLabel={`Close ${words.close} on ${label}`}
        >
          {words.title}
        </DropdownMenuLabel>
      )}

      <FolderSearch {...{
        holdField, fieldRef, query, typedSplit, setQuery, onFieldKey, crumbs, shown, enter, isCreatable, scoped,
        isEnterCreate, words, createdPath, saving, create, isGitOnly, setGitOnly, isEmptyHidden,
        setEmptyHidden,
      }} />

      {/* The last row drops its rule so it cannot double the footer's top edge. */}
      <FolderResults {...{
        holdField, error, busy, listing, label, isPlacesShown, places, home, enter, repos, row, others,
        rows, query,
      }} />

      {/* The commit stands in the panel's own footer, outside the scrolling list, so it
          stays on screen while the rows scroll and above a raised keyboard. */}
      <footer className={`shrink-0 border-t border-edge-strong bg-panel py-(--layout-sm) ${SHEET_EDGE}`}>
        <Button
          className="flex w-full min-w-0 items-center justify-center gap-(--layout-compact)"
          disabled={saving || !target || alreadyProject}
          onClick={commit}
        >
          {alreadyProject ? (
            'Already a project'
          ) : (
            <>
              <span className="shrink-0">{words.use}</span>{' '}
              <span className="min-w-0 emphasis-regular [overflow-wrap:anywhere]">{homeify(target, home)}</span>
            </>
          )}
        </Button>
      </footer>
    </PopoverContent>
    </Popover>
  );
}

function folderChoices(
  listing: FsListing | null,
  settled: boolean,
  knownRoots: Set<string>,
  typedSplit: ReturnType<typeof splitTyped> | null,
  query: string,
  isGitOnly: boolean,
  isEmptyHidden: boolean,
) {
  const home = listing?.home ?? '';
  const here = listing?.path ?? '';
  const crumbs = here ? crumbsOf(here, home) : [];
  const shown = crumbs.slice(-CRUMB_TAIL);

  // A typed path narrows by the start of the leaf; a filter matches anywhere in the name.
  // The chips apply to both. The React Compiler memoizes this, so it takes no `useMemo`.
  const pathLeaf = typedSplit ? typedSplit.leaf.toLowerCase() : null;
  const needle = pathLeaf === null ? query.trim().toLowerCase() : '';
  const rows = (listing?.entries ?? []).filter(
    (entry) =>
      (!pathLeaf || entry.name.toLowerCase().startsWith(pathLeaf)) &&
      (!needle || entry.name.toLowerCase().includes(needle)) &&
      (!isGitOnly || entry.is_repo) &&
      (!isEmptyHidden || !isEmpty(entry)),
  );
  const repos = rows.filter((entry) => entry.is_repo);
  const others = rows.filter((entry) => !entry.is_repo);
  const places = projectPlaces(knownRoots, here);
  const isPlacesShown = query === '' && !isGitOnly && places.length > 0 && !!listing;

  // A typed path that NAMES a folder commits that folder, not the parent being listed.
  const exact = typedSplit?.leaf
    ? (rows.find((entry) => entry.name.toLowerCase() === typedSplit.leaf.toLowerCase()) ?? null)
    : null;
  const target = exact?.path ?? here;

  const alreadyProject = !!target && knownRoots.has(target);

  // A name that no folder here has can become one. The check reads every folder in the
  // listing, not only the rows the chips leave, so a hidden empty folder is never offered
  // again. A folder inside a known project is not offered, like the commit.
  const createName = typedSplit ? typedSplit.leaf : query.trim();
  const isCreatable =
    settled &&
    !!here &&
    !knownRoots.has(here) &&
    isFolderName(createName) &&
    !(listing?.entries ?? []).some((entry) => entry.name.toLowerCase() === createName.toLowerCase());
  const createdPath = `${homeify(here, home).replace(/\/$/, '')}/${createName}`;
  // Enter opens a folder before it creates one (see `onFieldKey`).
  const isEnterCreate = isCreatable && (typedSplit !== null || rows.length === 0);

  return {
    home, here, crumbs, shown, rows, repos, others, places, isPlacesShown,
    exact, target, alreadyProject, createName, isCreatable, createdPath, isEnterCreate,
  };
}

function FolderSearch({
  holdField, fieldRef, query, typedSplit, setQuery, onFieldKey, crumbs, shown, enter, isCreatable, scoped,
  isEnterCreate, words, createdPath, saving, create, isGitOnly, setGitOnly, isEmptyHidden,
  setEmptyHidden,
}: {
  holdField: (event: MouseEvent<HTMLDivElement>) => void;
  fieldRef: React.RefObject<HTMLInputElement | null>;
  query: string;
  typedSplit: { dir: string; leaf: string; } | null;
  setQuery: React.Dispatch<React.SetStateAction<string>>;
  onFieldKey: (event: KeyboardEvent<HTMLInputElement>) => void;
  crumbs: Crumb[];
  shown: Crumb[];
  enter: (path: string) => void;
  isCreatable: boolean;
  scoped: boolean;
  isEnterCreate: boolean;
  words: (typeof WORDS)[keyof typeof WORDS];
  createdPath: string;
  saving: boolean;
  create: () => void;
  isGitOnly: boolean;
  setGitOnly: React.Dispatch<React.SetStateAction<boolean>>;
  isEmptyHidden: boolean;
  setEmptyHidden: React.Dispatch<React.SetStateAction<boolean>>;
}) {
  return (
    <div
      role="group"
      aria-label="Folder search and filters"
      className="flex shrink-0 flex-col gap-(--layout-gap) border-b border-edge-strong bg-panel-2 py-(--layout-sm)"
      onMouseDown={holdField}
    >
      <SearchInput
        ref={fieldRef}
        type="text"
        value={query}
        aria-label={scoped ? 'Filter folders' : 'Filter folders or type a path'}
        placeholder={scoped ? 'Filter folders' : typedSplit ? undefined : 'Folder or path'}
        onChange={(event) => setQuery(event.target.value)}
        onClear={() => setQuery('')}
        onKeyDown={onFieldKey}
        breadcrumbs={!typedSplit && (
          <span className="flex min-w-0 shrink items-center overflow-hidden">
            {crumbs.length > shown.length && (
              <span className="shrink-0 text-dialog-hint" aria-hidden>
                …/
              </span>
            )}
            {shown.map((crumb, index) => {
              const isHere = index === shown.length - 1;
              return (
                <span key={crumb.path} className="flex min-w-0 shrink-0 items-center">
                  <Button
                    variant="plain"
                    nativeClick
                    // The current location stays in the path with stronger ink.
                    className={cn(FOLDER_CRUMB_CLASS, isHere ? 'text-white' : 'text-accent-ink mouse:hover:text-white')}
                    type="button"
                    disabled={isHere}
                    aria-current={isHere ? 'location' : undefined}
                    onClick={() => enter(crumb.path)}
                  >
                    {crumb.label}
                  </Button>
                  {crumb.label !== '/' && (
                    <span className="text-dialog-hint" aria-hidden>
                      /
                    </span>
                  )}
                </span>
              );
            })}
          </span>
        )}
      >
        {/* The new folder is the field's own text, so its verb stands in the field. It
            wears the primary face when Enter creates too, and an exact name never
            offers a copy. */}
        {isCreatable && (
          <Button
            size="inline"
            variant={isEnterCreate ? 'default' : 'outline'}
            className="ml-(--layout-xs) shrink-0 gap-(--layout-xs)"
            aria-label={`${words.create} ${createdPath}`}
            title={`${words.create} ${createdPath}`}
            disabled={saving}
            onClick={create}
          >
            <FolderPlusIcon className="size-(--vis-icon-row)" />
            Create
          </Button>
        )}
      </SearchInput>
      {!scoped && <div className="rail-list-row">
        <Toggle pressed={isGitOnly} onClick={() => setGitOnly(!isGitOnly)}>
          Git only
        </Toggle>
        <Toggle pressed={isEmptyHidden} onClick={() => setEmptyHidden(!isEmptyHidden)}>
          Hide empty
        </Toggle>
      </div>}
    </div>
  );
}

function FolderResults({
  holdField, error, busy, listing, label, isPlacesShown, places, home, enter, repos, row, others,
  rows, query,
}: {
  holdField: (event: MouseEvent<HTMLDivElement>) => void;
  error: string | null;
  busy: boolean;
  listing: FsListing | null;
  label: string;
  isPlacesShown: boolean;
  places: [string, number][];
  home: string;
  enter: (path: string) => void;
  repos: FsEntry[];
  row: (entry: FsEntry) => React.JSX.Element;
  others: FsEntry[];
  rows: FsEntry[];
  query: string;
}) {
  return (
    <div
      role="group"
      aria-label="Folder results"
      className="min-h-0 flex-1 touch-pan-y overflow-y-auto overscroll-contain [&>*:last-child]:border-b-0 [&>div>*:last-child]:border-b-0"
      onMouseDown={holdField}
    >
      {error ? (
        <Text as="p" variant="description" ink="inherit" className={`py-(--layout-md) text-err ${SHEET_EDGE}`}>{error}</Text>
      ) : busy && !listing ? (
        <DropdownMenuNote>
          <Spinner variant="accent" />
          Reading folders...
        </DropdownMenuNote>
      ) : (
        <div>
          <PendingNotice entries={listing?.entries ?? []} label={label} />
          {isPlacesShown && (
            <>
              <DropdownMenuLabel variant="muted">Places</DropdownMenuLabel>
              {places.map(([place, count]) => (
                <DropdownMenuItem
                  key={place}
                  icon={<ProjectsIcon className="size-(--vis-icon-row)" />}
                  title={`${homeify(place, home).replace(/\/$/, '')}/`}
                  meta={`${count} ${count === 1 ? 'project' : 'projects'}`}
                  isNavigation
                  onSelect={() => enter(place)}
                />
              ))}
            </>
          )}
          {repos.length > 0 && (
            <>
              <DropdownMenuLabel variant="muted">Git repos</DropdownMenuLabel>
              {repos.map(row)}
            </>
          )}
          {others.length > 0 && (
            <>
              <DropdownMenuLabel variant="muted">Other folders</DropdownMenuLabel>
              {others.map(row)}
            </>
          )}
          <EmptyFolder {...{ rows, listing, query }} />
        </div>
      )}
      {listing?.is_truncated && (
        <DropdownMenuNote>List is incomplete. Type the folder path.</DropdownMenuNote>
      )}
    </div>
  );
}

function EmptyFolder({ rows, listing, query }: {
  rows: FsEntry[];
  listing: FsListing | null;
  query: string;
}) {
  return (
    <>
      {rows.length === 0 && (
        <DropdownMenuNote>
          {(listing?.entries ?? []).length === 0
            ? 'No folders in here.'
            : query.trim()
              ? 'No folder here matches that.'
              : 'No folders match these filters.'}
        </DropdownMenuNote>
      )}
    </>
  );
}
