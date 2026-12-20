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
import type { BrowseEntry, BrowseListing } from '../lib/types';
import { cn } from '@/lib/utils';

// The crumb has extra touch reach inside the path field.
const FOLDER_CRUMB_CLASS =
  'relative max-w-40 shrink-0 truncate px-(--layout-hairline) transition-colors duration-150 after:absolute after:inset-x-0 after:-top-1.5 after:-bottom-1.5 after:content-[""] focus-visible:bg-hover focus-visible:outline-none motion-reduce:transition-none mouse:after:content-none';

/** How many crumbs stay on screen. A path too long for 390px elides from the LEFT. */
const CRUMB_TAIL = 3;

/** How many folders that hold projects the sheet offers as places to jump to. */
const PLACES_LIMIT = 4;

/**
 * The sheet's own leading edge, shared by its bands, its rows and its footer, so a
 * path and the folder it lists start at the same x.
 */
const SHEET_EDGE = 'px-(--layout-gutter)';

/** Text that starts like a path is a path; anything else filters the folder on screen. */
export function isPathQuery(query: string): boolean {
  return query.startsWith('~') || query.startsWith('/');
}

/** The longest folder name the sheet offers to create. */
const FOLDER_NAME_MAX = 64;

/** A name the sheet can create as ONE folder: no separator, no `.` or `..`, not too long. */
export function isFolderName(name: string): boolean {
  return (
    name.length > 0 &&
    name.length <= FOLDER_NAME_MAX &&
    !name.includes('/') &&
    name !== '.' &&
    name !== '..'
  );
}

interface Crumb {
  label: string;
  path: string;
}

/**
 * The path as taps: `~` is the machine's own home, and every ancestor is a way back
 * up. Split on the ABSOLUTE path and label it afterwards, so `~` can never be
 * mistaken for a folder actually called `~`.
 */
export function crumbsOf(path: string, home: string): Crumb[] {
  const inHome = path === home || path.startsWith(`${home}/`);
  const rest = (inHome ? path.slice(home.length) : path).split('/').filter(Boolean);
  const crumbs: Crumb[] = inHome ? [{ label: '~', path: home }] : [{ label: '/', path: '/' }];
  let at = inHome ? home : '';
  for (const part of rest) {
    at = `${at}/${part}`;
    crumbs.push({ label: part, path: at });
  }
  return crumbs;
}

/** The path a human reads: the machine's home is `~`, because it is not this phone's. */
export function homeify(path: string, home: string): string {
  if (!home) return path;
  if (path === home) return '~';
  return path.startsWith(`${home}/`) ? `~${path.slice(home.length)}` : path;
}

/** A path that names the folder ITSELF rather than its parent. `/` is already one. */
/** What a typed path is asking for: the folder to LIST, and the leaf to match in it. */
export function splitTyped(typed: string): { dir: string; leaf: string } {
  const cut = typed.lastIndexOf('/');
  if (cut < 0) return { dir: typed, leaf: '' };
  return { dir: typed.slice(0, cut) || '/', leaf: typed.slice(cut + 1) };
}

/**
 * Where browsing OPENS: one level above the machine's current project, never inside
 * it. A project's siblings are the folders you are actually looking for — the next
 * checkout, the next worktree — and they live in `../`, so opening on the project
 * itself listed its own `src/` and made every add start with a tap on `‹` first.
 * A root (or nothing) stays where it is: `/` has no `..`.
 */
export function startingDir(startAt: string | null): string | null {
  if (!startAt) return null;
  const cut = startAt.replace(/\/+$/, '').lastIndexOf('/');
  if (cut < 0) return startAt;
  return startAt.slice(0, cut) || '/';
}


/** The fact beside a folder's name: only that it is empty. */
/** The folder did not answer in time, as while macOS waits for a person to allow access. */
function isHeld(entry: BrowseEntry): boolean {
  return entry.access === 'pending';
}

/** A folder known to hold nothing; a held folder is not known empty. */
function isEmpty(entry: BrowseEntry): boolean {
  return !isHeld(entry) && entry.entry_count === 0;
}

/** Names the folders that macOS holds, and the two ways to let the gateway read them. */
function PendingNotice({ entries, label }: { entries: BrowseEntry[]; label: string }) {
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

function entryMeta(entry: BrowseEntry): string | undefined {
  if (isHeld(entry)) return 'waiting for macOS';
  return entry.entry_count === 0 ? 'empty' : undefined;
}

/**
 * Folders that already hold this machine's projects, as places to jump to. The next
 * checkout usually lives beside the last one, so its parent is the useful place.
 */
export function projectPlaces(knownRoots: Set<string>, here: string): [string, number][] {
  const counts = new Map<string, number>();
  for (const root of knownRoots) {
    const place = startingDir(root);
    if (place && place !== root) counts.set(place, (counts.get(place) ?? 0) + 1);
  }
  return [...counts]
    .filter(([place]) => place !== here)
    .sort(([a], [b]) => a.localeCompare(b))
    .slice(0, PLACES_LIMIT);
}

/**
 * The last listing of each folder, per machine, for this app's life. Reopening the
 * sheet or stepping back into a folder shows its rows at once, and a fresh read
 * replaces them quietly. Before this, every open waited on `GET /v1/fs` again.
 */
const LISTINGS = new WeakMap<GatewayClient, Map<string, BrowseListing>>();

/** How soon a listing with folders still waiting for macOS is read again. */
export const PENDING_RETRY_MS = 3000;

/** The remembered listing for a folder as asked (`~/code`) or as resolved. */
function cachedListing(client: GatewayClient, path: string): BrowseListing | null {
  return LISTINGS.get(client)?.get(path.replace(/(.)\/+$/, '$1')) ?? null;
}

/** Remember a listing under the path that asked for it and under its own path. */
function rememberListing(client: GatewayClient, asked: string, rows: BrowseListing): void {
  let byPath = LISTINGS.get(client);
  if (!byPath) LISTINGS.set(client, (byPath = new Map()));
  for (const key of [asked, rows.path, homeify(rows.path, rows.home)]) {
    byPath.set(key.replace(/(.)\/+$/, '$1'), rows);
  }
}

/**
 * The listing of `wanted` on this machine. A remembered listing shows at once and is
 * read again once per opening. A typed path waits a moment before it asks, unless
 * its folder is already remembered.
 */
function useFolderListing(client: GatewayClient, wanted: string, isTyping: boolean) {
  const [read, setRead] = useState<BrowseListing | null>(null);
  // The folder read fresh in THIS opening; a remembered listing still gets one read.
  const [freshFor, setFreshFor] = useState<string | null>(null);
  const [error, setError] = useState<string | null>(null);
  const [busy, setBusy] = useState(false);
  const remembered = cachedListing(client, wanted);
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
          rememberListing(client, wanted, rows);
          setRead(rows);
          setFreshFor(rows.path);
          setError(null);
        })
        .catch((cause: unknown) => {
          if (controller.signal.aborted) return;
          setError((cause as Error).message);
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
  return { listing, settled, busy, error };
}

/** What the sheet is for, as its band, its way out and its commit verbs say it. */
const WORDS = {
  add: { title: 'New project', close: 'new project', use: 'Use project', create: 'Create project' },
  move: { title: 'Change folder', close: 'change folder', use: 'Move here', create: 'Create and move' },
  pick: { title: 'Choose folder', close: 'choose folder', use: 'Use folder', create: 'Create folder' },
} as const;

export function ProjectFolderSheet({
  label,
  mode,
  at,
  client,
  startAt,
  knownRoots,
  onCancel,
  onChoose,
}: {
  /** The machine whose files these are — the title says it, so no row has to. */
  label: string;
  /**
   * `add` makes the chosen folder a project; `move` gives an existing project that folder.
   * `pick` only answers a folder, for a settings field such as a session root.
   */
  mode: 'add' | 'move' | 'pick';
  /** Where the panel hangs from `sm:` up — the control that opened it. */
  at: MenuPosition | null;
  client: GatewayClient;
  /** Where browsing opens: the project's own folder, the machine's current one, or home. */
  startAt: string | null;
  /** Roots this machine already has as projects, so the common case is recognised. */
  knownRoots: Set<string>;
  onCancel: () => void;
  onChoose: (root: string) => void | Promise<void>;
}) {
  const words = WORDS[mode];
  const [dir, setDir] = useState(() => startingDir(startAt) ?? '~');
  // The one field's text: a filter for the folder on screen, or a path (see `isPathQuery`).
  const [query, setQuery] = useState('');
  const [isGitOnly, setGitOnly] = useState(false);
  const [isEmptyHidden, setEmptyHidden] = useState(true);
  const [saving, setSaving] = useState(false);

  const typedSplit = isPathQuery(query) ? splitTyped(query) : null;

  // One read path for both kinds of text: the directory being listed is a value, and a
  // typed path just moves it. A filter keystroke must not re-ask the gateway.
  const wanted = typedSplit ? typedSplit.dir : dir;
  const { listing, settled, busy, error: readError } = useFolderListing(client, wanted, typedSplit !== null);
  const [chooseError, setError] = useState<string | null>(null);
  const error = chooseError ?? readError;

  const {
    home, here, crumbs, shown, rows, repos, others, places, isPlacesShown,
    exact, target, alreadyProject, createName, isCreatable, createdPath, isEnterCreate,
  } = folderChoices(listing, settled, knownRoots, typedSplit, query, isGitOnly, isEmptyHidden);

  const choose = useCallback(
    async (pick: () => Promise<string>) => {
      setSaving(true);
      try {
        await onChoose(await pick());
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
    if (!isCreatable || saving) return;
    void choose(async () => (await client.createDirectory(here, createName)).path);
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

  const fieldRef = useRef<HTMLInputElement>(null);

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
    if (event.key === 'Backspace' && query === '' && listing?.parent) {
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

  const row = (entry: BrowseEntry) => (
    <DropdownMenuItem
      key={entry.path}
      icon={<ProjectsIcon className="size-4" />}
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
        holdField, fieldRef, query, typedSplit, setQuery, onFieldKey, crumbs, shown, enter, isCreatable,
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
  listing: BrowseListing | null,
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
  holdField, fieldRef, query, typedSplit, setQuery, onFieldKey, crumbs, shown, enter, isCreatable,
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
      className="flex shrink-0 flex-col gap-(--layout-gap) border-b border-edge-strong bg-panel-2 py-(--layout-sm)"
      onMouseDown={holdField}
    >
      <SearchInput
        ref={fieldRef}
        type="text"
        value={query}
        aria-label="Filter folders or type a path"
        placeholder={typedSplit ? undefined : 'Folder or path'}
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
            <FolderPlusIcon className="size-3.5" />
            Create
          </Button>
        )}
      </SearchInput>
      <div className="rail-list-row">
        <Toggle pressed={isGitOnly} onClick={() => setGitOnly(!isGitOnly)}>
          Git only
        </Toggle>
        <Toggle pressed={isEmptyHidden} onClick={() => setEmptyHidden(!isEmptyHidden)}>
          Hide empty
        </Toggle>
      </div>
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
  listing: BrowseListing | null;
  label: string;
  isPlacesShown: boolean;
  places: [string, number][];
  home: string;
  enter: (path: string) => void;
  repos: BrowseEntry[];
  row: (entry: BrowseEntry) => React.JSX.Element;
  others: BrowseEntry[];
  rows: BrowseEntry[];
  query: string;
}) {
  return (
    <div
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
                  icon={<ProjectsIcon className="size-4" />}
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
  rows: BrowseEntry[];
  listing: BrowseListing | null;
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
