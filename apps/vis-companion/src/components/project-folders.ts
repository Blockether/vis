/** How many folders that hold projects the sheet offers as places to jump to. */
const PLACES_LIMIT = 4;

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

export interface Crumb {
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
