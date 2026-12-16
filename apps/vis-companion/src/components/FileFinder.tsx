import { useVisitState } from '../lib/review-memory';
import { useEffect, useLayoutEffect, useMemo, useRef } from 'react';
import type { GatewayClient } from '../lib/gateway';
import type { FileSuggestion } from '../lib/types';
import { ChevronIcon, CircleSlashIcon, CollapseAllIcon, ExpandAllIcon, FileTreeIcon, FileTypeIcon, FolderIcon, RefreshIcon, VisibilityIcon } from './icons';
import { Button } from './ui/button';
import { Input } from './ui/input';

const TREE_LIMIT = 1000;
const toggleClass = 'aria-expanded:bg-accent aria-expanded:text-accent-foreground aria-expanded:enabled:hover:text-accent-foreground';
const rowClass = 'flex min-h-8 w-full items-center gap-1.5 rounded-md px-2 text-left hover:bg-hover focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-accent mouse:min-h-6';

const badges = new Map([
  ['untracked', ['U', 'Untracked', 'text-ok']],
  ['added', ['A', 'Added', 'text-ok']],
  ['modified', ['M', 'Modified', 'text-warn']],
  ['conflicted', ['!', 'Conflicted', 'text-err']],
  ['ignored', ['', 'Ignored', 'text-dialog-hint']],
]);

function GitBadge({ status }: { status?: string }) {
  const badge = status && badges.get(status);
  if (!badge) return null;
  const [mark, label, color] = badge;
  return (
    <span role="img" aria-label={label} title={label}
      className={`ml-auto flex w-4 shrink-0 justify-center font-mono text-meta font-semibold ${color}`}>
      {mark || <CircleSlashIcon className="size-3.5" />}
    </span>
  );
}

interface Folder {
  status?: string;
  folders: Map<string, Folder>;
  files: FileSuggestion[];
}

function fileIndex(rows: FileSuggestion[]) {
  const root: Folder = { folders: new Map(), files: [] };
  const paths = new Set<string>();
  for (const file of rows) {
    let folder = root;
    let path = '';
    for (const name of file.name.split('/').slice(0, -1)) {
      path += `${name}/`;
      paths.add(path);
      const child: Folder = folder.folders.get(name) ?? { folders: new Map(), files: [] };
      folder.folders.set(name, child);
      folder = child;
    }
    if (file.name.endsWith('/')) folder.status = file.status;
    else folder.files.push(file);
  }
  return { root, paths };
}

type Props = {
  client: Pick<GatewayClient, 'suggestFiles'> & { base?: string };
  sid: string;
  onOpen: (path: string) => void;
  hasFiles: boolean;
};

async function readFiles(client: Props['client'], sid: string, query: string, hidden: boolean, expanded: Set<string>, signal: AbortSignal) {
  const rows = query
    ? await client.suggestFiles(sid, query, signal, undefined, hidden)
    : await client.suggestFiles(sid, '', signal, TREE_LIMIT, hidden, '.');
  if (!query) {
    // Only descend into expanded folders still present after refresh.
    for (const row of rows) {
      if (signal.aborted) return [];
      if (!row.name.endsWith('/') || !expanded.has(row.name)) continue;
      const children = await client.suggestFiles(sid, '', signal, TREE_LIMIT, hidden, row.name);
      rows.push(...children.filter((child) => child.name.startsWith(row.name) && child.name !== row.name));
    }
  }
  return rows;
}

export function FileFinder({ client, sid, onOpen, hasFiles }: Props) {
  const key = (field: string) => client.base ? JSON.stringify([client.base, sid, 'finder', field]) : null;
  const [query, setQuery] = useVisitState(key('query'), '');
  const [hidden, setHidden] = useVisitState(key('hidden'), false);
  const [revision, setRevision] = useVisitState(key('revision'), 0);
  const [expanded, setExpanded] = useVisitState(key('expanded'), new Set<string>());
  const [visible, setVisible] = useVisitState(key('visible'), false);
  const show = !hasFiles || visible || !!query;
  function toggleHidden() {
    setHidden((value) => !value);
    setVisible(true);
    setRevision((n) => n + 1);
  }
  useEffect(() => {
    function shortcut(event: KeyboardEvent) {
      if (event.defaultPrevented || event.repeat || event.altKey || !event.shiftKey || !(event.metaKey || event.ctrlKey)) return;
      if (event.code !== 'Period' && event.key !== '.' && event.key !== '>') return;
      event.preventDefault();
      toggleHidden();
    }
    window.addEventListener('keydown', shortcut);
    return () => window.removeEventListener('keydown', shortcut);
  }, []);
  const [result, setResult] = useVisitState<{ rows: FileSuggestion[]; revision: number; error?: string } | undefined>(
    key('result'), undefined,
  );
  const tree = useRef<HTMLElement>(null);
  const [position, setPosition] = useVisitState(key('scroll'), 0);
  useLayoutEffect(() => {
    if (show && tree.current) tree.current.scrollTop = position;
  }, [show, position]);
  const pending = useRef(false);
  useEffect(() => {
    if (!show) return;
    pending.current = true;
    const controller = new AbortController();
    const timer = setTimeout(async () => {
      try {
        const rows = await readFiles(client, sid, query, hidden, expanded, controller.signal);
        if (!controller.signal.aborted) setResult({ rows, revision });
      } catch (cause) {
        if (!controller.signal.aborted) setResult({ rows: [], revision, error: cause instanceof Error && cause.message ? cause.message : 'Cannot load files.' });
      } finally {
        if (!controller.signal.aborted) pending.current = false;
      }
    }, query ? 120 : 0);
    return () => { clearTimeout(timer); controller.abort(); pending.current = false; };
  }, [client, sid, query, show, revision, hidden, expanded, setResult]);

  useEffect(() => {
    if (show && !result && !pending.current) setRevision((n) => n + 1);
  }, [show, result, setRevision]);

  const { root, paths } = useMemo(() => fileIndex(result?.rows ?? []), [result]);
  const collapse = expanded.size > 0;
  function search(value: string) {
    setPosition(0);
    setQuery(value);
    setResult(undefined);
  }
  function fileRow(file: FileSuggestion) {
    const name = file.name.split('/').pop();
    return (
      <Button key={file.name} variant="plain" title={`${file.name} · ${file.size}`} className={rowClass}
        onClick={() => {
          onOpen(file.name);
          setVisible(false);
          if (query) search('');
        }}>
        <FileTypeIcon path={file.name} className="size-4 shrink-0 text-dialog-hint" />
        <span className="truncate">{name}</span>
        {query && <span className="min-w-0 flex-1 truncate text-meta text-dialog-hint">{file.name.slice(0, file.name.lastIndexOf('/') + 1)}</span>}
        <GitBadge status={file.status} />
      </Button>
    );
  }
  function branch(folder: Folder, prefix: string): React.ReactNode {
    return (
      <>
        {[...folder.folders.keys()].sort().map((name) => {
          const path = `${prefix}${name}/`;
          const open = expanded.has(path);
          return (
            <div key={path}>
              <Button variant="plain" aria-expanded={open} title={path} className={rowClass}
                onClick={() => {
                  const next = new Set(expanded);
                  if (open) next.delete(path); else next.add(path);
                  setExpanded(next);
                }}>
                <ChevronIcon open={open} className="size-3 shrink-0 text-dialog-hint" />
                <FolderIcon open={open} />
                <span className="truncate">{name}</span>
                <GitBadge status={folder.folders.get(name)?.status} />
              </Button>
              {open && <div className="ml-4 border-l border-edge pl-1">{branch(folder.folders.get(name)!, path)}</div>}
            </div>
          );
        })}
        {[...folder.files].sort((a, b) => a.name.localeCompare(b.name)).map(fileRow)}
      </>
    );
  }
  return (
    <>
      <div className="flex shrink-0 items-center gap-1 px-2 py-2">
        <Button variant="ghost" size="icon" aria-label="Refresh files" onClick={() => {
          setVisible(true); setRevision((n) => n + 1);
        }}>
          <RefreshIcon isBusy={show && result?.revision !== revision} />
        </Button>
        <Input type="search" aria-label="Find files" placeholder="Search files" value={query}
          onChange={(event) => search(event.target.value)} />
        <Button variant="ghost" size="icon" aria-label="Show hidden files" aria-pressed={hidden}
          aria-keyshortcuts="Meta+Shift+. Control+Shift+." title="Show hidden files (⌘⇧. / Ctrl+Shift+.)"
          className="aria-pressed:bg-accent aria-pressed:text-accent-foreground aria-pressed:enabled:hover:text-accent-foreground"
          onClick={toggleHidden}>
          <VisibilityIcon shown={hidden} />
        </Button>
        {hasFiles && !query ? (
          <Button variant="ghost" size="icon" aria-label="Browse files" aria-expanded={visible} className={toggleClass}
            onClick={() => setVisible(!visible)}>
            <FileTreeIcon />
          </Button>
        ) : <Button variant="ghost" size="icon" aria-label={collapse ? 'Collapse all folders' : 'Expand visible folders'}
          aria-expanded={!query && collapse} className={toggleClass}
          disabled={!!query || !paths.size} onClick={() => setExpanded(collapse ? new Set() : paths)}>
          {collapse ? <CollapseAllIcon /> : <ExpandAllIcon />}
        </Button>}
      </div>
      {show && <nav ref={tree} onScroll={(event) => { setPosition(event.currentTarget.scrollTop); }}
        aria-label="Project files" className={`min-h-0 overflow-y-auto overscroll-contain px-2 pb-2 text-ui ${hasFiles ? 'max-h-[45%]' : 'flex-1'}`}>
        {result?.error ? <p role="alert" className="p-2 text-err">{result.error}</p> : !result?.rows.length ? (
          <p className="p-2 text-dialog-hint">{result ? 'No matching files.' : 'Loading files…'}</p>
        ) : query ? result.rows.map(fileRow) : branch(root, '')}
      </nav>}
    </>
  );
}
