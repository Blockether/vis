import { PanelLoading } from '@/components/PanelLoading/PanelLoading';
import { fileFolders } from '@/lib/file-folders';
import { useVisitState } from '@/lib/review-memory';
import { useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState } from 'react';
import type { GatewayClient } from '@/lib/gateway';
import type { FileSuggestion } from '@/lib/wire.generated';
import { ChevronIcon, CircleSlashIcon, CollapseAllIcon, ExpandAllIcon, FileTreeIcon, FileTypeIcon, FolderIcon, RefreshIcon, VisibilityIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { SearchInput } from '@/components/SearchInput/SearchInput';

const toggleClass = 'aria-expanded:text-accent-ink aria-expanded:enabled:hover:text-white';
const rowClass = 'rail-list-row session-row-height w-full text-left hover:bg-hover focus-visible:ring-(length:--focus-thin-width) focus-visible:ring-inset focus-visible:ring-accent-edge';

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
      className={`ml-auto flex w-4 shrink-0 justify-center face-app type-caption emphasis-heading ${color}`}>
      {mark || <CircleSlashIcon className="size-(--icon-row)" />}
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
  instance?: string;
  client: Pick<GatewayClient, 'suggestFiles'> & { base?: string };
  sid: string;
  onOpen: (path: string) => void;
  hasFiles: boolean;
};

function appendChildren(rows: FileSuggestion[], path: string, children: FileSuggestion[]) {
  for (const child of children) {
    if (child.name.startsWith(path) && child.name !== path) rows.push(child);
  }
}

function cachedTree(client: Props['client'], sid: string, hidden: boolean, expanded: Set<string>) {
  const folders = fileFolders(client);
  const root = folders.peek(sid, hidden, '.');
  if (!root || !expanded.size) return root;
  const rows = root.slice();
  for (const { name } of rows) {
    if (!expanded.has(name)) continue;
    const children = folders.peek(sid, hidden, name);
    if (children) appendChildren(rows, name, children);
  }
  return rows;
}

async function readFiles(client: Props['client'], sid: string, query: string, hidden: boolean, expanded: Set<string>, signal: AbortSignal, refresh: boolean) {
  if (query) return client.suggestFiles(sid, query, signal, undefined, hidden);
  const folders = fileFolders(client);
  const root = await folders.read(sid, hidden, '.', refresh);
  if (!expanded.size) return root;
  // Only the mounted view holds a flattened tree. Never append to shared rows.
  const rows = root.slice();
  // Two readers share the growing list. A child only enters it after its parent
  // confirms it still exists. Do not start a Git status per folder all at once.
  let cursor = 0;
  async function next(): Promise<void> {
    if (signal.aborted) return;
    while (cursor < rows.length) {
      const row = rows[cursor++];
      if (!expanded.has(row.name)) continue;
      return folders.read(sid, hidden, row.name, refresh).then((children) => {
        appendChildren(rows, row.name, children);
        return next();
      });
    }
  }
  await Promise.all([next(), next()]);
  return rows;
}

function useFileRows(client: Props['client'], sid: string, query: string, hidden: boolean, expanded: Set<string>, show: boolean, revision: number) {
  const [result, setResult] = useState<{ rows: FileSuggestion[]; revision: number; error?: string } | undefined>(() => {
    const rows = !query && show && cachedTree(client, sid, hidden, expanded);
    return rows ? { rows, revision: 0 } : undefined;
  });
  const refreshed = useRef(0);
  useEffect(() => {
    if (!show) return;
    const controller = new AbortController();
    const timer = setTimeout(async () => {
      try {
        const refresh = refreshed.current !== revision;
        refreshed.current = revision;
        const rows = await readFiles(client, sid, query, hidden, expanded, controller.signal, refresh);
        if (!controller.signal.aborted) setResult((old) => old?.rows === rows && old.revision === revision ? old : { rows, revision });
      } catch (cause) {
        if (controller.signal.aborted) return;
        controller.abort();
        setResult({ rows: [], revision, error: cause instanceof Error && cause.message ? cause.message : 'Cannot load files.' });
      }
    }, query ? 120 : 0);
    return () => { clearTimeout(timer); controller.abort(); };
  }, [client, sid, query, show, revision, hidden, expanded]);

  return [result, setResult] as const;
}

function useHiddenShortcut(toggleHidden: () => void) {
  useEffect(() => {
    function shortcut(event: KeyboardEvent) {
      if (event.defaultPrevented || event.repeat || event.altKey || !event.shiftKey || !(event.metaKey || event.ctrlKey)) return;
      if (event.code !== 'Period' && event.key !== '.' && event.key !== '>') return;
      event.preventDefault();
      toggleHidden();
    }
    window.addEventListener('keydown', shortcut);
    return () => window.removeEventListener('keydown', shortcut);
  }, [toggleHidden]);
}

/** One button for the tree: beside open files it shows or hides the tree, else it folds the folders. */
function TreeButton({ browse, visible, onVisible, collapse, searching, empty, onFold }: {
  browse: boolean;
  visible: boolean;
  onVisible: () => void;
  collapse: boolean;
  searching: boolean;
  empty: boolean;
  onFold: () => void;
}) {
  if (browse) {
    return (
      <Button variant="ghost" size="icon" aria-label="Browse files" aria-expanded={visible} className={toggleClass}
        onClick={onVisible}>
        <FileTreeIcon />
      </Button>
    );
  }
  return (
    <Button variant="ghost" size="icon" aria-label={collapse ? 'Collapse all folders' : 'Expand visible folders'}
      aria-expanded={!searching && collapse} className={toggleClass}
      disabled={searching || empty} onClick={onFold}>
      {collapse ? <CollapseAllIcon /> : <ExpandAllIcon />}
    </Button>
  );
}

export function FileFinder({ client, sid, onOpen, hasFiles, instance }: Props) {
  const key = (field: string) => client.base ? JSON.stringify([client.base, sid, 'finder', instance, field]) : null;
  const [query, setQuery] = useVisitState(key('query'), '');
  const [hidden, setHidden] = useVisitState(key('hidden'), false);
  const [revision, setRevision] = useState(0);
  const [expanded, setExpanded] = useVisitState(key('expanded'), new Set<string>());
  const [visible, setVisible] = useVisitState(key('visible'), true);
  const show = !hasFiles || visible || !!query;
  const toggleHidden = useCallback(() => {
    setHidden((value) => !value);
    setVisible(true);
    setRevision((n) => n + 1);
  }, [setHidden, setVisible]);
  useHiddenShortcut(toggleHidden);
  const [result, setResult] = useFileRows(client, sid, query, hidden, expanded, show, revision);
  const tree = useRef<HTMLElement>(null);
  const [position, setPosition] = useVisitState(key('scroll'), 0);
  // Save on departure, not on every scroll frame.
  useLayoutEffect(() => {
    const node = tree.current;
    if (!node || !show) return;
    node.scrollTop = position;
    return () => setPosition(node.scrollTop);
  }, [show, position, setPosition]);
  const { root, paths } = useMemo(() => fileIndex(query ? [] : result?.rows ?? []), [query, result]);
  // A field in use stays. An empty query reads the tree again, and until then there are no paths.
  const [searched, setSearched] = useState(!!query);
  const showTools = !show || searched || !!query || hidden || !!result?.error || paths.size > 0;
  const collapse = expanded.size > 0;
  function search(value: string) {
    setSearched(true);
    setPosition(0);
    if (tree.current) tree.current.scrollTop = 0;
    setQuery(value);
    setResult(undefined);
  }
  function fileRow(file: FileSuggestion) {
    const name = file.name.split('/').pop();
    return (
      <Button key={file.name} variant="plain" title={`${file.name} · ${file.size}`} className={rowClass}
        onClick={() => {
          onOpen(file.name);
          if (query) search('');
        }}>
        <FileTypeIcon path={file.name} className="size-(--icon-row) shrink-0 text-dialog-hint" />
        <span className="truncate">{name}</span>
        {query && <span className="min-w-0 flex-1 truncate type-caption text-dialog-hint">{file.name.slice(0, file.name.lastIndexOf('/') + 1)}</span>}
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
                <span className="rail-icon">
                  <ChevronIcon open={open} className="size-(--icon-mark) text-dialog-hint" />
                </span>
                <FolderIcon open={open} />
                <span className="truncate">{name}</span>
                <GitBadge status={folder.folders.get(name)?.status} />
              </Button>
              {open && <div className="ml-(--layout-indent)">{branch(folder.folders.get(name)!, path)}</div>}
            </div>
          );
        })}
        {[...folder.files].sort((a, b) => a.name.localeCompare(b.name)).map(fileRow)}
      </>
    );
  }
  function contents() {
    if (result?.error) return <p role="alert" className="px-(--layout-gutter) py-(--layout-sm) text-err">{result.error}</p>;
    if (!result) return <PanelLoading label="Loading files…" />;
    if (!result.rows.length) {
      return <p className="px-(--layout-gutter) py-(--layout-sm) text-dialog-hint">No matching files.</p>;
    }
    return query ? result.rows.map(fileRow) : branch(root, '');
  }
  return (
    <>
      {showTools && (
        <SearchInput
          aria-label="Find files"
          placeholder="Search files"
          value={query}
          onClear={() => search('')}
          onChange={(event) => search(event.target.value)}
          actions={(
            <>
              <Button variant="ghost" size="icon" aria-label="Refresh files" onClick={() => {
                setVisible(true); setRevision((n) => n + 1);
              }}>
                <RefreshIcon isBusy={show && !!result && result.revision !== revision} />
              </Button>
              <Button variant="ghost" size="icon" aria-label="Show hidden files" aria-pressed={hidden}
                aria-keyshortcuts="Meta+Shift+. Control+Shift+." title="Show hidden files (⌘⇧. / Ctrl+Shift+.)"
                className="aria-pressed:text-accent-ink aria-pressed:enabled:hover:text-white"
                onClick={toggleHidden}>
                <VisibilityIcon shown={hidden} />
              </Button>
              <TreeButton browse={!!hasFiles && !query} visible={visible} onVisible={() => setVisible(!visible)}
                collapse={collapse} searching={!!query} empty={!paths.size}
                onFold={() => setExpanded(collapse ? new Set() : paths)} />
            </>
          )}
        />
      )}
      {show && <nav ref={tree}
        aria-label="Project files" className={`sidebar-scroll min-h-0 pb-(--layout-sm) type-navigation-copy ${hasFiles ? 'max-h-[45%]' : 'flex-1'}`}>
        {contents()}
      </nav>}
    </>
  );
}
