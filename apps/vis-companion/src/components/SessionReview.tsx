import { Component, startTransition, useCallback, useEffect, useMemo, useRef, useState, type KeyboardEvent, type ReactNode, type RefObject } from 'react';
import type { GatewayClient } from '../lib/gateway';
import type { LiveNode, LiveNodeOf } from '../lib/live-view';
import { reviewAnchor, reviewLines, reviewLocation, type ReviewLocation } from '../lib/review-comments';
import { ReviewEditorContext, ReviewMemoryContext, ReviewPrefsContext, useReviewScroll, useVisitState } from '../lib/review-memory';
import { useSessionActive } from '../lib/session-active';
import { randomUuid } from '../lib/uuid';
import { applyScrollAnchor, scrollAnchorFor, type ScrollAnchor } from '../lib/viewport';
import type { ReviewRequest, ReviewSnapshot, ViewAnchor, ViewShortcut } from '../lib/wire.generated';
import { AppCommandMenu, DiffNodeView, type AppNodeActions } from './AppNodes';
import { BandSlotContext } from './ui/band-slot';
import { Button } from './ui/button';

type ReviewProps = {
  client: Pick<GatewayClient, 'base' | 'sessionReview'>;
  sid: string;
  lastSettledTurnId?: string;
  target?: { path: string; handled: () => void };
  onPrompt: (text: string) => void;
};

type Scope = NonNullable<ReviewRequest['scope']>;
const SCOPES: Record<Scope, string> = {
  head: 'Uncommitted',
  unstaged: 'Unstaged',
  staged: 'Staged',
};
const scopes = Object.keys(SCOPES) as Scope[];
const shortcuts = new Map<string, ViewShortcut>(
  Object.entries({ refresh: 'R', full: 'F', head: '1', unstaged: '2', staged: '3' }).map(([node_id, key]) => [node_id, { node_id, key }]),
);

type Draft = { id: string; location: ReviewLocation; body: string };
type Result = { key: string; refresh: number; snapshot?: ReviewSnapshot; error?: string };

type ReadingProps = {
  surface: RefObject<HTMLDivElement | null>;
  view: string;
  result: Result;
  children: ReactNode;
};

// Read the old rows just before React replaces them, even if the user scrolled during the request.
class ReviewReadingPlace extends Component<ReadingProps> {
  getSnapshotBeforeUpdate(previous: ReadingProps) {
    const { surface, view, result } = this.props;
    const box = surface.current;
    if (previous.view !== view || previous.result === result || !box?.scrollTop) return null;
    const files = box.querySelector<HTMLElement>('.diff-files');
    const mark = files && scrollAnchorFor(box, files);
    // Virtual rows can unmount when the patch changes. The file stays keyed by path.
    const file = mark?.el instanceof Element && mark.el.closest('.diff-file');
    if (mark && file && file !== mark.el) {
      mark.below.unshift({ el: file, offset: file.getBoundingClientRect().top - box.getBoundingClientRect().top });
    }
    return mark;
  }

  componentDidUpdate(_props: ReadingProps, _state: unknown, mark: ScrollAnchor | null) {
    const box = this.props.surface.current;
    if (box && mark) applyScrollAnchor(box, mark);
  }

  render() {
    return this.props.children;
  }
}

function button(id: string, label: string, selected?: boolean): LiveNodeOf<'button'> {
  return { id, label, type: 'button', clicks: 0, action: 'activate', variant: 'secondary', is_disabled: false, is_selected: selected };
}

function reviewPrompt(scope: Scope, drafts: (Draft & { anchor?: ViewAnchor })[]) {
  const notes = drafts.map(({ anchor, location, body }) => {
    if (anchor) return `${anchor.path} (${reviewLines(anchor)})\n${body}`;
    const { original, selected } = location;
    const quote = selected.slice(0, 12).map((line) => `    ${line}`).join('\n');
    return `${original.path} (original ${reviewLines(original)}, no reliable current match)\n${quote}\n${body}`;
  });
  return [`Please address my review comments on the ${SCOPES[scope].toLowerCase()} changes.`, ...notes].join('\n\n');
}

export function SessionReview({ client, sid, lastSettledTurnId, target, onPrompt }: ReviewProps) {
  const isActive = useSessionActive();
  const identity = JSON.stringify([client.base, sid, 'native-review']);
  const [chosen, setScope] = useVisitState<Scope>(identity, 'head');
  const scope = target ? 'head' : chosen;
  const range = `${identity}:${scope}`;
  const [full, setFull] = useVisitState(`${range}:full`, false);
  const [filePath, setFilePath] = useVisitState(`${range}:file`, '');
  const [drafts, setDrafts] = useVisitState<Draft[]>(`${range}:drafts`, []);
  const [band, setBand] = useState<HTMLDivElement | null>(null);
  const surface = useRef<HTMLDivElement>(null);

  // Read only while the panel is open. An old scope must never replace a newer reply.
  const [request, setRequest] = useState({ target, refresh: 0 });
  const { refresh } = request;
  // An activity may point to a new edit even if the same file is already open.
  if (target && target !== request.target) setRequest({ target, refresh: refresh + 1 });
  useEffect(() => {
    if (!target) return;
    setScope('head');
    setFilePath(target.path);
    target.handled();
  }, [target, setScope, setFilePath]);

  const key = JSON.stringify([range, full]);
  const [latest, setResult] = useState<Result>();
  // Keep the actual textarea, focus and selection, even if a turn removes its line.
  // Reads continue in the background. Closing the form reveals only the newest reply.
  const [editing, setEditing] = useState<Result>();
  const result = editing?.key === key ? editing : latest;
  const editor = useCallback((form: HTMLFormElement | null) => setEditing(form ? result : undefined), [result]);

  useEffect(() => {
    if (!isActive) return;
    const controller = new AbortController();
    const { signal } = controller;
    client.sessionReview(sid, { action: 'read', scope, ...(full && { full: true }) }, signal)
      .then((snapshot) => {
        if (!signal.aborted) startTransition(() => setResult({ key, refresh, snapshot }));
      })
      .catch((error: unknown) => {
        if (!signal.aborted) setResult((previous) => ({
          key, refresh, snapshot: previous?.key === key ? previous.snapshot : undefined,
          error: error instanceof Error && error.message || 'Review request failed.',
        }));
      });
    return () => controller.abort();
  }, [client, sid, scope, full, key, refresh, lastSettledTurnId, isActive]);

  const busy = result?.key !== key || result.refresh !== refresh;
  const snapshot = result?.key === key ? result.snapshot : undefined;
  const showDiff = snapshot && (snapshot.files.length > 0 || !snapshot.message);
  const file = snapshot?.files.find((one) => one.path === filePath);
  const visible = useMemo(() => file ? [file] : snapshot?.files ?? [], [file, snapshot]);
  const scrollKey = JSON.stringify([range, full, file?.path]);
  const rememberScroll = useReviewScroll(scrollKey, surface, !!snapshot);
  const patch = useMemo(() => visible.map(({ path, diff }) =>
    diff.startsWith('diff --git ') ? diff : `diff --git a/${path} b/${path}\n${diff}`).join('\n'), [visible]);

  const comments = useMemo(() => drafts.map((draft) => ({
    ...draft, anchor: reviewAnchor(snapshot, draft.location),
  })), [drafts, snapshot]);
  const threads = useMemo(() => comments.map(({ id, anchor, body }) =>
    ({ id, anchor, messages: [], draft: body })), [comments]);
  const draftLabel = (id: string) => {
    const note = comments.find((comment) => comment.id === id);
    if (!note || note.anchor) return 'Comment · draft';
    const { original } = note.location;
    return `Unplaced · ${original.path} (original ${reviewLines(original)})`;
  };
  const draft: AppNodeActions['draft'] = async (_, change) => {
    const location = change.anchor ? reviewLocation(snapshot, change.anchor)
      : drafts.find((item) => item.id === change.threadId)?.location;
    if (!location) return { status: 'stale' };
    const id = change.threadId ?? randomUuid();
    const { body } = change;
    setDrafts((held) => {
      const rest = held.filter((item) => item.id !== id);
      return body === null ? rest : [...rest, { id, location, body }];
    });
    return { status: 'saved', threadId: id };
  };

  const scopeMenu: LiveNodeOf<'menu'> = {
    id: 'scope', type: 'menu', label: SCOPES[scope],
    children: [
      ...scopes.map((id) => button(id, SCOPES[id], id === scope)),
      { type: 'divider', id: 'context' },
      button('full', full ? 'Show changes only' : 'Show full files'),
    ],
  };
  const toolbar: LiveNode[] = [
    scopeMenu,
    { ...button('refresh', 'Refresh'), icon: 'refresh' },
    { id: 'file', type: 'menu', label: file?.path ?? 'All files', children: [
      button('file-all', 'All files', !file),
      ...(snapshot?.files ?? []).map(({ path }) => button(`file:${path}`, path, file?.path === path)),
    ] },
  ];
  const activate = (id: string) => {
    if (Object.hasOwn(SCOPES, id)) setScope(id as Scope);
    else if (id === 'refresh') setRequest({ ...request, refresh: refresh + 1 });
    else if (id === 'full') setFull(!full);
    else if (id === 'file-all') setFilePath('');
    else if (id.startsWith('file:')) setFilePath(id.slice(5));
  };
  const keyDown = (event: KeyboardEvent<HTMLElement>) => {
    if (event.defaultPrevented || event.repeat || event.nativeEvent.isComposing || event.metaKey || event.ctrlKey || event.altKey
      || !(event.target instanceof HTMLElement) || event.target.closest('input, textarea, select, [contenteditable], [role="textbox"], [role="menu"]')) return;
    const action = [...shortcuts.values()].find(({ key }) => key === event.key.toUpperCase());
    if (!action?.node_id) return;
    event.preventDefault();
    event.stopPropagation();
    activate(action.node_id);
  };

  const git = snapshot?.git;
  return (
    <section aria-label="Review changes" onKeyDown={keyDown} className="app-header-container flex min-h-0 min-w-0 flex-1 flex-col bg-panel text-fg">
      <div className="pane-header flex shrink-0 items-center gap-(--layout-xs) border-b border-edge px-(--layout-sm) face-app type-document-detail">
        <div className="contents" ref={setBand} />
        {!showDiff && <span className="diff-commands" data-diff-band>
          <span data-view-control><AppCommandMenu node={scopeMenu} onActivate={activate} keys={shortcuts} isSettled={false} /></span>
        </span>}
        {git && <span className="min-w-0 truncate text-dialog-hint" title={git.branch}>{git.branch} ↑{git.ahead} ↓{git.behind}</span>}
        {drafts.length > 0 && <Button className="ml-auto shrink-0" variant="ghost" size="sm" onClick={() => {
          onPrompt(reviewPrompt(scope, comments));
          setDrafts([]);
        }}>Add to prompt</Button>}
      </div>
      <div ref={surface} onScroll={rememberScroll} data-app-surface="review" aria-busy={busy} className="sidebar-scroll min-h-0 min-w-0 flex-1">
        {busy && !showDiff && <p role="status" className="p-(--layout-lg) text-center type-document-detail text-dialog-hint">Loading changes…</p>}
        {!busy && (result.error || snapshot?.message) && <div role={result.error ? 'alert' : 'status'} className="flex flex-col items-center gap-(--layout-md) p-(--layout-lg) type-document-detail">
          <p className="max-w-full whitespace-pre-wrap break-words text-dialog-hint">{result.error || snapshot?.message}</p>
          {!showDiff && <Button size="sm" variant="outline" onClick={() => activate('refresh')}>Reload review</Button>}
        </div>}
        {showDiff && !busy && filePath && !file && <p role="status" className="p-(--layout-sm) type-document-detail text-dialog-hint">
          No changes for {filePath}. Showing all files.
        </p>}
        {showDiff && result && <ReviewReadingPlace surface={surface} view={scrollKey} result={result}>
          <ReviewEditorContext value={editor}>
            <BandSlotContext value={band}>
              <ReviewMemoryContext value={range}>
                <ReviewPrefsContext value={range}>
                  <div className="live-view-panel min-w-0 overflow-clip pb-(--layout-lg)">
                    <DiffNodeView node={{
                      id: 'diff', type: 'diff', patch, threads, children: toolbar,
                      old_revision: scope === 'unstaged' ? 'index' : 'HEAD',
                      new_revision: scope === 'staged' ? 'index' : 'working tree',
                    }} commands={{ onActivate: activate, isSettled: busy, keys: shortcuts }} actions={{ draft, isReadOnly: busy, draftLabel }} />
                  </div>
                </ReviewPrefsContext>
              </ReviewMemoryContext>
            </BandSlotContext>
          </ReviewEditorContext>
        </ReviewReadingPlace>}
        {visible.map((row) => row.preview_note && <p key={row.path} className="px-(--layout-md) type-document-detail text-dialog-hint">{row.path}: {row.preview_note}</p>)}
      </div>
    </section>
  );
}
