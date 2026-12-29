import { Component, startTransition, useCallback, useContext, useEffect, useMemo, useRef, useState, type KeyboardEvent, type ReactNode, type RefObject } from 'react';
import { createPortal } from 'react-dom';
import type { GatewayClient } from '../lib/gateway';
import { reviewAnchor, reviewLines, reviewLocation, type ReviewLocation } from '../lib/review-comments';
import { ReviewEditorContext, ReviewMemoryContext, ReviewPrefsContext, useReviewScroll, useVisitState } from '../lib/review-memory';
import { useSessionActive } from '../lib/session-active';
import { randomUuid } from '../lib/uuid';
import { applyScrollAnchor, scrollAnchorFor, type ScrollAnchor } from '../lib/viewport';
import type { ReviewRequest, ReviewSnapshot, ViewAnchor } from '../lib/wire.generated';
import { DiffNodeView, type AppNodeActions } from './AppNodes';
import { AppIcon, KeyArrowIcon, MessageIcon, PencilIcon, RefreshIcon } from './icons';
import { BandActionsContext, BandSlotContext } from './ui/band-slot';
import { Button } from './ui/button';
import { iconSize } from './ui/classes';
import { DropdownMenu } from './ui/dropdown-menu';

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
const shortcuts = { head: '1', unstaged: '2', staged: '3', refresh: 'R', full: 'F' };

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
  const actionsSlot = useContext(BandActionsContext);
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

  const activate = (id: string) => {
    if (Object.hasOwn(SCOPES, id)) setScope(id as Scope);
    else if (id === 'refresh') setRequest({ ...request, refresh: refresh + 1 });
    else if (id === 'full') setFull(!full);
  };
  const keyDown = (event: KeyboardEvent<HTMLElement>) => {
    if (event.defaultPrevented || event.repeat || event.nativeEvent.isComposing || event.metaKey || event.ctrlKey || event.altKey
      || !(event.target instanceof HTMLElement) || event.target.closest('input, textarea, select, [contenteditable], [role="textbox"], [role="menu"]')) return;
    const action = Object.entries(shortcuts).find(([, key]) => key === event.key.toUpperCase());
    if (!action) return;
    event.preventDefault();
    event.stopPropagation();
    activate(action[0]);
  };

  const git = snapshot?.git;
  const reload = <Button variant="ghost" size="icon" aria-label="Refresh" title="Refresh (R)" aria-keyshortcuts={shortcuts.refresh}
    disabled={busy} onClick={() => activate('refresh')}><RefreshIcon isBusy={busy} className={iconSize.action} /></Button>;
  return (
    <section aria-label="Review changes" onKeyDown={keyDown} className="app-header-container flex min-h-0 min-w-0 flex-1 flex-col bg-panel text-fg">
      <div role={showDiff ? 'toolbar' : 'group'} aria-label="Diff display"
        className="pane-header flex min-w-0 shrink-0 items-center icon-row border-b border-edge px-(--layout-sm) face-app type-document-detail">
        {filePath && <Button variant="ghost" size="icon" aria-label="Back to changes" title="Back to changes" onClick={() => setFilePath('')}>
          <KeyArrowIcon direction="left" className={iconSize.action} />
        </Button>}
        <span data-diff-band className="min-w-0 -ml-(--layout-compact)">
          <span data-view-control>
            <DropdownMenu label={SCOPES[scope]} onSelect={activate} className="emphasis-heading"
              items={scopes.map((id) => ({
                id, label: SCOPES[id], checked: scope === id, indicator: 'radio', shortcut: shortcuts[id],
                icon: id === 'unstaged' ? <PencilIcon className={iconSize.row} /> : <AppIcon name={id === 'head' ? 'review' : 'git'} className={iconSize.row} />,
              }))} />
          </span>
        </span>
        {git && <span className="flex min-w-0 shrink-[100] items-center gap-(--layout-xs) whitespace-nowrap text-dialog-hint @max-[25rem]/app-header:hidden"
          title={`${git.branch} · ↑${git.ahead} ↓${git.behind}`}>
          <AppIcon name="branch" className={iconSize.mark} />
          <span className="truncate">{git.branch}</span>
          {git.ahead > 0 && ` ↑${git.ahead}`}{git.behind > 0 && ` ↓${git.behind}`}
        </span>}
        <span className="flex-1" />
        {drafts.length > 0 && <Button variant="ghost" size="icon" aria-label="Add to prompt" title="Add to prompt" onClick={() => {
          onPrompt(reviewPrompt(scope, comments));
          setDrafts([]);
        }}>
          <MessageIcon className="size-(--vis-icon-action) @[30rem]/app-header:hidden" />
          <span className="hidden whitespace-nowrap @[30rem]/app-header:inline">Add to prompt</span>
        </Button>}
        <div className="contents" ref={setBand} />
        {actionsSlot ? createPortal(reload, actionsSlot) : reload}
      </div>
      <div ref={surface} onScroll={rememberScroll} data-app-surface="review" aria-busy={busy} className="sidebar-scroll min-h-0 min-w-0 flex-1">
        {busy && !showDiff && <p role="status" className="p-(--layout-lg) text-center type-document-detail text-dialog-hint">Loading changes…</p>}
        {!busy && (result.error || snapshot?.message) && <div role={result.error ? 'alert' : 'status'} className="flex flex-col items-center gap-(--layout-md) p-(--layout-lg) type-document-detail">
          <p className="max-w-full whitespace-pre-wrap break-words text-dialog-hint">{result.error || snapshot?.message}</p>
          {!showDiff && <Button size="sm" variant="outline" onClick={() => activate('refresh')}>Reload review</Button>}
        </div>}
        {showDiff && !busy && filePath && !file && <p role="status" className="p-(--layout-sm) type-document-detail text-dialog-hint">
          No changes for {filePath}. Showing the remaining changes.
        </p>}
        {showDiff && result && <ReviewReadingPlace surface={surface} view={scrollKey} result={result}>
          <ReviewEditorContext value={editor}>
            <BandSlotContext value={band}>
              <ReviewMemoryContext value={range}>
                <ReviewPrefsContext value={range}>
                  <div className="live-view-panel min-w-0 overflow-clip pb-(--layout-lg)">
                    <DiffNodeView node={{
                      id: 'diff', type: 'diff', patch, threads,
                      old_revision: scope === 'unstaged' ? 'index' : 'HEAD',
                      new_revision: scope === 'staged' ? 'index' : 'working tree',
                    }} review={{ full, onFull: () => activate('full'), shortcut: shortcuts.full }} actions={{ draft, isReadOnly: busy, draftLabel }} />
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
