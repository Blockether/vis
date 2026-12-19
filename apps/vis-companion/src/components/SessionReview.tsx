import { useEffect, useEffectEvent, useMemo, useRef, useState, type KeyboardEvent } from 'react';
import type { GatewayClient, ReviewAction, ReviewFile, ReviewRequest, ReviewResponse, ReviewScope, ReviewThread } from '../lib/gateway';
import { LIVE_IMAGE_MEDIA, type LiveButtonNode, type LiveDiffPreview, type LiveMenuNode, type LiveNode, type LiveThread } from '../lib/live-view';
import { ReviewMemoryContext, ReviewPrefsContext, useReviewScroll, useVisitState } from '../lib/review-memory';
import { randomUuid } from '../lib/uuid';
import type { ViewAnchor } from '../lib/view';
import type { AppNodeActions } from './AppNodes';
import { LiveViewPanel } from './LiveView';
import { BandSlotContext } from './ui/band-slot';
import { Button } from './ui/button';
import { Input } from './ui/input';

const SCOPES = {
  session: 'This session', all: 'All changes', latest: 'Latest change',
  head: 'Uncommitted', base: 'Against base branch',
} as const;

const ACTIONS: Partial<Record<ReviewAction, [label: string, key: string]>> = {
  refresh: ['Refresh', 'R'], checks: ['Run checks', 'C'], tests: ['Run tests', 'T'], ai: ['AI review', 'A'],
  undo_file: ['Undo file', 'U'], undo_checkpoint: ['Undo checkpoint', 'Z'], restore: ['Restore to here', 'B'],
  commit: ['Commit', 'K'], commit_push: ['Commit and push', 'J'], push: ['Push', 'P'],
  push_branch: ['Push to branch', 'N'], pull: ['Pull with rebase', 'L'], send: ['Send review', 'S'],
};

const ANALYZE = ['refresh', 'checks', 'tests', 'ai'] as const;
const UNDO = ['undo_file', 'undo_checkpoint', 'restore'] as const;
const GIT = ['commit', 'commit_push', 'push', 'push_branch', 'pull'] as const;
const INITIAL = { scope: 'session' as ReviewScope, full: false, merged: false };

type Selection = typeof INITIAL & { checkpoint?: string };
type Client = Pick<GatewayClient, 'base' | 'sessionReview'>;
type Draft = { id: string; anchor: ViewAnchor; body: string };

function button(id: string, label: string, disabled = false, selected?: boolean): LiveButtonNode {
  return { id, label, type: 'button', clicks: 0, action: 'activate', variant: 'secondary', is_disabled: disabled, is_selected: selected };
}

function menu(id: string, label: string, children: LiveNode[]): LiveMenuNode {
  return { id, label, type: 'menu', children };
}

function media(address?: string) {
  const match = address?.match(/^data:((?:image|audio|video)\/[a-z0-9]+);base64,(.+)$/);
  return match && { media_type: match[1]!, data: match[2]! };
}

function previews({ path, before_url, after_url }: ReviewFile): LiveDiffPreview[] {
  const source = media(after_url ?? before_url);
  if (!source) return [];
  const before = after_url ? media(before_url) ?? undefined : undefined;
  const id = `preview:${path}`;
  const picture = LIVE_IMAGE_MEDIA.find((mime) => mime === source.media_type);
  if (picture) return [{ path, node: {
    type: 'image', id, alt: path, media_type: picture, data: source.data,
    before: before && { media_type: picture, data: before.data },
  } }];
  if (source.media_type.startsWith('image/')) return [];
  return [{ path, node: { type: 'media', id, alt: path, ...source, before,
    kind: source.media_type.startsWith('audio/') ? 'audio' : 'video' } }];
}

function asComment({ anchor, body }: Draft): ReviewThread {
  const range = anchor.start_line ? `${anchor.start_side ?? anchor.side} line ${anchor.start_line} to ${anchor.side} line ${anchor.line}`
    : anchor.side === 'old' ? 'removed line' : '';
  return { path: anchor.path, line: anchor.line, body: range ? `[${range}] ${body}` : body };
}

type ReviewProps = {
  client: Client; sid: string; target?: { path: string; handled: () => void };
};

function useReviewState({ client, sid, target }: ReviewProps) {
  const identity = JSON.stringify([client.base, sid, 'native-review']);
  const [selection, setSelection] = useVisitState<Selection>(identity, INITIAL);
  const [drafts, setDrafts] = useVisitState<Draft[]>(`${identity}:drafts`, []);
  const [snapshot, setSnapshot] = useState<ReviewResponse>();
  const [filePath, setFilePath] = useState(target?.path ?? '');
  const surface = useRef<HTMLDivElement>(null);
  const rememberScroll = useReviewScroll(identity, surface, !!snapshot && !filePath);

  const [error, setError] = useState('');
  const [confirmation, setConfirmation] = useState<ReviewAction>();
  const [findings, setFindings] = useState<ReviewThread[]>([]);
  const [summary, setSummary] = useState('');
  const [log, setLog] = useState<string[]>([]);

  const [request, setRequest] = useState<(ReviewRequest & Selection) | undefined>(() =>
    target ? undefined : { action: 'read', ...selection });
  const reveal = request ? undefined : target;
  const pending = request?.action ?? (reveal ? 'read' : undefined);

  function run(action: ReviewAction, selected = selection, extra: Pick<ReviewRequest, 'branch' | 'message' | 'path' | 'threads'> = {}) {
    if (pending) return;
    setError('');
    setRequest({ action, ...selected,
      ...(action !== 'read' && snapshot ? { revision: snapshot.revision } : {}), ...extra });
  }

  const receive = useEffectEvent((next: ReviewRequest & Selection, reply: ReviewResponse) => {
    setSnapshot(reply);
    setError('');
    setSelection({ scope: next.scope, checkpoint: next.checkpoint, full: next.full, merged: next.merged });
    if (reply.findings !== undefined) setFindings(reply.findings);
    if (reply.summary !== undefined) setSummary(reply.summary);
    if (reply.log !== undefined) setLog(reply.log);
    if (next.action === 'send') setDrafts([]);
    setConfirmation(undefined);
  });

  const finish = useEffectEvent(() => {
    if (reveal) {
      setFilePath(reveal.path);
      setConfirmation(undefined);
      if (surface.current) surface.current.scrollTop = 0;
      reveal.handled();
    }
    setRequest(undefined);
  });

  const read = useEffectEvent((signal: AbortSignal) => {
    const next: ReviewRequest & Selection = request ?? { ...INITIAL, action: 'read', full: selection.full, merged: selection.merged };
    void client.sessionReview(sid, next, signal).then((reply) => {
      if (!signal.aborted) receive(next, reply);
    }).catch((cause) => {
      if (!signal.aborted) setError(cause instanceof Error ? cause.message : 'Review request failed.');
    }).finally(() => {
      if (!signal.aborted) finish();
    });
  });
  useEffect(() => {
    if (!request && !reveal) return;
    const controller = new AbortController();
    read(controller.signal);
    return () => controller.abort();
  }, [request, reveal]);
  return { identity, selection, drafts, setDrafts, snapshot, filePath, setFilePath, surface, rememberScroll,
    pending, error, confirmation, setConfirmation, findings, summary, log, run };
}

type ReviewState = ReturnType<typeof useReviewState>;

function reviewCommands(state: ReviewState, snapshot: ReviewResponse, file: ReviewFile | undefined, comments: ReviewThread[]) {
  const { selection, pending, drafts, confirmation, setConfirmation, setFilePath, run } = state;
  const gitScope = selection.scope === 'head' || selection.scope === 'base';
  const busy = pending !== undefined;
  const canAct = !busy;
  const enabled = (action: ReviewAction) => {
    if (!canAct) return false;
    if (action === 'checks' || action === 'tests' || action === 'ai') return snapshot.files.length > 0;
    if (action === 'undo_file') return !gitScope && !!file;
    if (action === 'undo_checkpoint' || action === 'restore') return !!selection.checkpoint;
    if (action === 'send') return drafts.length > 0;
    if (action === 'commit' || action === 'commit_push') return !!snapshot.git && selection.scope === 'session' && snapshot.files.length > 0;
    if (action === 'push' || action === 'push_branch' || action === 'pull') return !!snapshot.git;
    return true;
  };
  const choose = (selected: Selection) => {
    setConfirmation(undefined);
    setFilePath('');
    void run('read', selected);
  };
  const changeScope = (scope: ReviewScope, checkpoint?: string) => choose({ ...selection, scope, checkpoint });
  const start = (action: ReviewAction) => {
    if (!enabled(action) || confirmation) return;
    if (action === 'send') void run(action, selection, { threads: comments });
    else if (ANALYZE.some((one) => one === action)) void run(action);
    else setConfirmation(action);
  };
  const scope = selection.scope;
  const scopeLabel = scope === 'checkpoint' ? `Checkpoint #${selection.checkpoint}` : SCOPES[scope];
  const scopes: LiveNode[] = (['session', 'all', 'head', 'latest', 'base'] as const).map((id) =>
    button(id, SCOPES[id], id === 'latest' && !snapshot?.checkpoints.length, id === scope));
  if (snapshot?.checkpoints.length) scopes.push(menu('checkpoints', 'Checkpoints', snapshot.checkpoints.map(({ id, label }) =>
    button(`checkpoint:${id}`, `#${id} · ${label}`, false, selection.checkpoint === id))));
  const command = (id: ReviewAction): LiveButtonNode => ({
    ...button(id, ACTIONS[id]![0], !enabled(id)),
    variant: UNDO.some((key) => key === id) ? 'destructive' : 'secondary',
  });
  const more: LiveNode[] = [
    command('checks'), command('tests'), command('ai'),
    button('full', selection.full ? 'Show changes only' : 'Show full files'),
    button('merged', selection.merged ? 'Hide merged changes' : 'Include merged changes', scope !== 'session'),
  ];
  if (snapshot?.files.length) more.push(menu('file', file?.path ?? 'All files', [
    button('file-all', 'All files', false, !file),
    ...snapshot.files.map(({ path }) => button(`file:${path}`, path, false, file?.path === path)),
  ]));
  more.push({ type: 'divider', id: 'history-actions' }, ...UNDO.map(command));
  const git = snapshot?.git;
  const toolbar: LiveNode[] = [
    menu('scope', scopeLabel, scopes),
    { ...command('refresh'), icon: 'refresh' },
    menu('git-actions', git ? `Git · ${git.branch} ↑${git.ahead} ↓${git.behind}` : 'Git · No Git work tree', GIT.map(command)),
    { ...menu('actions', 'More actions', more), icon: 'more' },
  ];
  const activate = (id: string) => {
    if (busy || confirmation) return;
    if (id.startsWith('file:')) setFilePath(id.slice(5));
    else if (id === 'file-all') setFilePath('');
    else if (id.startsWith('checkpoint:')) changeScope('checkpoint', id.slice(11));
    else if (id === 'full') choose({ ...selection, full: !selection.full });
    else if (id === 'merged') choose({ ...selection, merged: !selection.merged });
    else if (Object.hasOwn(SCOPES, id)) changeScope(id as ReviewScope);
    else if (Object.hasOwn(ACTIONS, id)) start(id as ReviewAction);
  };
  const keyDown = (event: KeyboardEvent<HTMLElement>) => {
    if (event.key === 'Escape' && confirmation && !event.nativeEvent.isComposing) {
      event.preventDefault();
      event.stopPropagation();
      setConfirmation(undefined);
      return;
    }
    if (event.defaultPrevented || busy || confirmation || event.repeat || event.metaKey || event.ctrlKey || event.altKey || !(event.target instanceof HTMLElement)
      || event.target.closest('input, textarea, select, [contenteditable], [role="textbox"]')) return;
    const scope = (Object.keys(SCOPES) as (keyof typeof SCOPES)[])[Number(event.key) - 1];
    const action = (Object.keys(ACTIONS) as ReviewAction[]).find((one) => ACTIONS[one]?.[1] === event.key);
    if (scope) changeScope(scope);
    else if (event.key === 'F') choose({ ...selection, full: !selection.full });
    else if (event.key === 'M' && selection.scope === 'session') choose({ ...selection, merged: !selection.merged });
    else if (action && enabled(action)) start(action);
    else return;
    event.preventDefault();
    event.stopPropagation();
  };

  return { keyDown, activate, toolbar, enabled, choose, start, busy };
}

function ReviewConfirmation({ action: confirmation, file, state, enabled }: {
  action: ReviewAction; file: ReviewFile | undefined; state: ReviewState; enabled: (action: ReviewAction) => boolean;
}) {
  const { selection, run, pending, setConfirmation, snapshot } = state;
  const busy = !!pending;
  const [value, setValue] = useState(() => confirmation === 'push_branch' ? snapshot?.git?.branch ?? '' : '');
  const needsMessage = confirmation === 'commit' || confirmation === 'commit_push';
  const needsBranch = confirmation === 'push_branch';
  const actionLabel = ACTIONS[confirmation]?.[0];
  return <form aria-label={actionLabel} className="space-y-(--layout-sm) border-l border-turn-edge pl-(--layout-md)" onSubmit={(event) => {
    event.preventDefault();
    if (!enabled(confirmation) || ((needsMessage || needsBranch) && !value.trim())) return;
    void run(confirmation, selection, {
      ...(needsMessage ? { message: value.trim() } : {}),
      ...(needsBranch ? { branch: value.trim() } : {}),
      ...(confirmation === 'undo_file' ? { path: file?.path } : {}),
    });
  }}>
    <p className="type-review-note emphasis-strong">{actionLabel}{confirmation === 'undo_file' ? `: ${file?.path}` : ''}?</p>
    {(needsMessage || needsBranch) && <Input aria-label={needsMessage ? 'Commit message' : 'Remote branch'} value={value}
      disabled={busy} onChange={(event) => setValue(event.target.value)} required />}
    <div className="flex flex-wrap gap-(--layout-gap)">
      <Button size="sm" type="submit" variant="destructive" disabled={busy || ((needsMessage || needsBranch) && !value.trim())}>Confirm {actionLabel?.toLowerCase()}</Button>
      <Button size="sm" type="button" variant="ghost" disabled={busy} onClick={() => setConfirmation(undefined)}>Cancel</Button>
    </div>
  </form>;
}

function ReviewStatus({ state, file, reload }: { state: ReviewState; file?: ReviewFile; reload: () => void }) {
  const { pending, error, filePath, snapshot } = state;
  const busy = !!pending;
  return <>
    {pending && <p role="status" className="type-review-note">{pending === 'read' ? 'Loading changes…' : `${ACTIONS[pending]?.[0]} in progress…`}</p>}
    {error && <div role="alert" className="space-y-(--layout-sm) p-(--layout-md) type-document-detail text-err-ink">
      <p className="whitespace-pre-wrap break-words">{error}</p>
      {!busy && <Button type="button" size="sm" variant="outline" onClick={reload}>Reload snapshot</Button>}
    </div>}
    {!busy && !error && snapshot && filePath && !file && (
      <p role="status" className="type-review-note">No changes for {filePath} in this range. Showing all files.</p>
    )}
    {!busy && !error && snapshot?.message && <p role="status" className="whitespace-pre-wrap type-review-note">{snapshot.message}</p>}
  </>;
}

export function SessionReview(props: ReviewProps) {
  const state = useReviewState(props);
  const { snapshot, error, run } = state;
  if (!snapshot) {
    return <section aria-label="Review changes" className="sidebar-scroll min-h-0 min-w-0 flex-1 bg-panel p-(--layout-lg) text-center type-document-detail text-fg">
      {error ? <div role="alert" className="flex flex-col items-center gap-(--layout-md)">
        <p className="max-w-full whitespace-pre-wrap break-words text-err-ink">
          {error === 'no such route' ? 'This gateway does not support Review. Update the gateway and retry.' : error}
        </p>
        <Button type="button" size="sm" variant="outline" onClick={() => void run('read')}>Reload review</Button>
      </div> : <p role="status" className="text-dialog-hint">Loading changes…</p>}
    </section>;
  }

  return <ReviewSurface state={state} snapshot={snapshot} />;
}

function ReviewSurface({ state, snapshot }: { state: ReviewState; snapshot: ReviewResponse }) {
  const { identity, selection, drafts, setDrafts, filePath, surface, rememberScroll,
    confirmation, findings, summary, log } = state;
  const [band, setBand] = useState<HTMLDivElement | null>(null);
  const file = snapshot?.files.find((one) => one.path === filePath);
  const visible = useMemo(() => file ? [file] : snapshot?.files ?? [], [file, snapshot]);
  const review = useMemo(() => {
    const notes: LiveThread[] = findings.map(({ path, line, body }) => {
      const id = JSON.stringify([path, line, body]);
      return { id, anchor: { path, line, side: 'new' }, draft: drafts.find((row) => row.id === id)?.body,
        messages: [{ id, author: { kind: 'agent' }, body, created_at: 0 }] };
    });
    const comments: ReviewThread[] = [];
    for (const draft of drafts) {
      const note = notes.find((item) => item.id === draft.id);
      if (!note) notes.push({ id: draft.id, anchor: draft.anchor, messages: [], draft: draft.body });
      comments.push(asComment({ ...draft, body: [note?.messages[0]?.body, draft.body].filter(Boolean).join('\n') }));
    }
    return { notes, comments };
  }, [findings, drafts]);
  const patch = useMemo(() => visible.map(({ path, diff }) => {
    if (/^(--- |diff --git )/m.test(diff)) return diff;
    return `--- a/${path}\n+++ b/${path}\n${diff}`;
  }).join('\n'), [visible]);
  const mediaPreviews = useMemo(() => visible.flatMap(previews), [visible]);

  const draft: AppNodeActions['draft'] = async (_, target) => {
    const anchor = target.anchor ?? review.notes.find((note) => note.id === target.threadId)?.anchor;
    if (!anchor) return { status: 'stale' };
    const id = target.threadId ?? randomUuid();
    const { body } = target;
    setDrafts((held) => {
      const rest = held.filter((item) => item.id !== id);
      return body === null ? rest : [...rest, { id, anchor, body }];
    });
    return { status: 'saved', threadId: id };
  };

  const { keyDown, activate, toolbar, enabled, choose, start, busy } = reviewCommands(state, snapshot, file, review.comments);
  const scope = selection.scope;
  const base = scope === 'head' ? 'HEAD' : scope === 'base' ? 'base' : `#${selection.checkpoint ?? 0}`;
  return <section aria-label="Review changes" onKeyDown={keyDown} className="app-header-container flex min-h-0 min-w-0 flex-1 flex-col bg-panel text-fg">
    <div className="pane-header flex min-h-11 shrink-0 items-center gap-(--layout-xs) border-b border-edge px-(--layout-sm) face-app type-document-detail mouse:min-h-9">
      <div className="contents" ref={setBand} />
      {drafts.length > 0 && <Button className="ml-auto shrink-0" size="sm" disabled={busy || !!confirmation} onClick={() => start('send')}>Send review</Button>}
    </div>
    <div ref={surface} onScroll={rememberScroll} data-app-surface="review" className="sidebar-scroll min-h-0 min-w-0 flex-1">
      {confirmation && <ReviewConfirmation action={confirmation} file={file} state={state} enabled={enabled} />}
      <ReviewStatus state={state} file={file} reload={() => choose(selection)} />
      <BandSlotContext value={band}>
        <ReviewMemoryContext value={identity}>
          <ReviewPrefsContext value={identity}>
            <LiveViewPanel inDialog view={{
              id: 'review', title: 'Review', seq: 1, placement: 'attachment',
              shortcuts: Object.entries(ACTIONS).map(([node_id, [, key]]) => ({ node_id, key })),
              nodes: [{ id: 'diff', type: 'diff', patch: patch || 'No change in this range.',
                old_revision: base, new_revision: 'now', threads: review.notes, previews: mediaPreviews, children: toolbar }],
            }} onActivate={busy || confirmation ? undefined : activate} app={{ draft, isReadOnly: busy || !!confirmation }} />
          </ReviewPrefsContext>
        </ReviewMemoryContext>
      </BandSlotContext>
      {visible.map((row) => row.preview_note && <p key={row.path} className="px-(--layout-md) type-document-detail text-dialog-hint">{row.path}: {row.preview_note}</p>)}
      {summary && <section aria-label="Review notes" className="space-y-(--layout-sm) p-(--layout-md) type-review-note">
        <h3 className="emphasis-strong">Review notes</h3>
        <p className="whitespace-pre-wrap break-words">{summary}</p>
      </section>}
      {log.length > 0 && <details className="p-(--layout-md) type-review-note"><summary className="cursor-pointer">Review log</summary>
        <pre className="whitespace-pre-wrap break-words bg-panel-2 p-(--layout-sm) type-document-detail">{log.join('\n')}</pre>
      </details>}
    </div>
  </section>;
}
