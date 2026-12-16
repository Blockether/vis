import { memo, useEffect, useEffectEvent, useMemo, useRef, useState, type KeyboardEvent } from 'react';
import type { GatewayClient, ReviewAction, ReviewFile, ReviewRequest, ReviewResponse, ReviewScope, ReviewThread } from '../lib/gateway';
import { reviewDiffRows } from '../lib/review-diff';
import { useVisitState } from '../lib/review-memory';
import { Button } from './ui/button';
import { Checkbox } from './ui/checkbox';
import { Select } from './ui/select';
import { RefreshIcon } from './icons';
import { Input } from './ui/input';
import { Textarea } from './ui/textarea';
import { SessionReviewMedia } from './SessionReviewMedia';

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
type Anchor = Pick<ReviewThread, 'path' | 'line'>;
type Note = ReviewThread & { finding?: true };

const sameLine = (a: Anchor, b: Anchor) => a.path === b.path && a.line === b.line;
const threadKey = ({ path, line, body }: ReviewThread) => JSON.stringify([path, line, body]);

function LineNotes({ notes }: { notes: Note[] }) {
  return <ul className="space-y-1">
    {notes.map((note) => <li key={`${threadKey(note)}:${note.finding ?? false}`} className="whitespace-pre-wrap break-words">
      <span className={note.finding ? 'font-bold text-turn-edge' : 'font-bold text-accent-ink'}>
        {note.finding ? 'Finding: ' : 'Comment: '}
      </span>{note.body}
    </li>)}
  </ul>;
}

const FileDiff = memo(function FileDiff({ file, notes, editor, editing, disabled, onEdit, mediaOpen, onMedia }: {
  file: ReviewFile;
  notes: Map<number, Note[]> | undefined;
  editor: React.ReactNode;
  editing?: number;
  disabled: boolean;
  onEdit: (anchor: Anchor) => void;
  mediaOpen: boolean;
  onMedia: (path: string) => void;
}) {
  const rows = useMemo(() => reviewDiffRows(file.diff), [file.diff]);
  return <section aria-label={`Diff for ${file.path}`} className="min-w-0 border border-edge">
    <h3 className="flex flex-wrap items-center justify-between gap-2 border-b border-edge bg-panel-2 px-2 py-1 font-mono text-ui">
      <span className="[overflow-wrap:anywhere]">{file.path}</span>
      <span className="shrink-0"><span className="text-ok">+{file.added}</span> <span className="text-err-ink">−{file.removed}</span></span>
    </h3>
    <SessionReviewMedia file={file} open={mediaOpen} onToggle={() => onMedia(file.path)} />
    {!rows.length ? <p className="px-2 py-1 text-sm text-dialog-hint">No text diff.</p> : (
      <div className="overflow-x-auto font-mono text-ui leading-5">
        <div className="min-w-full w-max">
          {rows.map(({ text, kind, line }, index) => {
            const notesHere = line === undefined ? undefined : notes?.get(line);
            return <div key={index}>
              <div className={`flex items-baseline ${kind === 'add' ? 'bg-ok/10 text-ok' : kind === 'remove' ? 'bg-err-ink/10 text-err-ink' : kind === 'meta' ? 'bg-panel-2 text-dialog-hint' : ''}`}>
                {line !== undefined ? (
                  <Button variant="plain" type="button" className="w-12 shrink-0 pr-2 text-right text-dialog-hint hover:text-accent-ink focus-visible:outline focus-visible:outline-accent"
                    aria-label={`Comment on ${file.path} line ${line}`} aria-expanded={editing === line} disabled={disabled}
                    title="Add or edit a comment" onClick={() => onEdit({ path: file.path, line })}>
                    {line}
                  </Button>
                ) : <span aria-hidden className="w-12 shrink-0" />}
                <code className="whitespace-pre pr-2">{text}</code>
              </div>
              {(notesHere?.length || editing === line && line !== undefined) ? (
                <div className="max-w-[min(70ch,85vw)] space-y-2 border-l border-accent bg-panel-2 px-3 py-2 font-sans text-sm">
                  {!!notesHere?.length && <LineNotes notes={notesHere} />}
                  {editing === line && editor}
                </div>
              ) : null}
            </div>;
          })}
        </div>
      </div>
    )}
  </section>;
});

export function SessionReview({ client, sid }: { client: Client; sid: string }) {
  const identity = JSON.stringify([client.base, sid, 'native-review']);
  const [selection, setSelection] = useVisitState<Selection>(identity, INITIAL);
  const [drafts, setDrafts] = useVisitState<ReviewThread[]>(`${identity}:threads`, []);
  const [snapshot, setSnapshot] = useState<ReviewResponse>();
  const [pending, setPending] = useState<ReviewAction>();
  const [error, setError] = useState('');
  const [filePath, setFilePath] = useState('');
  const [mediaPath, setMediaPath] = useState('');
  const [editing, setEditing] = useState<Anchor>();
  const [body, setBody] = useState('');
  const [confirmation, setConfirmation] = useState<ReviewAction>();
  const [value, setValue] = useState('');
  const [findings, setFindings] = useState<ReviewThread[]>([]);
  const [summary, setSummary] = useState('');
  const [log, setLog] = useState<string[]>([]);
  const [sentFindings, setSentFindings] = useVisitState<string[]>(`${identity}:sent`, []);
  const inFlight = useRef<AbortController | null>(null);

  const file = snapshot?.files.find((one) => one.path === filePath);
  const visible = useMemo(() => file ? [file] : snapshot?.files ?? [], [file, snapshot]);
  const activeFindings = useMemo(() => findings.filter((note) => !sentFindings.includes(threadKey(note))), [findings, sentFindings]);
  const threads = useMemo(() => [...new Map([...drafts, ...activeFindings].map((note) => [threadKey(note), note])).values()], [drafts, activeFindings]);
  const { byPath, unplaced } = useMemo(() => {
    const anchors = new Map(visible.map((row) => [row.path, new Set(reviewDiffRows(row.diff).map((line) => line.line))]));
    const byPath = new Map<string, Map<number, Note[]>>();
    const unplaced: Note[] = [];
    for (const note of [...drafts, ...activeFindings.map((row): Note => ({ ...row, finding: true }))]) {
      if (!anchors.get(note.path)?.has(note.line)) { unplaced.push(note); continue; }
      let byLine = byPath.get(note.path);
      if (!byLine) byPath.set(note.path, byLine = new Map());
      const same = byLine.get(note.line) ?? [];
      same.push(note);
      byLine.set(note.line, same);
    }
    return { byPath, unplaced };
  }, [visible, drafts, activeFindings]);

  async function run(action: ReviewAction, selected = selection, extra: Partial<ReviewRequest> = {}) {
    if (inFlight.current) return;
    const abort = new AbortController();
    inFlight.current = abort;
    setPending(action);
    setError('');
    try {
      const reply = await client.sessionReview(sid, {
        action, ...selected,
        ...(action !== 'read' && snapshot ? { revision: snapshot.revision } : {}),
        ...extra,
      }, abort.signal);
      if (abort.signal.aborted) return;
      setSnapshot(reply);
      setSelection(selected);
      if (reply.findings !== undefined) setFindings(reply.findings);
      if (reply.summary !== undefined) setSummary(reply.summary);
      if (reply.log !== undefined) setLog(reply.log);
      if (action === 'send') {
        setDrafts([]);
        setSentFindings((held) => [...new Set([...held, ...activeFindings.map(threadKey)])]);
      }
      setConfirmation(undefined);
    } catch (cause) {
      if (!abort.signal.aborted) setError(cause instanceof Error ? cause.message : 'Review request failed.');
    } finally {
      if (inFlight.current === abort) {
        inFlight.current = null;
        setPending(undefined);
      }
    }
  }

  const load = useEffectEvent(() => void run('read'));
  useEffect(() => {
    load();
    return () => {
      inFlight.current?.abort();
      inFlight.current = null;
    };
  }, []);

  const gitScope = selection.scope === 'head' || selection.scope === 'base';
  const busy = pending !== undefined;
  const canAct = !!snapshot && !busy;
  const enabled = (action: ReviewAction) => {
    if (!canAct) return false;
    if (action === 'undo_file') return !gitScope && !!file;
    if (action === 'undo_checkpoint' || action === 'restore') return !!selection.checkpoint;
    if (action === 'send') return !editing && threads.length > 0;
    if (action === 'commit' || action === 'commit_push') return !!snapshot.git && selection.scope === 'session' && snapshot.files.length > 0;
    if (action === 'push' || action === 'push_branch' || action === 'pull') return !!snapshot.git;
    return true;
  };
  const choose = (selected: Selection) => {
    setEditing(undefined);
    setConfirmation(undefined);
    setFilePath('');
    setMediaPath('');
    void run('read', selected);
  };
  const changeScope = (scope: ReviewScope, checkpoint?: string) => choose({ ...selection, scope, checkpoint });
  const initialFor = (action: ReviewAction) => action === 'push_branch' ? snapshot?.git?.branch ?? '' : '';
  const start = (action: ReviewAction) => {
    if (!enabled(action) || confirmation) return;
    if (action === 'send') void run(action, selection, { threads });
    else if (ANALYZE.some((one) => one === action)) void run(action);
    else { setConfirmation(action); setValue(initialFor(action)); }
  };
  const toggleMedia = (path: string) => setMediaPath((held) => held === path ? '' : path);
  const startEdit = (anchor: Anchor) => {
    if (editing && sameLine(editing, anchor)) { setEditing(undefined); return; }
    setEditing(anchor);
    setBody(drafts.find((note) => sameLine(note, anchor))?.body ?? '');
  };
  const save = (remove = false) => {
    if (!editing) return;
    const text = body.trim();
    if (!remove && !text) return;
    setDrafts((held) => [...held.filter((note) => !sameLine(note, editing)), ...(remove ? [] : [{ ...editing, body: text }])]);
    setEditing(undefined);
  };

  const actionButton = (action: ReviewAction) => {
    const [label, key] = ACTIONS[action]!;
    return <Button key={action} type="button" size="sm" className={action === 'send' ? undefined : 'grow'} variant={action === 'send' ? 'default' : 'outline'}
      title={`${label} (Shift+${key})`} aria-keyshortcuts={`Shift+${key}`} disabled={!enabled(action) || !!confirmation}
      onClick={() => start(action)}>{label}</Button>;
  };
  const keyDown = (event: KeyboardEvent<HTMLElement>) => {
    if (event.key === 'Escape' && (confirmation || editing) && !event.nativeEvent.isComposing) {
      event.preventDefault();
      event.stopPropagation();
      if (confirmation) setConfirmation(undefined);
      else setEditing(undefined);
      return;
    }
    if (busy || confirmation || event.repeat || event.metaKey || event.ctrlKey || event.altKey || !(event.target instanceof HTMLElement)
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

  const needsMessage = confirmation === 'commit' || confirmation === 'commit_push';
  const needsBranch = confirmation === 'push_branch';
  const actionLabel = confirmation ? ACTIONS[confirmation]?.[0] : undefined;
  const existingComment = editing && drafts.some((note) => sameLine(note, editing));
  const editor = editing && <form className="space-y-2" onSubmit={(event) => { event.preventDefault(); save(); }}>
    <Textarea ref={(node) => { node?.focus({ preventScroll: true }); }} aria-label="Line comment" value={body} className="w-full"
      onChange={(event) => setBody(event.target.value)} />
    <div className="flex flex-wrap gap-2">
      <Button type="submit" size="sm" disabled={!body.trim()}>Save comment</Button>
      <Button type="button" size="sm" variant="ghost" onClick={() => setEditing(undefined)}>Cancel</Button>
      {existingComment && <Button type="button" size="sm" variant="ghost" onClick={() => save(true)}>Remove comment</Button>}
    </div>
  </form>;

  return <section aria-label="Review changes" onKeyDown={keyDown} className="min-h-0 flex-1 overflow-auto font-mono text-ui text-fg">
    <div className="flex items-center justify-between gap-2 border-b border-edge bg-panel-2 px-3 py-1.5">
      <span className="truncate text-meta text-dialog-hint">{snapshot?.git ? `${snapshot.git.branch} · ↑${snapshot.git.ahead} ↓${snapshot.git.behind}` : 'Session changes'}</span>
      {actionButton('send')}
    </div>
    <div className="space-y-2 border-b border-edge p-3">
      <div className="flex items-center gap-2">
        <Select aria-label="Scope" className="min-w-0 flex-1"
          value={selection.scope === 'checkpoint' ? `checkpoint:${selection.checkpoint}` : selection.scope}
          disabled={busy || !!confirmation}
          options={[
            ...Object.entries(SCOPES).map(([value, label]) => ({ value, label })),
            ...(snapshot?.checkpoints ?? []).map(({ id, label }) => ({ value: `checkpoint:${id}`, label: `${id} · ${label}` })),
          ]}
          onValueChange={(next) => {
            if (next.startsWith('checkpoint:')) changeScope('checkpoint', next.slice(11));
            else changeScope(next as ReviewScope);
          }} />
        <Button size="icon" variant="ghost" aria-label="Refresh" aria-keyshortcuts="Shift+R" title="Refresh (Shift+R)"
          disabled={!enabled('refresh') || !!confirmation} onClick={() => start('refresh')}>
          <RefreshIcon isBusy={pending === 'refresh'} className="size-4" />
        </Button>
      </div>
      <div className="flex flex-wrap items-center gap-x-4">
        <Checkbox variant="bare" checked={selection.full} aria-keyshortcuts="Shift+F" title="Show full files (Shift+F)"
          disabled={busy || !!confirmation} onCheckedChange={(full) => choose({ ...selection, full })}>Show full files</Checkbox>
        {selection.scope === 'session' && <Checkbox variant="bare" checked={selection.merged} aria-keyshortcuts="Shift+M" title="Include merged changes (Shift+M)"
          disabled={busy || !!confirmation} onCheckedChange={(merged) => choose({ ...selection, merged })}>Include merged changes</Checkbox>}
      </div>
      <div className="flex flex-wrap gap-2">{ANALYZE.filter((action) => action !== 'refresh').map(actionButton)}</div>
      {(!!snapshot?.files.length || !!selection.checkpoint || !!snapshot?.git) && <details open={confirmation ? true : undefined}>
        <summary className="cursor-pointer text-sm">More actions</summary>
        <div className="mt-2 flex flex-wrap gap-2">
          {UNDO.map(actionButton)}
          {snapshot?.git && GIT.map(actionButton)}
        </div>
      </details>}
      {confirmation && <form aria-label={actionLabel} className="space-y-2 border-l-2 border-turn-edge pl-3" onSubmit={(event) => {
        event.preventDefault();
        if (!enabled(confirmation) || ((needsMessage || needsBranch) && !value.trim())) return;
        void run(confirmation, selection, {
          ...(needsMessage ? { message: value.trim() } : {}),
          ...(needsBranch ? { branch: value.trim() } : {}),
          ...(confirmation === 'undo_file' ? { path: file?.path } : {}),
        });
      }}>
        <p className="text-sm font-bold">{actionLabel}{confirmation === 'undo_file' ? `: ${file?.path}` : ''}?</p>
        {(needsMessage || needsBranch) && <Input aria-label={needsMessage ? 'Commit message' : 'Remote branch'} value={value}
          disabled={busy} onChange={(event) => setValue(event.target.value)} required />}
        <div className="flex flex-wrap gap-2">
          <Button size="sm" type="submit" variant="destructive" disabled={busy || ((needsMessage || needsBranch) && !value.trim())}>Confirm {actionLabel?.toLowerCase()}</Button>
          <Button size="sm" type="button" variant="ghost" disabled={busy} onClick={() => setConfirmation(undefined)}>Cancel</Button>
        </div>
      </form>}
      {pending && <p role="status" className="text-sm">{pending === 'read' ? 'Loading changes…' : `${ACTIONS[pending]?.[0]} in progress…`}</p>}
      {error && <div role="alert" className="space-y-2 text-sm text-err-ink">
        <p className="whitespace-pre-wrap break-words">{error}</p>
        {!snapshot && <Button type="button" size="sm" variant="outline" onClick={() => void run('read', INITIAL)}>Reload review</Button>}
        {snapshot && !busy && <Button type="button" size="sm" variant="outline" onClick={() => choose(selection)}>Reload snapshot</Button>}
      </div>}
      {!busy && !error && snapshot?.message && <p role="status" className="whitespace-pre-wrap text-sm">{snapshot.message}</p>}
      {!!snapshot?.files.length && <Select aria-label="File" className="w-full"
        value={file?.path ?? ''} disabled={busy || !!confirmation}
        onValueChange={(path) => { setFilePath(path); setMediaPath(''); setEditing(undefined); }}
        options={[
          { value: '', label: `All files (${snapshot.files.length})` },
          ...snapshot.files.map(({ path, added, removed }) => ({ value: path, label: `${path} (+${added} −${removed})` })),
        ]} />}
    </div>
    {snapshot && <div className="min-w-0 space-y-3 p-3">
      {visible.length === 0 && <p className="text-sm text-dialog-hint">No changes in this scope.</p>}
      {visible.map((row) => <FileDiff key={row.path} file={row} notes={byPath.get(row.path)}
        editor={editing?.path === row.path ? editor : undefined} editing={editing?.path === row.path ? editing.line : undefined}
        disabled={busy || !!confirmation} onEdit={startEdit} mediaOpen={mediaPath === row.path} onMedia={toggleMedia} />)}
      {(summary || unplaced.length > 0) && <section aria-label="Review notes" className="space-y-2 border border-edge bg-panel-2 p-3 text-sm">
        <h3 className="font-bold">Review notes</h3>
        {summary && <p className="whitespace-pre-wrap break-words">{summary}</p>}
        {unplaced.map((note) => <div key={`${threadKey(note)}:${note.finding ?? false}`}>
          <span className="break-all font-mono text-dialog-hint">{note.path}:{note.line}</span>
          <LineNotes notes={[note]} />
          {!note.finding && <Button type="button" size="sm" variant="ghost" disabled={!canAct || !!confirmation}
            onClick={() => setDrafts((held) => held.filter((draft) => !sameLine(draft, note)))}>Remove comment</Button>}
        </div>)}
      </section>}
      {log.length > 0 && <details className="text-sm"><summary className="cursor-pointer">Review log</summary>
        <pre className="whitespace-pre-wrap break-words bg-panel-2 p-2 text-ui">{log.join('\n')}</pre>
      </details>}
    </div>}
  </section>;
}
