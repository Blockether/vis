import { useEffect, useEffectEvent, useId, useLayoutEffect, useRef, useState, useSyncExternalStore } from 'react';
import { interruptPrivateSessionTurn, privateSessionHistory, privateSessionStatus, sendPrivateSessionTurn,
  SpaceChatRefused, SpaceTurnQueueFull } from '@/lib/identity-chat';
import { randomUuid } from '@/lib/uuid';
import type { SpaceSessionRef, SpaceSessionTurn, SpaceTurn, SpaceTurnView } from '@/lib/wire.generated';
import { ComposerEditor } from '@/components/ComposerEditor/ComposerEditor';
import type { ComposerEditorElement } from '@/components/ComposerEditor/composer-box';
import { ComposerSendButton, ConversationComposerActions, ConversationComposerBody, ConversationComposerFrame } from '@/components/ConversationComposer/ConversationComposer';
import { spaceTurnStatusLabel } from './space-turn-status';
import { Button } from '@/components/Button/Button';

const PRIVATE_LIMIT = 4_096;
const REFRESH_MS = 2_000;

function subscribeToVisibility(notify: () => void) {
  document.addEventListener('visibilitychange', notify);
  return () => document.removeEventListener('visibilitychange', notify);
}

function isDocumentHidden() {
  return document.hidden;
}

function exceedsPrivateLimit(text: string) {
  let count = 0;
  for (const _ of text) {
    if (++count > PRIVATE_LIMIT) return true;
  }
  return false;
}

function isActive(status: SpaceTurn['status']) {
  return status === 'queued' || status === 'streaming';
}

function interruptibleTurn(turns?: SpaceTurnView[]) {
  return turns?.find(turn => turn.status === 'streaming' && turn.interruptible === true)?.id;
}

type PrivateSessionProps = SpaceSessionRef & {
  title: string;
  direct: boolean;
  read: boolean;
  interrupt: boolean;
  paused?: boolean;
  onRefusal: () => void;
};

export function PrivateSpaceSession(props: PrivateSessionProps) {
  const { space, audience, session, revision, direct, read, interrupt } = props;
  return <PrivateSession key={JSON.stringify([space, audience, session, revision, direct, read, interrupt])} {...props} />;
}

function PrivateSession({ space, audience, session, revision, title, direct, read, interrupt, paused = false, onRefusal }: PrivateSessionProps) {
  const [draft, setDraft] = useState('');
  const editor = useRef<ComposerEditorElement>(null);
  // The field unmounts while access is being checked. Restore only this grant's draft.
  useLayoutEffect(() => {
    if (!paused && editor.current && editor.current.value !== draft) editor.current.value = draft;
  }, [paused, draft]);
  const limitErrorId = useId();
  const [retry, setRetry] = useState<SpaceSessionTurn>();
  const [receipt, setReceipt] = useState<SpaceTurn>();
  const [turns, setTurns] = useState<SpaceTurnView[]>();
  const [busy, setBusy] = useState<'refresh' | 'send' | 'interrupt'>();
  const [failure, setFailure] = useState<'request' | 'interrupt' | 'queue'>();
  const [historyFailed, setHistoryFailed] = useState(false);
  const [statusUnknown, setStatusUnknown] = useState(false);
  const [interrupted, setInterrupted] = useState<string>();
  const [revoked, setRevoked] = useState(false);
  const available = useRef(true);
  const active = useRef<{ abort: AbortController; background: boolean; reading: boolean } | null>(null);
  const pending = useRef<{ body: SpaceSessionTurn; id: SpaceTurn['id'] } | null>(null);
  const runningNow = useRef<SpaceTurn['id'] | undefined>(undefined);

  const hidden = useSyncExternalStore(subscribeToVisibility, isDocumentHidden);
  const suspension = useRef(false);
  const [wasPaused, setWasPaused] = useState(paused);
  if (paused !== wasPaused) {
    setWasPaused(paused);
    if (paused) {
      setTurns(undefined);
      if (receipt && isActive(receipt.status)) {
        setReceipt(undefined);
        if (!read) setStatusUnknown(true);
      }
      if (busy === 'refresh') setBusy(undefined);
    }
  }

  useLayoutEffect(() => {
    suspension.current = paused;
    if (paused) {
      runningNow.current = undefined;
    }
    if ((paused && active.current?.reading) || (hidden && active.current?.background)) {
      active.current.abort.abort();
      active.current = null;
    }
  }, [paused, hidden]);

  function begin(background = false, reading = false) {
    if (suspension.current || !available.current || (active.current && (background || !active.current.background))) return;
    active.current?.abort.abort();
    const abort = new AbortController();
    active.current = { abort, background, reading };
    return abort;
  }

  function refused(abort: AbortController) {
    if (abort.signal.aborted) return;
    available.current = false;
    abort.abort();
    active.current = null;
    pending.current = null;
    runningNow.current = undefined;
    setTurns(undefined);
    setReceipt(undefined);
    setRetry(undefined);
    setDraft('');
    setRevoked(true);
    onRefusal();
  }

  useLayoutEffect(() => {
    available.current = true;
    return () => {
      available.current = false;
      active.current?.abort.abort();
      active.current = null;
      pending.current = null;
    };
  }, []);

  async function refresh(manual = false) {
    const submission = pending.current;
    if (!read && !submission) return;
    const abort = begin(!manual, true);
    if (!abort) return;
    if (manual) setBusy('refresh');
    let checkingHistory = read;
    try {
      let next: SpaceTurn | undefined;
      if (read) {
        const history = await privateSessionHistory({ space, audience, session, revision }, abort.signal, () => refused(abort));
        if (abort.signal.aborted) return;
        runningNow.current = interruptibleTurn(history.turns);
        setHistoryFailed(false);
        setTurns(history.turns);
        const visible = history.turns.find(turn => turn.id === submission?.id);
        if (visible) next = { id: visible.id, status: visible.status };
        checkingHistory = false;
      }
      // Cancelled queued turns can have a receipt without a history entry.
      if (!next && submission) {
        next = await privateSessionStatus(submission.body, submission.id, abort.signal, () => refused(abort));
        if (abort.signal.aborted) return;
      }
      if (next) {
        if (!isActive(next.status)) pending.current = null;
        if (!read) runningNow.current = next.status === 'streaming' ? next.id : undefined;
        setStatusUnknown(false);
        setReceipt(next);
      }
    } catch (error) {
      if (error instanceof SpaceChatRefused) refused(abort);
      if (abort.signal.aborted) return;
      if (checkingHistory) {
        runningNow.current = undefined;
        setHistoryFailed(true);
        setTurns(undefined);
      } else {
        if (!read) runningNow.current = undefined;
        setStatusUnknown(true);
        setReceipt(undefined);
      }
    }
    if (!abort.signal.aborted) {
      active.current = null;
      if (manual) setBusy(undefined);
    }
  }

  const refreshLive = useEffectEvent(() => { if (!document.hidden) void refresh(); });
  const checkingStatus = !read && (statusUnknown || (receipt !== undefined && isActive(receipt.status)));
  const needsRefresh = useRef(false);
  useEffect(() => {
    if (paused) { needsRefresh.current = true; return; }
    if (revoked || (!read && !checkingStatus)) { needsRefresh.current = false; return; }
    if (hidden) { needsRefresh.current = true; return; }
    let polling = true;
    const timer = window.setInterval(() => refreshLive(), REFRESH_MS);
    if (read || needsRefresh.current) {
      queueMicrotask(() => { if (polling) refreshLive(); });
    }
    needsRefresh.current = false;
    return () => {
      polling = false;
      window.clearInterval(timer);
    };
  }, [read, checkingStatus, revoked, paused, hidden]);

  const text = draft.trim();
  const tooLong = exceedsPrivateLimit(text);
  async function send() {
    if (!direct || (!read && pending.current) || !text || tooLong) return;
    let turn = retry;
    if (!turn) {
      try {
        turn = { space, audience, session, revision, request: randomUuid(), text };
      } catch {
        setFailure('request');
        return;
      }
    }
    const abort = begin();
    if (!abort) return;
    setBusy('send');
    setFailure(undefined);
    try {
      const next = await sendPrivateSessionTurn(turn, abort.signal, () => refused(abort));
      if (abort.signal.aborted) return;
      pending.current = isActive(next.status) ? { body: turn, id: next.id } : null;
      if (!read) runningNow.current = next.status === 'streaming' ? next.id : undefined;
      const awaitingStatus = suspension.current && isActive(next.status);
      setStatusUnknown(!read && awaitingStatus);
      setReceipt(awaitingStatus ? undefined : next);
      setRetry(undefined);
      setDraft('');
    } catch (error) {
      if (error instanceof SpaceChatRefused) refused(abort);
      if (!abort.signal.aborted) {
        if (error instanceof SpaceTurnQueueFull) setFailure('queue');
        setRetry(turn);
      }
    }
    if (!abort.signal.aborted) {
      active.current = null;
      setBusy(undefined);
    }
  }

  const status = !historyFailed && receipt ? turns?.find(turn => turn.id === receipt.id)?.status ?? receipt.status : undefined;
  const running = read ? interruptibleTurn(turns) : status === 'streaming' ? receipt?.id : undefined;

  async function stop() {
    if (!interrupt || !running || runningNow.current !== running || interrupted === running) return;
    const abort = begin();
    if (!abort) return;
    setBusy('interrupt');
    setFailure(undefined);
    try {
      await interruptPrivateSessionTurn({ space, audience, session, revision, turn: running }, abort.signal);
      if (!abort.signal.aborted) {
        runningNow.current = undefined;
        setInterrupted(running);
      }
    } catch {
      if (abort.signal.aborted) return;
      // Refusing this turn does not mean access to the session was revoked.
      runningNow.current = undefined;
      setFailure('interrupt');
      active.current = null;
      setBusy(undefined);
      await refresh(true);
      return;
    }
    if (!abort.signal.aborted) {
      active.current = null;
      setBusy(undefined);
    }
  }

  const interruptAction = interrupt && running &&
    <Button type="button" variant="outline" disabled={Boolean(busy) || historyFailed || running === interrupted} onClick={() => void stop()}>
      Interrupt turn
    </Button>;

  if (revoked || paused) return null;
  const label = busy === 'send' ? 'Sending…' : retry ? 'Retry private message' : 'Send privately';

  return <section aria-label={`Private session ${title}`} className="flex min-w-0 flex-col gap-(--layout-sm) border-t border-edge pt-(--layout-sm)">
    <h5 className="type-navigation-section"><bdi>{title}</bdi> · Private session</h5>
    <p className="type-label-compact text-dialog-hint">Private turns are not posted to this Space.</p>
    {read && <div className="flex min-w-0 flex-col items-start gap-(--layout-sm)">
      <Button variant="outline" disabled={Boolean(busy)} onClick={() => void refresh(true)}>Refresh private history</Button>
      {busy === 'refresh' && <p role="status">Checking private history…</p>}
      {historyFailed && <p role="alert">Could not refresh private history.</p>}
      {turns?.length === 0 && <p>No turns are visible with Read access.</p>}
      {Boolean(turns?.length) && <ol aria-label="Private history" className="grid w-full gap-(--layout-sm)">
        {turns?.map(turn => <li key={turn.id} className="grid min-w-0 gap-(--layout-xs) border-t border-edge pt-(--layout-xs)">
          <div className="flex flex-wrap items-center justify-between gap-(--layout-sm)">
            <p className="type-label-compact text-dialog-hint">{spaceTurnStatusLabel[turn.status]}</p>
            {turn.id === running && interruptAction}
          </div>
          <p dir="auto" className="whitespace-pre-wrap wrap-anywhere">{turn.question}</p>
          {turn.answer !== undefined && <p dir="auto" className="whitespace-pre-wrap wrap-anywhere">{turn.answer}</p>}
        </li>)}
      </ol>}
    </div>}
    {interrupted && interrupted === running && <p role="status">Interrupt requested.</p>}
    {failure === 'interrupt' && <p role="alert">Could not confirm the interruption.</p>}
    {direct && <form className="min-w-0 wrap-anywhere" onSubmit={event => { event.preventDefault(); void send(); }}>
      <ConversationComposerFrame>
        <ConversationComposerBody editor={
          <ComposerEditor editorRef={editor} aria-label="Private message" placeholder="Write a private message"
            dir="auto" className="text-dialog-foreground" disabled={busy === 'send' || Boolean(retry)}
            aria-invalid={tooLong || undefined} aria-describedby={tooLong ? limitErrorId : undefined}
            onEdit={input => setDraft(input.value)} />
        } actions={
          <ConversationComposerActions className="flex-wrap">
            {!read && interruptAction}
            {statusUnknown && <Button type="button" variant="outline" disabled={Boolean(busy)} onClick={() => void refresh(true)}>Retry status check</Button>}
            {retry && <Button type="button" variant="ghost" disabled={Boolean(busy)} onClick={() => {
              setRetry(undefined); setDraft('');
            }}>Discard retry</Button>}
            <div className="min-w-0 flex-1" />
            <ComposerSendButton type="submit" label={label} title={label} disabled={Boolean(busy) || checkingStatus || !text || tooLong} />
          </ConversationComposerActions>
        }>
          {!read && <p className="type-label-compact text-dialog-hint">Read access is required to see replies.</p>}
          {tooLong && <p id={limitErrorId} role="alert">Private messages can contain at most 4,096 characters.</p>}
          {retry && <p role="alert">{failure === 'queue' ? 'The private turn queue is full.' : 'Delivery could not be confirmed.'} Retry the same message or discard the retry.</p>}
          {failure === 'request' && <p role="alert">Could not start a private request.</p>}
          {statusUnknown ? <p role="alert">Could not refresh private turn status.</p> :
             status && <p role="status">Private turn: {spaceTurnStatusLabel[status]}</p>}
        </ConversationComposerBody>
      </ConversationComposerFrame>
    </form>}
  </section>;
}
