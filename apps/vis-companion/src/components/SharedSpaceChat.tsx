import { useCallback, useEffect, useId, useRef, useState } from 'react';
import {
  openSharedFile, SpaceChatRefused, SpaceChatUnavailable, spaceHistory, withdrawSharedFile, writeSpaceMessage,
  type SharedFile, type SharedSpace, type SpaceAudience, type SpaceMessage, type SpaceWrite,
} from '../lib/identity-chat';
import { randomUuid } from '../lib/uuid';
import { useSharedSpaces } from '../lib/use-shared-spaces';
import { AttachmentFileActions } from './AttachmentFileActions';
import { Button } from './ui/button';
import { Checkbox } from './ui/checkbox';
import { SharedTranscriptMessage } from './ChatContent';
import { transcriptColumnClass } from './transcript-column';
import { TRANSCRIPT_SCROLLER_CLASS } from './transcript-layout';
import { Textarea } from './ui/textarea';

const CHAT_REFRESH_MS = 10_000;
const MESSAGE_LIMIT = 4_096;
const MENTION_LIMIT = 32;
export function SharedSpaceChat({ onBack }: { onBack: () => void }) {
  return <section aria-label="Shared Space chat" className="mx-auto flex h-[85dvh] min-w-0 max-w-6xl flex-col gap-(--layout-sm)">
    <Button className="self-start" variant="ghost" onClick={onBack}>Back to workspace</Button>
    <SpacePicker />
  </section>;
}

function SpacePicker() {
  const [id, setSelected] = useState<string>();
  const { spaces, refresh, checking, generation } = useSharedSpaces(true, Boolean(id));
  const selected = Array.isArray(spaces) ? spaces.find(space => space.id === id) : undefined;
  if (id && !selected) {
    setSelected(undefined);
  }
  if (selected) return <>
    <Button variant="ghost" onClick={() => setSelected(undefined)}>Back to Shared Spaces</Button>
    <SpaceConversation key={selected.id} space={selected} checking={checking} retryAccess={refresh} generation={generation} />
  </>;
  if (!spaces) return <p role="status">Loading Shared Spaces…</p>;
  if (spaces === 'failed') return <>
    <p role="alert">Could not load Shared Spaces.</p>
    <Button variant="outline" onClick={refresh}>Try again</Button>
  </>;
  if (!spaces.length) return <p>No Shared Spaces.</p>;
  return <nav aria-label="Shared Spaces"><ul className="divide-y divide-edge">
    {spaces.map(space => <li key={space.id}>
      <Button variant="ghost" onClick={() => setSelected(space.id)}><bdi>{space.name}</bdi></Button>
    </li>)}
  </ul></nav>;
}

type History = SpaceAudience & { generation: number; messages: SpaceMessage[]; more: boolean };

export function SpaceConversation({ space, through, checking = false, retryAccess, generation = 0 }: {
  space: SharedSpace;
  through?: number;
  checking?: boolean;
  retryAccess?: () => void;
  generation?: number;
}) {
  const [pageSet, setHistory] = useState<History>();
  // Even a fast renewal may batch the refusal and the new list into one render.
  // Keep the draft, never the history that predates that refusal.
  const history = pageSet?.generation === generation ? pageSet : undefined;
  if (pageSet && !history) setHistory(undefined);
  const [stale, setStale] = useState(false);
  const scroll = useRef<HTMLDivElement>(null);
  const follow = useRef(true);
  useEffect(() => {
    const view = scroll.current;
    if (view && follow.current) view.scrollTop = view.scrollHeight;
  }, [history]);
  const heading = useRef<HTMLHeadingElement>(null);
  const [loading, setLoading] = useState(true);
  // Completions can outlive a login renewal. Let the current view reload.
  const [revision, setRevision] = useState(0);
  const read = useRef<AbortController | null>(null);
  const pages = useRef(1);
  const target = useRef(through);
  const reload = useCallback(async (nextPage = false) => {
    if (checking) return;
    read.current?.abort();
    const abort = new AbortController();
    read.current = abort;
    setLoading(true);
    try {
      const messages: SpaceMessage[] = [];
      let restarted = false;
      let more = true;
      let count = 0;
      let members: SpaceAudience | undefined;
      const throughMessage = target.current;
      const wanted = pages.current + (nextPage ? 1 : 0);
      while (more && (count < wanted || (messages.at(-1)?.id ?? -1) < (throughMessage ?? -1))) {
        let renewed = false;
        const page = await spaceHistory(space.id, messages.at(-1)?.id, abort.signal, () => {
          renewed = true;
          if (!abort.signal.aborted) {
            setHistory(undefined);
            setLoading(false);
          }
        });
        abort.signal.throwIfAborted();
        if (renewed && count > 0) {
          // Earlier pages could still name a file withdrawn before renewal.
          members = undefined;
          if (restarted) break;
          restarted = true;
          messages.length = 0;
          count = 0;
          continue;
        }
        // Apply withdrawals now, even when the next page never arrives.
        const withdrawn = new Set(page.messages.filter(message => !message.file && message.text === undefined)
          .map(message => message.id));
        setHistory(previous => {
          if (!previous || previous.audience !== page.audience) return undefined;
          if (!previous.messages.some(message => message.file && withdrawn.has(message.id))) return previous;
          return { ...previous, messages: previous.messages.map(message =>
            withdrawn.has(message.id) ? { ...message, file: undefined } : message) };
        });
        if (members && members.audience !== page.audience) {
          members = undefined;
          break;
        }
        members = { audience: page.audience, people: page.people };
        messages.push(...page.messages);
        more = page.more;
        count += 1;
      }
      if (!abort.signal.aborted) {
        setStale(false);
        if (members) {
          pages.current = count;
          target.current = undefined;
          setHistory({ generation, messages, more, ...members });
        } else setHistory(undefined);
      }
    } catch (error) {
      if (!abort.signal.aborted) {
        const unavailable = error instanceof SpaceChatUnavailable;
        setStale(unavailable);
        if (!unavailable) setHistory(undefined);
      }
    }
    if (!abort.signal.aborted) { read.current = null; setLoading(false); }
  }, [space.id, generation, checking]);

  useEffect(() => {
    heading.current?.focus();
  }, [space.id]);

  useEffect(() => {
    const refresh = () => { if (!read.current) void reload(); };
    let disposed = false;
    queueMicrotask(() => { if (!disposed) void reload(); });
    window.addEventListener('focus', refresh);
    window.addEventListener('online', refresh);
    const timer = window.setInterval(() => { if (!document.hidden) refresh(); }, CHAT_REFRESH_MS);
    return () => {
      disposed = true;
      read.current?.abort();
      read.current = null;
      window.removeEventListener('focus', refresh);
      window.removeEventListener('online', refresh);
      window.clearInterval(timer);
    };
  }, [reload, revision]);

  function requestHistory(nextPage = false) {
    if (nextPage) follow.current = false;
    void reload(nextPage);
  }

  const deny = useCallback(() => {
    read.current?.abort();
    read.current = null;
    setHistory(undefined);
    setLoading(false);
  }, []);

  // A refusal removes the preview immediately. Only leaving the conversation
  // cancels an already confirmed withdrawal during login renewal.
  const [unconfirmed, setUnconfirmed] = useState(false);
  const withdrawals = useRef(new Set<AbortController>());
  useEffect(() => {
    const active = withdrawals.current;
    return () => { for (const request of active) request.abort(); };
  }, []);

  async function withdraw(id: number) {
    const request = new AbortController();
    withdrawals.current.add(request);
    const confirmed = await withdrawSharedFile(space.id, id, request.signal, deny)
      .then(() => true, () => false);
    withdrawals.current.delete(request);
    if (!confirmed && !request.signal.aborted) {
      setUnconfirmed(true);
      return;
    }
    if (request.signal.aborted) return;
    read.current?.abort();
    read.current = null;
    setHistory(held => held && { ...held, messages: held.messages.map(message => {
      if (message.id !== id) return message;
      return { ...message, file: undefined };
    }) });
    setRevision(value => value + 1);
  }

  return <section aria-label={checking ? 'Chat' : `Chat in ${space.name}`} className="flex min-h-0 min-w-0 flex-1 flex-col gap-(--layout-sm) wrap-anywhere">
    <div className="flex flex-wrap items-center justify-between gap-(--layout-sm)">
      <h3 ref={heading} tabIndex={-1} className="type-navigation-title"><bdi>{checking ? 'Chat' : space.name}</bdi></h3>
      <Button variant="ghost" disabled={!checking && loading} onClick={checking ? retryAccess : () => requestHistory()}>Refresh chat</Button>
    </div>
    {unconfirmed && <div role="alert">
      Could not confirm withdrawal. The file may still be shared. Refresh chat to check.
      <Button variant="ghost" onClick={() => setUnconfirmed(false)}>Dismiss</Button>
    </div>}
    {stale && history && <p role="status">Could not refresh chat.</p>}
    <div ref={scroll} role="region" aria-label="Transcript" className={TRANSCRIPT_SCROLLER_CLASS}
      onScroll={({ currentTarget: view }) => {
        follow.current = view.scrollHeight - view.scrollTop - view.clientHeight < 2;
      }}>
      {checking ? <p role="status">Checking access…</p> : !history ? <p role={loading ? 'status' : 'alert'}>{loading ? 'Loading chat…' : 'Could not load this chat.'}</p> :
        !history.messages.length ? <p>No messages in this chat.</p> :
        <ol className={transcriptColumnClass({ empty: false })}>{history.messages.map(message =>
          <MessageRow onRefusal={deny} stale={stale} key={message.id} space={space.id} message={message} onWithdraw={withdraw} />)}</ol>}
      {!checking && history?.more && <Button variant="outline" disabled={loading} onClick={() => requestHistory(true)}>Load more messages</Button>}
    </div>
    {space.publish && <MessageComposer key={space.id} space={space.id} members={stale || checking ? undefined : history}
      loading={loading} onRefusal={deny} refresh={id => {
        if (id !== undefined) follow.current = true;
        else setHistory(undefined);
        target.current = id;
        setRevision(value => value + 1);
      }} />}
  </section>;
}

function MessageComposer({ space, members, loading, refresh, onRefusal }: {
  onRefusal: () => void;
  space: string;
  members?: SpaceAudience;
  loading: boolean;
  refresh: (through?: number) => void;
}) {
  const [draft, setDraft] = useState('');
  const [mentions, setMentions] = useState<string[]>([]);
  const [reviewed, setReviewed] = useState<string>();
  const [picker, setPicker] = useState(false);
  const [refused, setRefused] = useState(false);
  const [pending, setPending] = useState<SpaceWrite>();
  const [sending, setSending] = useState(false);
  const active = useRef<AbortController | null>(null);
  const pickerId = useId();
  const audience = members?.audience;
  const others = members?.people.filter(person => !person.mine) ?? [];
  const changed = Boolean(audience && reviewed && audience !== reviewed);
  const count = [...draft].length;
  const canSend = Boolean(audience && !loading && !changed && !refused && !sending && draft.trim() && count <= MESSAGE_LIMIT);

  useEffect(() => () => active.current?.abort(), []);

  function clearDraft() {
    setDraft('');
    setMentions([]);
    setReviewed(undefined);
    setPending(undefined);
    setPicker(false);
    setRefused(false);
  }

  async function send() {
    if (!canSend || !audience || active.current || (pending && pending.audience !== audience)) return;
    if (mentions.length > MENTION_LIMIT || mentions.some(id => !others.some(person => person.id === id))) return;
    const body = pending ?? { space, text: draft, mentions, audience, request: randomUuid() };
    const abort = new AbortController();
    active.current = abort;
    setSending(true);
    try {
      const id = await writeSpaceMessage(body, abort.signal, onRefusal);
      if (abort.signal.aborted) return;
      clearDraft();
      refresh(id);
    } catch (error) {
      if (abort.signal.aborted) return;
      if (!pending && error instanceof SpaceChatRefused) {
        setRefused(true);
        refresh();
      } else {
        setPending(body);
        if (error instanceof SpaceChatRefused) refresh();
      }
    }
    active.current = null;
    setSending(false);
  }

  if (!members && !draft && !pending) return null;
  return <form className="flex min-w-0 flex-col gap-(--layout-sm) border-t border-edge pt-(--layout-sm)"
    onSubmit={event => { event.preventDefault(); void send(); }}>
    <Textarea aria-label="Message" placeholder="Write a message" autoGrow dir="auto" value={draft}
      disabled={sending || Boolean(pending)} onChange={event => {
        setDraft(event.target.value);
        setReviewed(held => held ?? audience);
      }} />
    <p className="text-dialog-hint">{members ? <>
      Visible to everyone in this Space{others.length ? ': ' : '.'}
      {others.map((person, i) => <span key={person.id}>{i > 0 && ', '}<bdi>{person.name}</bdi></span>)}
      {others.length > 0 && ' and you.'}
    </> : 'Refresh the chat to confirm who can see this message.'}</p>
    {count > MESSAGE_LIMIT && <p role="alert">Messages can be up to {MESSAGE_LIMIT.toLocaleString()} characters.</p>}
    {pending && !sending ? <p role="alert">Message delivery is unknown. {changed
      ? 'The audience changed, so this message cannot be retried.'
      : 'Retrying uses the same request.'}</p> : (changed || refused) && <p role="alert">
      {changed ? 'The audience changed. Review who can see your message.' : 'The message was refused. Review the audience before trying again.'}
    </p>}
    {(changed || refused) && !pending && members && <Button type="button" className="self-start" variant="outline"
      disabled={loading || sending} onClick={() => {
        setReviewed(members.audience);
        setMentions([]);
        setRefused(false);
      }}>Use this audience</Button>}
    {picker && others.length > 0 && <fieldset id={pickerId} className="flex min-w-0 flex-col items-start"
      disabled={changed || refused || sending || Boolean(pending)}>
      <legend className="text-dialog-hint">Mention people (optional, no notifications)</legend>
      {mentions.length === MENTION_LIMIT && <p className="text-dialog-hint">Up to {MENTION_LIMIT} mentions per message.</p>}
      {others.map(person => {
        const selected = mentions.includes(person.id);
        return <Checkbox key={person.id} checked={selected} disabled={!selected && mentions.length >= MENTION_LIMIT}
          onCheckedChange={checked => {
            setReviewed(held => held ?? audience);
            setMentions(held => checked ? [...held, person.id] : held.filter(id => id !== person.id));
          }}><bdi>{person.name}</bdi></Checkbox>;
      })}
    </fieldset>}
    <div className="flex flex-wrap gap-(--layout-sm)">
      {!pending && others.length > 0 && <Button type="button" variant="ghost" aria-expanded={picker} aria-controls={picker ? pickerId : undefined}
        onClick={() => setPicker(open => !open)}>Add @mentions{mentions.length ? ` (${mentions.length})` : ''}</Button>}
      <Button type="submit" disabled={!canSend}>{sending ? 'Sending…' : pending ? 'Retry message' : 'Send message'}</Button>
      {pending && <Button type="button" variant="ghost" disabled={sending} onClick={clearDraft}>Discard retry</Button>}
    </div>
  </form>;
}

function MessageRow({ space, message, onWithdraw, stale, onRefusal }: {
  onRefusal: () => void;
  stale: boolean;
  space: string;
  message: SpaceMessage;
  onWithdraw: (id: number) => Promise<void>;
}) {
  const author = <><bdi>{message.sender}</bdi>{message.mine && <span> You</span>}</>;
  return <li><SharedTranscriptMessage author={author} createdAt={message.sent_at} text={message.text}>
    {Boolean(message.mentions?.length) && <p className="flex flex-wrap gap-x-(--layout-sm) text-dialog-hint">
      <span className="sr-only">Mentions: </span>
      {message.mentions?.map(name => <bdi key={name}>@{name}</bdi>)}
    </p>}
    {message.file ? !stale && <ChatFile {...{ space, onWithdraw, onRefusal }} id={message.id} file={message.file} mine={message.mine} /> :
      message.text === undefined && <p>File withdrawn</p>}
  </SharedTranscriptMessage></li>;
}

function ChatFile({ space, id, file, mine, onWithdraw, onRefusal }: {
  onRefusal: () => void;
  space: string;
  id: number;
  file: SharedFile;
  mine: boolean;
  onWithdraw: (id: number) => Promise<void>;
}) {
  const [withdrawal, setWithdrawal] = useState<'confirm' | 'pending'>();
  const read = useCallback((signal: AbortSignal) => openSharedFile(space, id, file.size, signal, onRefusal), [space, id, file.size, onRefusal]);

  async function withdraw() {
    if (withdrawal === 'pending') return;
    setWithdrawal('pending');
    await onWithdraw(id);
    setWithdrawal(undefined);
  }

  return <>
    <AttachmentFileActions name={file.name} mediaType={file.media_type} size={file.size} read={read}>
      {mine && !withdrawal && <Button variant="ghost" onClick={() => setWithdrawal('confirm')}>Withdraw…</Button>}
    </AttachmentFileActions>
    <p>{file.size.toLocaleString()} bytes · <bdi>{file.media_type}</bdi></p>
    {mine && withdrawal && <div className="py-(--layout-sm)">
      <p>Withdraw this file for everyone? Previously downloaded copies remain.</p>
      <Button disabled={withdrawal === 'pending'} onClick={() => void withdraw()}>
        {withdrawal === 'pending' ? 'Withdrawing…' : 'Withdraw for everyone'}
      </Button>
      <Button variant="cancel" disabled={withdrawal === 'pending'} onClick={() => setWithdrawal(undefined)}>Cancel</Button>
    </div>}
  </>;
}
