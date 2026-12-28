import { useCallback, useEffect, useId, useRef, useState } from 'react';
import {
  openSharedFile, SpaceChatRefused, spaceHistory, withdrawSharedFile, writeSpaceMessage,
  type SharedFile, type SharedSpace, type SpaceAudience, type SpaceMessage, type SpaceWrite,
} from '../lib/identity-chat';
import { randomUuid } from '../lib/uuid';
import { useSharedSpaces } from '../lib/use-shared-spaces';
import { AttachmentFileActions } from './AttachmentFileActions';
import { Button } from './ui/button';
import { Checkbox } from './ui/checkbox';
import { Dialog, DialogContent } from './ui/dialog';
import { Textarea } from './ui/textarea';

const CHAT_REFRESH_MS = 10_000;
const MESSAGE_LIMIT = 4_096;
const MENTION_LIMIT = 32;
export function SharedSpaceChatButton() {
  const [open, setOpen] = useState(false);
  const close = () => setOpen(false);
  return <>
    <Button variant="outline" onClick={() => setOpen(true)}>Shared Space chat</Button>
    {open && <Dialog onOpenChange={close}>
      <DialogContent title="Shared Space chat" onClose={close} manageFocus>
        <div className="px-(--layout-gutter) py-(--layout-sm)"><SpacePicker /></div>
      </DialogContent>
    </Dialog>}
  </>;
}

function SpacePicker() {
  const { spaces, refresh } = useSharedSpaces();
  const [selected, setSelected] = useState<SharedSpace>();
  if (selected && Array.isArray(spaces) && !spaces.some(space => space.id === selected.id)) {
    setSelected(undefined);
  }
  if (selected) return <>
    <Button variant="ghost" onClick={() => { setSelected(undefined); refresh(); }}>Back to Shared Spaces</Button>
    <SpaceConversation key={selected.id} space={selected} />
  </>;
  if (!spaces) return <p role="status">Loading Shared Spaces…</p>;
  if (spaces === 'failed') return <>
    <p role="alert">Could not load Shared Spaces.</p>
    <Button variant="outline" onClick={refresh}>Try again</Button>
  </>;
  if (!spaces.length) return <p>No Shared Spaces.</p>;
  return <nav aria-label="Shared Spaces"><ul className="divide-y divide-edge">
    {spaces.map(space => <li key={space.id}>
      <Button variant="ghost" onClick={() => setSelected(space)}><bdi>{space.name}</bdi></Button>
    </li>)}
  </ul></nav>;
}

type History = SpaceAudience & { messages: SpaceMessage[]; more: boolean };

export function SpaceConversation({ space, through }: { space: SharedSpace; through?: number }) {
  const [history, setHistory] = useState<History>();
  const heading = useRef<HTMLHeadingElement>(null);
  const [loading, setLoading] = useState(true);
  const read = useRef<AbortController | null>(null);
  const pages = useRef(1);
  const target = useRef(through);
  const reload = useCallback(async (nextPage = false) => {
    read.current?.abort();
    const abort = new AbortController();
    read.current = abort;
    setLoading(true);
    try {
      const messages: SpaceMessage[] = [];
      let more = true;
      let count = 0;
      let members: SpaceAudience | undefined;
      const wanted = pages.current + (nextPage ? 1 : 0);
      while (more && (count < wanted || target.current !== undefined)) {
        const page = await spaceHistory(space.id, messages.at(-1)?.id, abort.signal);
        if (members && members.audience !== page.audience) {
          members = undefined;
          break;
        }
        members = { audience: page.audience, people: page.people };
        messages.push(...page.messages);
        more = page.more;
        count += 1;
        if ((messages.at(-1)?.id ?? -1) >= (target.current ?? Infinity)) target.current = undefined;
      }
      if (!abort.signal.aborted) {
        if (members) {
          pages.current = count;
          target.current = undefined;
          setHistory({ messages, more, ...members });
        } else setHistory(undefined);
      }
    } catch {
      if (!abort.signal.aborted) setHistory(undefined);
    }
    if (!abort.signal.aborted) { read.current = null; setLoading(false); }
  }, [space.id]);

  useEffect(() => {
    heading.current?.focus();
    const refresh = () => { if (!read.current) void reload(); };
    let disposed = false;
    queueMicrotask(() => { if (!disposed) void reload(); });
    window.addEventListener('focus', refresh);
    window.addEventListener('online', refresh);
    const timer = window.setInterval(() => { if (!document.hidden) refresh(); }, CHAT_REFRESH_MS);
    return () => {
      disposed = true;
      read.current?.abort();
      window.removeEventListener('focus', refresh);
      window.removeEventListener('online', refresh);
      window.clearInterval(timer);
    };
  }, [reload]);

  function requestHistory(nextPage = false) {
    void reload(nextPage);
  }

  function withdrawn(id: number) {
    setHistory(held => held && { ...held, messages: held.messages.map(message => {
      if (message.id !== id) return message;
      return { ...message, file: undefined };
    }) });
    requestHistory();
  }

  return <section aria-label={`Chat in ${space.name}`} className="flex min-w-0 flex-col gap-(--layout-sm) wrap-anywhere">
    <div className="flex flex-wrap items-center justify-between gap-(--layout-sm)">
      <h3 ref={heading} tabIndex={-1} className="type-navigation-title"><bdi>{space.name}</bdi></h3>
      <Button variant="ghost" disabled={loading} onClick={() => requestHistory()}>Refresh chat</Button>
    </div>
    {!history ? <p role={loading ? 'status' : 'alert'}>{loading ? 'Loading chat…' : 'Could not load this chat.'}</p> :
      !history.messages.length ? <p>No messages in this chat.</p> :
      <ol className="divide-y divide-edge">{history.messages.map(message =>
        <MessageRow key={message.id} space={space.id} message={message} onWithdrawn={withdrawn} />)}</ol>}
    {history?.more && <Button className="self-start" variant="outline" disabled={loading} onClick={() => requestHistory(true)}>Load more messages</Button>}
    {space.publish && <MessageComposer key={space.id} space={space.id} members={history} loading={loading} refresh={id => { target.current = id; requestHistory(); }} />}
  </section>;
}

function MessageComposer({ space, members, loading, refresh }: {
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
      const id = await writeSpaceMessage(body, abort.signal);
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

function MessageRow({ space, message, onWithdrawn }: {
  space: string;
  message: SpaceMessage;
  onWithdrawn: (id: number) => void;
}) {
  return <li className="flex flex-col gap-(--layout-xs) py-(--layout-sm)">
    <div className="flex flex-wrap items-baseline gap-(--layout-sm) text-dialog-hint">
      <bdi className="type-control-detail emphasis-strong text-dialog-foreground">{message.sender}</bdi>
      {message.mine && <span>You</span>}
      <time dateTime={new Date(message.sent_at).toISOString()}>{new Date(message.sent_at).toLocaleString()}</time>
    </div>
    {Boolean(message.mentions?.length) && <p className="flex flex-wrap gap-x-(--layout-sm) text-dialog-hint">
      <span className="sr-only">Mentions: </span>
      {message.mentions?.map(name => <bdi key={name}>@{name}</bdi>)}
    </p>}
    {message.text !== undefined && <p dir="auto" className="type-transcript whitespace-pre-wrap text-dialog-foreground">{message.text}</p>}
    {message.file ? <ChatFile {...{ space, onWithdrawn }} id={message.id} file={message.file} mine={message.mine} /> :
      message.text === undefined && <p>File withdrawn</p>}
  </li>;
}

function ChatFile({ space, id, file, mine, onWithdrawn }: {
  space: string;
  id: number;
  file: SharedFile;
  mine: boolean;
  onWithdrawn: (id: number) => void;
}) {
  const [withdrawal, setWithdrawal] = useState<'confirm' | 'pending' | 'failed'>();
  const active = useRef<AbortController | null>(null);
  const read = useCallback((signal: AbortSignal) => openSharedFile(space, id, file.size, signal), [space, id, file.size]);
  useEffect(() => () => active.current?.abort(), []);

  async function withdraw() {
    if (active.current) return;
    const abort = new AbortController();
    active.current = abort;
    setWithdrawal('pending');
    try {
      await withdrawSharedFile(space, id, abort.signal);
      if (!abort.signal.aborted) onWithdrawn(id);
    } catch {
      if (!abort.signal.aborted) setWithdrawal('failed');
    }
    active.current = null;
  }

  return <>
    <AttachmentFileActions name={file.name} mediaType={file.media_type} size={file.size} read={read}>
      {mine && !withdrawal && <Button variant="ghost" onClick={() => setWithdrawal('confirm')}>Withdraw…</Button>}
    </AttachmentFileActions>
    <p>{file.size.toLocaleString()} bytes · <bdi>{file.media_type}</bdi></p>
    {mine && withdrawal && <div className="py-(--layout-sm)">
      {withdrawal === 'failed' ? <p role="alert">Could not withdraw the file. Try again or refresh the chat.</p> :
        <p>Withdraw this file for everyone? Previously downloaded copies remain.</p>}
      <Button disabled={withdrawal === 'pending'} onClick={() => void withdraw()}>
        {withdrawal === 'pending' ? 'Withdrawing…' : 'Withdraw for everyone'}
      </Button>
      <Button variant="cancel" disabled={withdrawal === 'pending'} onClick={() => setWithdrawal(undefined)}>Cancel</Button>
    </div>}
  </>;
}
