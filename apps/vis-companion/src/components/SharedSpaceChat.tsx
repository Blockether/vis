import { useCallback, useEffect, useRef, useState } from 'react';
import { openSharedFile, spaceHistory, withdrawSharedFile, type SharedFile, type SharedSpace, type SpaceMessage } from '../lib/identity-chat';
import { useSharedSpaces } from '../lib/use-shared-spaces';
import { AttachmentFileActions } from './AttachmentFileActions';
import { Button } from './ui/button';
import { Dialog, DialogContent } from './ui/dialog';

const CHAT_REFRESH_MS = 10_000;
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

type History = { messages: SpaceMessage[]; more: boolean };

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
    try {
      const messages: SpaceMessage[] = [];
      let more = true;
      let count = 0;
      const wanted = pages.current + (nextPage ? 1 : 0);
      while (more && (count < wanted || target.current !== undefined)) {
        const page = await spaceHistory(space.id, messages.at(-1)?.id, abort.signal);
        messages.push(...page.messages);
        more = page.more;
        count += 1;
        if ((messages.at(-1)?.id ?? -1) >= (target.current ?? Infinity)) target.current = undefined;
      }
      if (!abort.signal.aborted) {
        pages.current = count;
        target.current = undefined;
        setHistory({ messages, more });
      }
    } catch {
      if (!abort.signal.aborted) setHistory(undefined);
    }
    if (!abort.signal.aborted) { read.current = null; setLoading(false); }
  }, [space.id]);

  useEffect(() => {
    heading.current?.focus();
    const refresh = () => { if (!read.current) void reload(); };
    void reload();
    window.addEventListener('focus', refresh);
    window.addEventListener('online', refresh);
    const timer = window.setInterval(() => { if (!document.hidden) refresh(); }, CHAT_REFRESH_MS);
    return () => {
      read.current?.abort();
      window.removeEventListener('focus', refresh);
      window.removeEventListener('online', refresh);
      window.clearInterval(timer);
    };
  }, [reload]);

  function requestHistory(nextPage = false) {
    setLoading(true);
    void reload(nextPage);
  }

  function withdrawn(id: number) {
    setHistory(held => held && { ...held, messages: held.messages.map(message => {
      if (message.id !== id) return message;
      const { id: messageId, sender, mine, sent_at } = message;
      return { id: messageId, sender, mine, sent_at };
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
  </section>;
}

function MessageRow({ space, message, onWithdrawn }: {
  space: string;
  message: SpaceMessage;
  onWithdrawn: (id: number) => void;
}) {
  return <li className="py-(--layout-sm)">
    <div className="flex flex-wrap gap-(--layout-sm) text-dialog-hint">
      <bdi className="emphasis-strong">{message.sender}</bdi>
      <time dateTime={new Date(message.sent_at).toISOString()}>{new Date(message.sent_at).toLocaleString()}</time>
    </div>
    {message.file ? <ChatFile {...{ space, onWithdrawn }} id={message.id} file={message.file} mine={message.mine} /> : <p>File withdrawn</p>}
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
      <Button variant="ghost" disabled={withdrawal === 'pending'} onClick={() => setWithdrawal(undefined)}>Cancel</Button>
    </div>}
  </>;
}
