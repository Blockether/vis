import { useCallback, useContext, useEffect, useId, useRef, useState } from 'react';
import {
  openSharedFile, SpaceChatRefused, SpaceChatUnavailable, spaceHistory, withdrawSharedFile, writeSpaceMessage,
  type SharedFile, type SharedSpace, type SpaceAudience, type SpaceMessage, type SpaceWrite,
} from '../lib/identity-chat';
import { SpaceAgents, type AgentDirectory, type AgentRoster } from '../lib/space-agent-directory';
import { useAgentCatalog } from '../lib/space-agent-catalog';
import { choices, useRoster, type AgentChoice } from '../lib/space-agent-choices';
import { SpaceAgentQuestion } from './SpaceAgentQuestion';
import { randomUuid } from '../lib/uuid';
import { RefreshIcon } from './icons';
import { AttachmentFileActions } from './AttachmentFileActions';
import { SpaceShortcuts, type Shortcuts } from './SpaceShortcuts';
import { Button } from './ui/button';
import { SharedTranscriptMessage } from './ChatContent';
import { transcriptColumnClass } from './transcript-column';
import { TRANSCRIPT_SCROLLER_CLASS } from './transcript-layout';
import { audienceClass, composerClass } from './space-composer';
import { Textarea } from './ui/textarea';

const CHAT_REFRESH_MS = 10_000;
const MESSAGE_LIMIT = 4_096;
const MENTION_LIMIT = 32;
type History = SpaceAudience & { generation: number; messages: SpaceMessage[]; more: boolean };

export function SpaceConversation({ space, through, shortcuts, agents, checking = false, retryAccess, generation = 0 }: {
  space: SharedSpace;
  through?: number;
  checking?: boolean;
  shortcuts?: Shortcuts;
  agents?: AgentDirectory;
  retryAccess?: () => void;
  generation?: number;
}) {
  const [pageSet, setHistory] = useState<History>();
  // Even a fast renewal may batch the refusal and the new list into one render.
  // Keep the draft, never the history that predates that refusal.
  const history = pageSet?.generation === generation ? pageSet : undefined;
  if (pageSet && !history) setHistory(undefined);
  const [stale, setStale] = useState(false);
  const host = useContext(SpaceAgents);
  const [catalogRevision, setCatalogRevision] = useState(0);
  const catalog = useAgentCatalog(space.id, agents || host || checking || stale ? undefined : history?.audience, catalogRevision);
  const directory = agents ?? host ?? catalog;
  const roster = useRoster(directory, space.id, stale || checking ? undefined : history?.audience);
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
    else setCatalogRevision(value => value + 1);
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
    <div className="flex shrink-0 flex-wrap items-center gap-(--layout-sm) border-b border-edge pb-(--layout-sm)">
      <h3 ref={heading} tabIndex={-1} className="type-navigation-title min-w-0 flex-1 truncate" title={space.name}><bdi>{checking ? 'Chat' : space.name}</bdi></h3>
      {shortcuts && (checking ? <Button variant="outline" disabled>My sessions</Button>
        : <SpaceShortcuts key={generation} source={shortcuts} directory={directory} roster={roster} reviewing={!history && loading}
            onAccessChange={catalog && directory === catalog ? () => setCatalogRevision(value => value + 1) : undefined}
            people={history?.people} name={history?.people.find(person => person.mine)?.name} />)}
      <Button variant="ghost" size="icon" aria-label="Refresh chat" title="Refresh chat" disabled={!checking && loading}
        onClick={checking ? retryAccess : () => requestHistory()}><RefreshIcon isBusy={!checking && loading} /></Button>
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
    {space.publish && <MessageComposer roster={roster}
      renewOffer={catalog && directory === catalog ? () => setCatalogRevision(value => value + 1) : undefined} key={space.id} space={space.id} members={stale || checking ? undefined : history}
      loading={loading} onRefusal={deny} refresh={id => {
        if (id !== undefined) follow.current = true;
        else setHistory(undefined);
        target.current = id;
        setRevision(value => value + 1);
      }} />}
  </section>;
}

type Mention = SpaceAudience['people'][number] & { at: number };

function continuesName(tail: string) {
  return /^(?:[\p{L}\p{M}\p{N}_@-]|[.'’+][\p{L}\p{M}\p{N}_])/u.test(tail);
}

function mentionAt(text: string, name: string, at: number) {
  return at >= 0 && text.startsWith(`@${name}`, at) && !/[\p{L}\p{M}\p{N}_@]$/u.test(text.slice(0, at))
    && !continuesName(text.slice(at + name.length + 1));
}

function hasMention(text: string, name: string) {
  const label = `@${name}`;
  for (let at = text.indexOf(label); at >= 0; at = text.indexOf(label, at + 1)) {
    if (mentionAt(text, name, at)) return true;
  }
  return false;
}

function MessageComposer({ space, members, roster, renewOffer, loading, refresh, onRefusal }: {
  renewOffer?: () => void;
  roster?: AgentRoster;
  onRefusal: () => void;
  space: string;
  members?: SpaceAudience;
  loading: boolean;
  refresh: (through?: number) => void;
}) {
  const [choice, setChoice] = useState<AgentChoice>();
  const [draft, setDraft] = useState('');
  const [selected, setSelected] = useState<Mention[]>([]);
  const undo = useRef<{ text: string; selected: Mention[] }[]>([]);
  const redo = useRef<{ text: string; selected: Mention[] }[]>([]);
  const editor = useRef<HTMLTextAreaElement>(null);
  const pasted = useRef<{ start: number; end: number } | undefined>(undefined);
  const [caret, setCaret] = useState<number>();
  const [activeIndex, setActiveIndex] = useState(0);
  const [reviewed, setReviewed] = useState<string>();
  const [refused, setRefused] = useState(false);
  const [pending, setPending] = useState<SpaceWrite>();
  const [sending, setSending] = useState(false);
  const active = useRef<AbortController | null>(null);
  const pickerId = useId();
  const audience = members?.audience;
  const participants = members?.people ?? [];
  const others = participants.filter(person => !person.mine).map(person =>
    participants.some(other => other.id !== person.id && other.name === person.name)
      ? { ...person, name: `${person.name} · ${person.id}` } : person);
  const changed = Boolean(audience && reviewed && audience !== reviewed);
  const mentions = [...new Set(selected.map(person => person.id))];
  const query = caret === undefined ? undefined : /(?:^|[^\p{L}\p{M}\p{N}_@])@([^@\r\n]*)$/u.exec(draft.slice(0, caret))?.[1];
  const agents = choices(roster, members);
  const suggestions = query === undefined || changed || refused || pending || sending ? [] :
    [...others, ...agents].filter(person => person.name.toLowerCase().includes(query.toLowerCase()));
  const index = activeIndex < suggestions.length ? activeIndex : 0;
  const count = [...draft].length;

  function editDraft(text: string, position: number | undefined, inputType?: string, picked?: Mention, data?: string | null) {
    // Only browser undo/redo can restore a deleted selection. Pasting its label is plain text.
    const back = inputType === 'historyUndo';
    const from = back ? undo.current : redo.current;
    const to = back ? redo.current : undo.current;
    if (!back && inputType !== 'historyRedo') from.length = 0;
    let match = from.length - 1;
    while (match >= 0 && from[match].text !== text) match--;
    if (draft.length <= MESSAGE_LIMIT * 2) to.push({ text: draft, selected });
    // Browsers can coalesce several edits into a single undo.
    if (match >= 0) to.push(...from.splice(match + 1).reverse());
    if (to.length > 64) to.splice(0, to.length - 64);
    const restored = match >= 0 ? from.pop()?.selected : undefined;
    let prefix = 0;
    while (prefix < Math.min(draft.length, text.length) && draft[prefix] === text[prefix]) prefix++;
    let end = draft.length;
    const delta = text.length - draft.length;
    while (end > 0 && end + delta > 0 && draft[end - 1] === text[end + delta - 1]) end--;
    // Identical adjacent labels make the changed range ambiguous. The caret
    // is just after the inserted text, or at the start of a deletion.
    if (!inputType) prefix = Math.min(prefix, end);
    if (inputType && position !== undefined && end < prefix + Math.max(0, -delta)) {
      end = Math.max(end, Math.min(prefix + Math.max(0, -delta), position - delta));
      prefix = Math.min(prefix, end, position);
    }
    const replacement = pasted.current;
    pasted.current = undefined;
    if (inputType?.startsWith('insert') && data && position !== undefined && position >= data.length
      && text.slice(position - data.length, position) === data && position - delta >= position - data.length) {
      prefix = position - data.length;
      end = position - delta;
    }
    if (replacement && inputType === 'insertFromPaste') {
      prefix = replacement.start;
      end = replacement.end;
    }
    const next = selected.flatMap(person => {
      if (person.at + person.name.length + 1 > prefix && person.at < end) return [];
      const start = person.at >= end ? person.at + delta : person.at;
      if (start === picked?.at || !mentionAt(text, person.name, start)) return [];
      return [{ ...person, at: start }];
    });
    if (picked) next.push(picked);
    setSelected(restored ?? next);
    setDraft(text);
    setReviewed(held => held ?? audience);
    setCaret(position);
    setActiveIndex(0);
  }

  function choose(person: SpaceAudience['people'][number] | AgentChoice) {
    if (query === undefined || caret === undefined) return;
    if ('address' in person) {
      setCaret(undefined);
      setChoice(person);
      return;
    }
    const start = caret - query.length;
    const prefix = draft.slice(0, start) + person.name;
    // Only consume text past the caret when the full mention already exists.
    let end = -1;
    for (const candidates of [selected.filter(item => item.at === start - 1), [person], others]) {
      for (const { name } of candidates) {
        const after = start + name.length;
        if (after >= caret && draft.slice(start, after).toLowerCase() === name.toLowerCase()
          && !continuesName(draft.slice(after))) end = Math.max(end, after);
      }
      if (end >= caret) break;
    }
    const tail = draft.slice(Math.max(caret, end));
    const insert = prefix + (!continuesName(tail) && /^[\s.,;:!?)]/u.test(tail) ? '' : ' ');
    editDraft(insert + tail, insert.length, undefined, { ...person, at: start - 1 });
    setCaret(undefined);
    const input = editor.current;
    input?.focus();
    requestAnimationFrame(() => {
      if (input && input.value === insert + tail) input.setSelectionRange(insert.length, insert.length);
    });
  }

  useEffect(() => {
    if (suggestions.length) document.getElementById(`${pickerId}-${index}`)?.scrollIntoView?.({ block: 'nearest' });
  }, [pickerId, index, suggestions.length]);
  const invalidMention = selected.some(person => !others.some(other => other.id === person.id && other.name === person.name));
  // Keep the address private even when its owner is no longer in the roster.
  const unresolvedAgent = !pending && (/(?:^|[^\p{L}\p{M}\p{N}_@])@[^\s@/]+(?:[ \t]+[\p{L}\p{M}\p{N}_.'’-]+)*\//u.test(draft) || participants.some(person =>
    draft.toLowerCase().includes(`@${person.name.toLowerCase()}/`)));
  const canSend = Boolean(!unresolvedAgent && !invalidMention && mentions.length <= MENTION_LIMIT && audience && !loading && !changed && !refused && !sending && draft.trim() && count <= MESSAGE_LIMIT);

  useEffect(() => () => active.current?.abort(), []);

  function clearDraft() {
    setDraft('');
    setSelected([]);
    undo.current.length = 0;
    redo.current.length = 0;
    setReviewed(undefined);
    setPending(undefined);
    setCaret(undefined);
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

  if (choice) return <SpaceAgentQuestion choice={choice} current={choice.roster === roster &&
    agents.some(item => item.address === choice.address && item.name === choice.name)} close={used => {
      if (used) renewOffer?.();
      setChoice(undefined);
      requestAnimationFrame(() => editor.current?.focus());
    }} />;
  if (!members && !draft && !pending) return null;
  return <form className={composerClass}
    onSubmit={event => { event.preventDefault(); void send(); }}>
    <div className="relative min-w-0">
      {!!suggestions.length && <div id={pickerId} role="listbox" aria-label="Mention someone"
        className="absolute inset-x-0 bottom-full z-10 flex max-h-[30dvh] flex-col overflow-y-auto border border-edge bg-ink">
        {suggestions.map((person, at) => <Button key={'address' in person ? person.address.pin.binding.agent : person.id} id={`${pickerId}-${at}`} type="button"
          role="option" aria-label={'address' in person ? `${person.name} · Agent` : person.name} tabIndex={-1} aria-selected={at === index} variant="ghost"
          className="shrink-0 justify-start aria-selected:bg-hover" onMouseDown={event => event.preventDefault()}
          onClick={() => choose(person)}><bdi className="truncate">{person.name}</bdi>{'address' in person && <span className="type-navigation-section ml-auto text-dialog-hint">Agent</span>}</Button>)}
      </div>}
      <Textarea ref={editor} aria-label="Message" placeholder={agents.length ? 'Write a message · @ for people and agents' : 'Write a message · @ to mention'} autoGrow dir="auto" value={draft}
        aria-autocomplete="list" aria-controls={suggestions.length ? pickerId : undefined}
        aria-activedescendant={suggestions.length ? `${pickerId}-${index}` : undefined}
        disabled={sending || Boolean(pending)} onChange={({ currentTarget, nativeEvent }) => {
          const { inputType, data } = nativeEvent as InputEvent;
          editDraft(currentTarget.value, currentTarget.selectionStart, inputType, undefined, data);
        }}
        onPaste={({ currentTarget, clipboardData }) => {
          const { selectionStart: start, selectionEnd: end } = currentTarget;
          pasted.current = { start, end };
          // Replacing a selection with identical text may not fire onChange.
          if (start !== end && clipboardData.getData('text/plain') === draft.slice(start, end)) {
            setSelected(items => items.filter(item => item.at >= end || item.at + item.name.length + 1 <= start));
          }
        }}
        onSelect={({ currentTarget }) => setCaret(currentTarget.selectionStart === currentTarget.selectionEnd ? currentTarget.selectionStart : undefined)}
        onBlur={() => setCaret(undefined)}
        onKeyDown={event => {
          if (!suggestions.length || event.nativeEvent.isComposing) return;
          const { key } = event;
          if (key === 'Escape') setCaret(undefined);
          else if (key === 'Enter' && !event.shiftKey) choose(suggestions[index]);
          else if (key === 'ArrowUp' || key === 'ArrowDown') {
            setActiveIndex((index + (key === 'ArrowUp' ? -1 : 1) + suggestions.length) % suggestions.length);
          } else return;
          event.preventDefault();
          event.stopPropagation();
        }} />
    </div>
    {unresolvedAgent && !suggestions.length && <p className={audienceClass} role="status">Choose an agent from the @ menu or remove the agent address.</p>}
    {mentions.length > MENTION_LIMIT && <p role="alert">Up to {MENTION_LIMIT} mentions per message.</p>}
    <p className={audienceClass}>{members ? <>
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
    {members && invalidMention && !changed && !refused && !pending &&
      <p role="alert">Remove outdated mentions before sending to this audience.</p>}
    {(changed || refused) && !pending && members && <Button type="button" className="self-start" variant="outline"
      disabled={loading || sending} onClick={() => {
        setReviewed(members.audience);
        setRefused(false);
      }}>Use this audience</Button>}
    <div className="flex flex-wrap gap-(--layout-sm)">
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
  const text = message.text ?? '';
  const names = message.mentions ?? [];
  // Markdown may hide names in link destinations or change the label itself.
  // Keep the original Markdown and show verified recipients separately in that case.
  const labels = names.filter(name => !hasMention(text, name) || /[<[*_~`&\\$]/u.test(text));
  return <li><SharedTranscriptMessage author={author} createdAt={message.sent_at} text={message.text}>
    {labels.length > 0 && <p className="flex flex-wrap gap-x-(--layout-sm) text-dialog-hint">
      <span className="sr-only">Mentions: </span>
      {labels.map(name => <bdi key={name}>@{name}</bdi>)}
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
