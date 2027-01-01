import { Fragment, type ReactNode, type Ref, useImperativeHandle, useCallback, useEffect, useId, useLayoutEffect, useMemo, useRef, useState } from 'react';
import { useMediaMatch } from '@/lib/fit-rows';
import { linkSignals } from '@/lib/gateway';
import {
  openSharedFile, permissionRight, SpaceChatRefused, SpaceChatUnavailable, spaceHistory, spaceSessions, withdrawSharedFile, writeSpaceMessage,
  type SharedFile, type SharedSession, type SharedSpace, type SpaceAudience, type SpaceMessage, type SpaceWrite,
} from '@/lib/identity-chat';
import { randomUuid } from '@/lib/uuid';
import { AttachmentFileActions } from '@/components/AttachmentFileActions/AttachmentFileActions';
import { SpaceShortcuts, type Shortcuts } from '@/scenes/SpaceShortcuts/SpaceShortcuts';
import { Button } from '@/components/Button/Button';
import { ComposerAttachmentPicker } from '@/components/ComposerAttachmentPicker/ComposerAttachmentPicker';
import { useSpaceUploads } from './use-space-uploads';
import { SpaceDictation } from '@/scenes/SpaceDictation/SpaceDictation';
import { SharedTranscriptMessage, TurnPhaseLine } from '@/scenes/ChatContent/ChatContent';
import { ConversationTranscript } from '@/components/ConversationTranscript/ConversationTranscript';
import { useListTranscript } from './use-list-transcript';
import { ConversationHeader, ConversationLayout, ConversationSidebarToggle } from '@/components/ConversationLayout/ConversationLayout';
import { ConversationComposerSend, ConversationComposerActions, ConversationComposerBody, ConversationComposer } from '@/components/ConversationComposer/ConversationComposer';
import { spaceTurnStatusLabel } from '@/scenes/PrivateSpaceSession/space-turn-status';
import { ComposerEditor } from '@/components/ComposerEditor/ComposerEditor';
import type { ComposerEditorElement } from '@/components/ComposerEditor/composer-box';

const audienceClass = 'type-label-compact text-dialog-hint';
const CHAT_REFRESH_MS = 10_000;
const MESSAGE_LIMIT = 4_096;
const MENTION_LIMIT = 32;
type History = SpaceAudience & { generation: number; messages: SpaceMessage[]; more: boolean };

export function SpaceConversation({ space, through, shortcuts, checking = false, generation = 0 }: {
  space: SharedSpace;
  through?: number;
  checking?: boolean;
  shortcuts?: Shortcuts;
  retryAccess?: () => void;
  generation?: number;
}) {
  // Observed membership changes belong to the transcript, not the draft. Never retain old labels.
  const roster = useRef<{ generation: number; space: string; audience: string; ids: Set<string> }>(undefined);
  const [change, setChange] = useState<{ audience: string; joined: string[]; left: number; after: number }>();
  const [pageSet, setHistory] = useState<History>();
  // Even a fast renewal may batch the refusal and the new list into one render.
  // Keep the draft, never the history that predates that refusal.
  const history = pageSet?.generation === generation ? pageSet : undefined;
  if (pageSet && !history) setHistory(undefined);
  const [stale, setStale] = useState(false);
  const members = stale || checking ? undefined : history;
  const [wantSessions, setWantSessions] = useState(false);
  const [sessionCheck, setSessionCheck] = useState(0);
  // A fast login renewal can batch a refusal with its fresh catalog.
  const [catalogEpoch, setCatalogEpoch] = useState(0);
  const [sessionRead, setSessionRead] = useState<{ space: string; audience: string; generation: number; check: number; rows?: SharedSession[] }>();
  const audience = checking ? undefined : history?.audience;
  const catalogScope = useMemo(() => ({ space: space.id, audience, generation, catalogEpoch }),
    [space.id, audience, generation, catalogEpoch]);
  const pinnedCatalog = useRef<typeof catalogScope>(undefined);
  useLayoutEffect(() => {
    pinnedCatalog.current = catalogScope;
    return () => { pinnedCatalog.current = undefined; };
  }, [catalogScope]);
  const [changingCatalog, setChangingCatalog] = useState<typeof catalogScope>();
  const changingSessions = changingCatalog === catalogScope;
  const currentSessions = !changingSessions && members && sessionRead?.space === space.id && sessionRead.audience === members.audience &&
    sessionRead.generation === generation && sessionRead.check === sessionCheck ? sessionRead : undefined;
  useEffect(() => {
    if (!wantSessions || !members || changingSessions) return;
    const request = new AbortController();
    const scope = { space: space.id, audience: members.audience, generation, check: sessionCheck };
    void spaceSessions(space.id, scope.audience, request.signal, () => {
      if (!request.signal.aborted) {
        setSessionRead(undefined);
        setCatalogEpoch(epoch => epoch + 1);
      }
    }).then(rows => {
      if (!request.signal.aborted) setSessionRead({ ...scope, rows });
    }, error => {
      if (request.signal.aborted) return;
      setSessionRead(scope);
      if (!(error instanceof SpaceChatUnavailable)) setCatalogEpoch(epoch => epoch + 1);
    });
    return () => request.abort();
  }, [wantSessions, members, space.id, sessionCheck, generation, changingSessions]);
  const { setFollowing, ...viewport } = useListTranscript(checking ? undefined : history);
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
            setSessionRead(undefined);
            setCatalogEpoch(epoch => epoch + 1);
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
        // Remove outdated file previews even when the next page never arrives.
        const updated = new Map(page.messages.map(message => [message.id, message]));
        setHistory(previous => {
          if (!previous || previous.audience !== page.audience) return undefined;
          let removed = false;
          const messages = previous.messages.map(message => {
            const next = updated.get(message.id);
            if (!next) return message;
            const file = next.file ? message.file : undefined;
            const files = message.files?.length === next.files?.length && message.files?.every((entry, index) => {
              const fresh = next.files?.[index];
              return fresh !== undefined && entry.name === fresh.name && entry.size === fresh.size && entry.media_type === fresh.media_type;
            }) ? message.files : undefined;
            if (file === message.file && files === message.files) return message;
            removed = true;
            return { ...message, file, files };
          });
          return removed ? { ...previous, messages } : previous;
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
          const ids = new Set(members.people.map(person => person.id));
          const previous = roster.current;
          if (previous?.generation !== generation || previous.space !== space.id) setChange(undefined);
          else if (previous.audience !== members.audience) {
            setChange({ audience: members.audience, joined: [...ids].filter(id => !previous.ids.has(id)),
              left: [...previous.ids].filter(id => !ids.has(id)).length, after: messages.at(-1)?.id ?? 0 });
          }
          roster.current = { generation, space: space.id, ids, audience: members.audience };
          setHistory({ generation, messages, more, ...members });
        } else setHistory(undefined);
      }
    } catch (error) {
      if (!abort.signal.aborted) {
        const unavailable = error instanceof SpaceChatUnavailable;
        setStale(unavailable);
        setSessionRead(undefined);
        if (unavailable) {
          // Invalidate any catalog request that raced the failed history read.
          setSessionCheck(value => value + 1);
        } else {
          setHistory(undefined);
          setCatalogEpoch(epoch => epoch + 1);
        }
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
    if (nextPage) setFollowing(false);
    void reload(nextPage);
  }

  const deny = useCallback(() => {
    read.current?.abort();
    read.current = null;
    setHistory(undefined);
    setSessionRead(undefined);
    setCatalogEpoch(epoch => epoch + 1);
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
      return { ...message, file: undefined, files: undefined };
    }) });
    setRevision(value => value + 1);
  }

  const [sidebar, setSidebar] = useState<{ generation: number; tab: 'people' | 'sessions' }>();
  const tab = sidebar?.generation === generation ? sidebar.tab : undefined;
  const docked = useMediaMatch('(min-width: 48rem)');
  const opener = useRef<HTMLButtonElement | null>(null);
  const restoreOpener = useRef(false);
  useLayoutEffect(() => {
    if (!tab && restoreOpener.current) opener.current?.focus();
    restoreOpener.current = false;
  }, [tab]);
  function selectTab(next: 'people' | 'sessions') {
    if (next === 'sessions' && next !== tab) {
      setWantSessions(true);
      setSessionCheck(value => value + 1);
    }
    setSidebar({ generation, tab: next });
  }
  function toggle(button: HTMLButtonElement) {
    opener.current = button;
    if (tab) setSidebar(undefined);
    else selectTab('people');
  }
  const header = (
    <ConversationHeader
      title={<h3 ref={heading} tabIndex={-1} className="type-navigation-title min-w-0 flex-1 truncate" title={space.name}><bdi>{checking ? 'Chat' : space.name}</bdi></h3>}
      actions={<ConversationSidebarToggle isOpen={Boolean(tab && members)} disabled={!members} onToggle={toggle} />} />
  );
  function transcript(review?: ReactNode) {
    const event = change && members?.audience === change.audience ? change : undefined;
    const joined = members?.people.filter(person => event?.joined.includes(person.id)).map(person => person.name) ?? [];
    const phase = event && [joined.length && `${joined.join(', ')} joined`,
      event.left && `${event.left} ${event.left === 1 ? 'person' : 'people'} left`].filter(Boolean).join(' · ');
    const notice = event && <li className="my-(--layout-sm)"><TurnPhaseLine terminal phase={phase || 'Space membership changed'} /></li>;
    return <>
    {unconfirmed && <div role="alert">
      Could not confirm withdrawal. The file may still be shared.
      <Button variant="cancel" onClick={() => setUnconfirmed(false)}>Dismiss</Button>
    </div>}
    {stale && history && <p role="status">Could not refresh chat.</p>}
    <ConversationTranscript kind="list" {...viewport} busy={loading}
      empty={checking || (!history?.messages.length && !notice && !review)}
      before={checking ? <p role="status">Checking access…</p> : !history ?
        <p role={loading ? 'status' : 'alert'}>{loading ? 'Loading chat…' : 'Could not load this chat.'}</p> :
        !history.messages.length && !notice && !review ? <p>No messages in this chat.</p> : null}
      after={!checking && history?.more && <Button variant="outline" disabled={loading}
        onClick={() => requestHistory(true)}>Load more messages</Button>}>
      {event?.after === 0 && notice}
      {!checking && history?.messages.map(message => <Fragment key={message.id}>
        <MessageRow onRefusal={deny} stale={stale} space={space.id} message={message} onWithdraw={withdraw} />
        {event?.after === message.id && notice}
      </Fragment>)}
      {review && <li className="mt-(--layout-md) grid gap-(--layout-xs) text-vis-message type-transcript">{review}</li>}
    </ConversationTranscript>
  </>;
  }
  const insert = useRef<((id: string) => boolean) | null>(null);
  function layout(composer: ReactNode, canMention = false, review?: ReactNode) {
    const panel = tab && !checking && history && (
      <SpaceShortcuts docked={docked} tab={tab} onTab={selectTab} onClose={() => {
        setSidebar(undefined);
        restoreOpener.current = true;
      }} mention={canMention ? id => {
        if (!insert.current?.(id)) return false;
        setSidebar(undefined);
        return true;
      } : undefined}
        source={shortcuts} space={space.id} members={history} paused={stale} catalogEpoch={catalogEpoch}
        sessions={currentSessions?.rows} failed={Boolean(currentSessions && !currentSessions.rows)} onRefusal={deny}
        onChange={signal => {
          // A lost response does not imply the server kept the previous permissions.
          setChangingCatalog(catalogScope);
          setSessionCheck(value => value + 1);
          return () => {
            if (pinnedCatalog.current !== catalogScope) return;
            setChangingCatalog(undefined);
            if (!signal.aborted && !read.current) void reload();
          };
        }} />
    );
    return <ConversationLayout label={checking ? 'Chat' : `Chat in ${space.name}`}
      header={header} covered={Boolean(panel && !stale && !docked)} panel={panel} transcript={transcript(review)} composer={composer} />;
  }
  if (!space.publish) return layout(null);
  return <MessageComposer insert={insert} layout={layout} key={space.id} space={space.id} members={members}
      sessions={currentSessions?.rows} sessionUnavailable={Boolean(currentSessions && !currentSessions.rows)}
      onMention={() => setWantSessions(true)}
      loading={loading} onRefusal={deny} refresh={id => {
        if (id !== undefined) setFollowing(true);
        else setHistory(undefined);
        target.current = id;
        setRevision(value => value + 1);
      }} />;
}

type PersonChoice = SpaceAudience['people'][number];
type SessionChoice = Pick<SharedSession, 'session' | 'revision'> & { name: string };
type Choice = PersonChoice | SessionChoice;
type Mention = Choice & { at: number };

function sessionChoices(sessions: SharedSession[] | undefined, people: PersonChoice[]): SessionChoice[] {
  const me = people.find(person => person.mine)?.id;
  const choices = (sessions ?? []).flatMap(({ session, revision, owner, title, attached, send, mine, permissions }) => {
    const person = people.find(candidate => candidate.id === owner);
    if (!person || person.mine !== mine || !attached || !send ||
      (!mine && !permissions.some(permission => permission.human === me &&
        permissionRight(permission) === 'send' && permission.state === 'granted'))) return [];
    const ownerName = person.name.replace(/[^\p{L}\p{M}\p{N}_.'’-]+/gu, ' ').trim();
    const titleName = title.replace(/[@/\s]+/gu, ' ').trim();
    const name = `${ownerName || 'Person'}/${titleName || 'Untitled session'}`;
    return [{ name, session, revision }];
  });
  const used = new Set<string>();
  return choices.map(choice => {
    let name = choice.name;
    for (let count = 2; used.has(name.toLowerCase()); count++) name = `${choice.name} (${count})`;
    used.add(name.toLowerCase());
    return { ...choice, name };
  });
}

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

function MessageComposer({ insert, layout, space, members, sessions, sessionUnavailable, onMention, loading, refresh, onRefusal }: {
  insert: Ref<(id: string) => boolean>;
  layout: (composer: ReactNode, canMention?: boolean, review?: ReactNode) => ReactNode;
  sessions?: SharedSession[];
  sessionUnavailable: boolean;
  onMention: () => void;
  onRefusal: () => void;
  space: string;
  members?: SpaceAudience;
  loading: boolean;
  refresh: (through?: number) => void;
}) {
  const [draft, setDraft] = useState('');
  const [selected, setSelected] = useState<Mention[]>([]);
  const undo = useRef<{ text: string; selected: Mention[] }[]>([]);
  const redo = useRef<{ text: string; selected: Mention[] }[]>([]);
  const editor = useRef<ComposerEditorElement>(null);
  const pasted = useRef<{ start: number; end: number } | undefined>(undefined);
  const [caret, setCaret] = useState<number>();
  const [activeIndex, setActiveIndex] = useState(0);
  const [reviewed, setReviewed] = useState<string>();
  const [refused, setRefused] = useState(false);
  const refusedMention = useRef<SpaceWrite | undefined>(undefined);
  const [pending, setPending] = useState<SpaceWrite>();
  const [sending, setSending] = useState(false);
  const active = useRef<AbortController | null>(null);
  const pickerId = useId();
  const audience = members?.audience;
  const [dictating, setDictating] = useState(false);
  const changed = Boolean(audience && reviewed && audience !== reviewed);
  const locked = sending || Boolean(pending);
  const uploads = useSpaceUploads(audience, locked || changed || refused || dictating, id => setReviewed(held => held ?? id));
  const attachments = uploads.files.length ? uploads.files : undefined;
  const participants = members?.people ?? [];
  const others = participants.filter(person => !person.mine).map(person =>
    participants.some(other => other.id !== person.id && other.name === person.name)
      ? { ...person, name: `${person.name} · ${person.id}` } : person);
  const mentions = [...new Set(selected.flatMap(person => 'id' in person ? [person.id] : []))];
  const targets = selected.filter((item): item is SessionChoice & { at: number } => 'session' in item);
  const target = targets[0];
  const query = caret === undefined ? undefined : /(?:^|[^\p{L}\p{M}\p{N}_@])@([^@\r\n]*)$/u.exec(draft.slice(0, caret))?.[1];
  const shared = sessionChoices(sessions, participants);
  const suggestions = query === undefined || changed || refused || pending || sending ? [] :
    [...others, ...shared].filter(person => person.name.toLowerCase().includes(query.toLowerCase()));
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
    if (!picked && text.includes('@')) onMention();
    setReviewed(held => held ?? audience);
    setCaret(position);
    setActiveIndex(0);
  }

  const allowMention = Boolean(members && !changed && !refused && !pending && !sending && !loading && count < MESSAGE_LIMIT && mentions.length < MENTION_LIMIT);
  const focusDraft = useRef(false);
  useLayoutEffect(() => {
    if (focusDraft.current) editor.current?.focus();
    focusDraft.current = false;
  });
  useImperativeHandle(insert, () => (id: string) => {
    const person = others.find(candidate => candidate.id === id);
    if (!allowMention || !person || !editor.current) return false;
    const prefix = draft && !/\s$/u.test(draft) ? `${draft} ` : draft;
    const text = `${prefix}@${person.name} `;
    if ([...text].length > MESSAGE_LIMIT) return false;
    editDraft(text, text.length, undefined, { ...person, at: prefix.length });
    setCaret(undefined);
    editor.current.complete(text, text.length);
    focusDraft.current = true;
    return true;
  });

  function choose(person: Choice) {
    if (query === undefined || caret === undefined) return;
    const start = caret - query.length;
    const prefix = draft.slice(0, start) + person.name;
    // Only consume text past the caret when the full mention already exists.
    let end = -1;
    for (const candidates of [selected.filter(item => item.at === start - 1), [person], [...others, ...shared]]) {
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
    editor.current?.complete(insert + tail, insert.length);
    editor.current?.focus();
  }

  useEffect(() => {
    if (suggestions.length) document.getElementById(`${pickerId}-${index}`)?.scrollIntoView?.({ block: 'nearest' });
  }, [pickerId, index, suggestions.length]);
  const invalidMention = selected.some(person => 'id' in person && !others.some(other => other.id === person.id && other.name === person.name));
  const invalidSession = target && !shared.some(item => item.session === target.session && item.revision === target.revision && item.name === target.name);
  // A typed or pasted address must never quietly become an ordinary message.
  const plainDraft = [...targets].sort((a, b) => b.at - a.at).reduce((text, item) =>
    `${text.slice(0, item.at)} ${text.slice(item.at + item.name.length + 1)}`, draft);
  const unselectedSession = /(?:^|[^\p{L}\p{M}\p{N}_@])@[^\s@/]+(?:[ \t]+[\p{L}\p{M}\p{N}_.'’-]+)*\//u.test(plainDraft) || participants.some(person =>
    plainDraft.toLowerCase().includes(`@${person.name.toLowerCase()}/`));
  const canSend = Boolean(!unselectedSession && !invalidSession && targets.length <= 1 && !invalidMention && mentions.length <= MENTION_LIMIT &&
    audience && !loading && !changed && !refused && !sending && !dictating && !uploads.busy && (draft.trim() || attachments) && count <= MESSAGE_LIMIT);

  useEffect(() => () => active.current?.abort(), []);

  function clearDraft() {
    if (editor.current) editor.current.value = '';
    setDraft('');
    setSelected([]);
    uploads.remove();
    undo.current.length = 0;
    redo.current.length = 0;
    setReviewed(undefined);
    refusedMention.current = undefined;
    setPending(undefined);
    setCaret(undefined);
    setRefused(false);
  }

  async function send() {
    if (!canSend || !audience || active.current || (pending && pending.audience !== audience)) return;
    if (mentions.length > MENTION_LIMIT || mentions.some(id => !others.some(person => person.id === id))) return;
    const previous = refusedMention.current;
    const sameMention = target && previous && previous.space === space && previous.audience === audience &&
      previous.session === target.session && previous.revision === target.revision && previous.text === draft && previous.attachments === attachments &&
      previous.mentions.length === mentions.length && previous.mentions.every((id, index) => id === mentions[index]);
    const body = pending ?? (sameMention ? previous : { space, text: draft, mentions, audience, request: randomUuid(),
      ...(attachments && { attachments }), ...(target ? { session: target.session, revision: target.revision } : {}) });
    refusedMention.current = undefined;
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
        // The message can be recorded before the session queue refuses the turn.
        if (body.session) refusedMention.current = body;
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

  if (!members && !draft && !pending && !attachments && !refused) return layout(null);
  const editorField = (
    <div className="relative min-w-0">
      {!!suggestions.length && <div id={pickerId} role="listbox" aria-label="Mention a person or session"
        className="absolute inset-x-0 bottom-full z-10 flex max-h-[30dvh] flex-col overflow-y-auto border border-edge bg-ink">
        {suggestions.map((person, at) => <Button key={'session' in person ? `session:${person.session}` : `person:${person.id}`} id={`${pickerId}-${at}`} type="button"
          role="option" aria-label={'session' in person ? `${person.name} · Session` : person.name} tabIndex={-1} aria-selected={at === index} variant="plain"
          className="flex min-h-(--layout-touch-target) shrink-0 items-center justify-start px-(--layout-gutter) type-ui hover:bg-hover aria-selected:bg-hover mouse:min-h-(--layout-control-height)" onMouseDown={event => event.preventDefault()}
          onClick={() => choose(person)}><bdi className="truncate">{person.name}</bdi>{'session' in person && <span className="type-navigation-section ml-auto text-dialog-hint">Session</span>}</Button>)}
      </div>}
      <ComposerEditor editorRef={editor} aria-label="Message" placeholder="Write a message · @ to mention"
        className="text-dialog-foreground" dir="auto" aria-haspopup="listbox"
        aria-autocomplete="list" aria-controls={suggestions.length ? pickerId : undefined}
        aria-activedescendant={suggestions.length ? `${pickerId}-${index}` : undefined}
        disabled={sending || Boolean(pending)}
        onEdit={(input, _, inputType, data) => editDraft(input.value, input.selectionStart, inputType, undefined, data)}
        onPaste={event => {
          const { currentTarget, clipboardData } = event;
          if (clipboardData.files?.length) {
            event.preventDefault();
            void uploads.picker.commands.addBrowserFiles(Array.from(clipboardData.files));
            return;
          }
          pasted.current = { start: currentTarget.selectionStart, end: currentTarget.selectionEnd };
        }}
        onCaret={input => setCaret(input.selectionStart === input.selectionEnd ? input.selectionStart : undefined)}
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
  );
  const label = sending ? 'Sending…' : pending ? 'Retry message' : 'Send message';
  const actions = (
    <ConversationComposerActions>
      <ComposerAttachmentPicker {...uploads.picker} />
      <SpaceDictation disabled={!members || locked || changed || refused || uploads.busy} onBusy={setDictating}
        onText={words => {
          if (!editor.current || !words.trim() || locked || !members || changed || refused) return;
          const text = `${draft}${draft && !/\s$/u.test(draft) ? ' ' : ''}${words.trim()}`;
          editDraft(text, text.length);
          editor.current.complete(text, text.length);
          setCaret(undefined);
        }} />
      {pending && <Button type="button" variant="cancel" disabled={sending} onClick={clearDraft}>Discard retry</Button>}
      <div className="min-w-0 flex-1" />
      <ConversationComposerSend type="submit" disabled={!canSend} label={label} title={label} />
    </ConversationComposerActions>
  );
  const review = (changed || refused || pending) && !sending && <>
    <p role="alert">{pending ? `Message delivery is unknown. ${changed ? 'The audience changed, so this message cannot be retried.'
      : invalidSession ? 'This session is no longer available for retry.' : 'Retrying uses the same request.'}`
      : changed ? 'The audience changed. Review who can see your message.' : 'The message was refused. Review the audience before trying again.'}</p>
    {!pending && members && <>
      <p className="wrap-anywhere">{others.map(person => <bdi className="mr-(--layout-sm)" key={person.id}>{person.name}</bdi>)}You</p>
      <Button type="button" className="justify-self-start" variant="outline" disabled={loading}
        onClick={() => { setReviewed(members.audience); setRefused(false); }}>Use this audience</Button>
    </>}
  </>;
  return layout(<form className="min-w-0 shrink-0 wrap-anywhere"
    onDragOver={event => { if (event.dataTransfer.types.includes('Files')) event.preventDefault(); }}
    onDropCapture={event => {
      if (!event.dataTransfer.files.length) return;
      event.preventDefault();
      event.stopPropagation();
      void uploads.picker.commands.addBrowserFiles(Array.from(event.dataTransfer.files));
    }} onSubmit={event => { event.preventDefault(); void send(); }}>
    <ConversationComposer>
      <ConversationComposerBody editor={editorField} actions={actions}>
        {unselectedSession && !suggestions.length && <p className={audienceClass} role="status">Choose a session from the @ menu or remove the session address.</p>}
        {targets.length > 1 && <p role="alert">Mention only one session per message.</p>}
        {invalidSession && sessions && !loading && <p role="alert">Choose the session again or remove the outdated mention.</p>}
        {target && sessionUnavailable && <p role="alert">Could not confirm session access.</p>}
        {mentions.length > MENTION_LIMIT && <p role="alert">Up to {MENTION_LIMIT} mentions per message.</p>}
        {uploads.files.length > 0 && <div className="flex max-h-[20dvh] flex-wrap gap-(--layout-xs) overflow-auto">
          {uploads.files.map(file => <Button key={file.filename} type="button" variant="remove" disabled={locked || uploads.busy}
            aria-label={`Remove ${file.filename}`} onClick={() => uploads.remove(file)}>
            <bdi className="truncate">{file.filename}</bdi> ×
          </Button>)}
        </div>}
        {uploads.error && <p role="alert">{uploads.error}</p>}
        {count > MESSAGE_LIMIT && <p role="alert">Messages can be up to {MESSAGE_LIMIT.toLocaleString()} characters.</p>}
        {members && invalidMention && !changed && !refused && !pending &&
          <p role="alert">Remove outdated mentions before sending to this audience.</p>}
      </ConversationComposerBody>
    </ConversationComposer>
  </form>, allowMention, review);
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
  // chat/open identifies session files by index. Invalidate the whole list on change,
  // even when React batches removal and replacement into a single commit.
  const files = message.files;
  const fileListKey = JSON.stringify(files?.map(file => [file.name, file.size, file.media_type]));
  // Markdown may hide names in link destinations or change the label itself.
  // Keep the original Markdown and show verified recipients separately in that case.
  const labels = names.filter(name => !hasMention(text, name) || /[<[*_~`&\\$]/u.test(text));
  return <li><SharedTranscriptMessage author={author} createdAt={message.sent_at} text={message.text}>
    {labels.length > 0 && <p className="flex flex-wrap gap-x-(--layout-sm) text-dialog-hint">
      <span className="sr-only">Mentions: </span>
      {labels.map(name => <bdi key={name}>@{name}</bdi>)}
    </p>}
    {message.target !== undefined && <p className="flex flex-wrap gap-x-(--layout-sm) type-turn-meta text-dialog-hint">
      <span>To shared session</span>
      {message.mine && message.status !== undefined && <span role="status">
        <span aria-hidden="true">· </span><span className="sr-only">Turn status: </span><span>{spaceTurnStatusLabel[message.status]}</span>
      </span>}
    </p>}
    {message.file && !stale && <ChatFile {...{ space, onWithdraw, onRefusal }} id={message.id} file={message.file} mine={message.mine} />}
    {!stale && files && <Fragment key={fileListKey}>
      {files.map((file, index) => <ChatFile key={file.name}
        {...{ space, onWithdraw, onRefusal, file, index }} id={message.id} mine={!message.session && message.mine && index === 0} group={files.length > 1} />)}
    </Fragment>}
    {!message.file && !message.files?.length && message.text === undefined && !message.session && <p>File withdrawn</p>}
  </SharedTranscriptMessage></li>;
}

function ChatFile({ space, id, index, file, mine, group, onWithdraw, onRefusal }: {
  group?: boolean;
  onRefusal: () => void;
  space: string;
  id: number;
  index?: number;
  file: SharedFile;
  mine: boolean;
  onWithdraw: (id: number) => Promise<void>;
}) {
  const [withdrawal, setWithdrawal] = useState<'confirm' | 'pending'>();
  const fileLifetime = useRef<AbortController | null>(null);
  useLayoutEffect(() => {
    const lifetime = new AbortController();
    fileLifetime.current = lifetime;
    // Stop reads in the commit that hides the file, not in passive effect cleanup.
    return () => { lifetime.abort(); fileLifetime.current = null; };
  }, []);
  const read = useCallback((signal: AbortSignal) => {
    const lifetime = fileLifetime.current;
    if (!lifetime) return Promise.reject(new DOMException('File is no longer visible', 'AbortError'));
    const linked = linkSignals([lifetime.signal, signal]);
    return openSharedFile(space, id, file.size, linked.signal, onRefusal, index).finally(linked.release);
  }, [space, id, file.size, onRefusal, index]);

  async function withdraw() {
    if (withdrawal === 'pending') return;
    setWithdrawal('pending');
    await onWithdraw(id);
    setWithdrawal(undefined);
  }

  return <>
    <AttachmentFileActions name={file.name} mediaType={file.media_type} size={file.size} read={read}>
      {mine && !withdrawal && <Button variant="cancel" onClick={() => setWithdrawal('confirm')}>Withdraw…</Button>}
    </AttachmentFileActions>
    <p>{file.size.toLocaleString()} bytes · <bdi>{file.media_type}</bdi></p>
    {mine && withdrawal && <div className="py-(--layout-sm)">
      <p>Withdraw {group ? 'all files in this message' : 'this file'} for everyone? Previously downloaded copies remain.</p>
      <Button disabled={withdrawal === 'pending'} onClick={() => void withdraw()}>
        {withdrawal === 'pending' ? 'Withdrawing…' : 'Withdraw for everyone'}
      </Button>
      <Button variant="cancel" disabled={withdrawal === 'pending'} onClick={() => setWithdrawal(undefined)}>Cancel</Button>
    </div>}
  </>;
}
