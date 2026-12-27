// Durable unsent composer state, keyed by session. Memory provides synchronous restore;
// debounced persistence survives navigation and process death, with exit-time flushing.
// Notify the fleet only when draft presence or persisted content changes, never per key.
// Store staged attachment bytes separately so typing cannot rewrite large payloads.

import { useCallback, useEffect, useSyncExternalStore } from 'react';
import { Directory, Filesystem } from '@capacitor/filesystem';
import { Preferences } from '@capacitor/preferences';
import { bridged } from './bridge';
import type { ComposerPaste } from './paste';
import type { PendingAttachment } from './attachments';
import { readerAt } from './identity-transport';
import { insertImageReferences, referencedAttachments, restoreImageReferences } from './composer-images';
import type { AttachmentOrigin } from './wire.generated';

const DRAFT_MESSAGES_KEY = 'vis.draftMessages';
/** The staged bytes, apart from the words that are rewritten on every pause. */
const DRAFT_ATTACHMENTS_KEY = 'vis.draftAttachments';
/** Sessions that keep a draft message. Oldest-touched entries drop past this. */
const MAX_DRAFT_MESSAGES = 40;
/** Per-message ceiling for collapsed paste bodies; beyond it the paste is dropped. */
const MAX_PASTE_CHARS = 200_000;
/**
 * Attachment payload the store may PERSIST, newest draft message first. Memory
 * keeps every attachment you picked; storage is finite, and blowing its quota on
 * photos would take the typed words down with them.
 */
const MAX_STORED_ATTACHMENT_CHARS = 4_000_000;
const WRITE_DEBOUNCE_MS = 400;

// Filter before clipping: a marker can itself be longer than the preview.
function titleProse(text: string): string {
  return text
    .replace(/\[(?:IMAGE|Image|Pasted) #\d+(?:: [^\]\n]*)?\]/g, ' ')
    .trim()
    .replace(/^(?:\/[\p{L}][\p{L}\p{N}_-]*(?:\s+|$))+/u, '')
    .replace(/\s+/g, ' ');
}

export function sessionTitle(saved?: string | null, ...messages: (string | null | undefined)[]): string {
  const title = titleProse(saved ?? '');
  if (title) return title;
  for (const message of messages) {
    if (!message) continue;
    const line = titleProse(message.split('\n', 1)[0] ?? '');
    if (line) return line.length > 80 ? `${line.slice(0, 79)}…` : line;
  }
  return 'Untitled session';
}

/**
 * A send of a draft that got no answer. The gateway can have the message already, so the
 * same message keeps its key: the gateway answers a known key with the turn it has.
 */
export interface SendAttempt {
  key: string;
  /** `draftContent` of the message, and the app comments that went with it. */
  content: string;
  comments: string;
}

export interface DraftMessage {
  text: string;
  /** Collapsed pastes referenced by `[Pasted #N]` tokens in `text`. */
  pastes: ComposerPaste[];
  /** Highest paste id handed out, so a restored composer keeps numbering. */
  counter: number;
  imageCounter?: number;
  /** Images and files staged in the composer, unsent work exactly like the text. */
  attachments: PendingAttachment[];
  /** Last touched, for pruning. */
  at: number;
  /**
   * Readers only: no draft, but the message just sent. It names an untitled row
   * until the gateway titles the session. It is not unsent work.
   */
  sending?: true;
  missingRecording?: boolean;
  attempt?: SendAttempt;
}

export type DraftMessageStore = Record<string, DraftMessage>;

export const EMPTY_DRAFT_MESSAGE: DraftMessage = {
  text: '',
  pastes: [],
  attachments: [],
  counter: 0,
  at: 0,
};

/**
 * One draft message per (gateway, session): the same sid on another machine is
 * another thread. People who sign in on one browser do not share drafts. The name of
 * the person comes last, because readers split the gateway and the session off the front.
 */
export function draftMessageKey(gatewayBase: string, sid: string): string {
  const reader = readerAt(gatewayBase);
  const key = `${gatewayBase}\u0000${sid}`;
  return reader === null ? key : `${key}\u0000${reader}`;
}

let store: DraftMessageStore | null = null;
// Whether disk has been read. Distinct from `store` being non-null: a write can
// create the in-memory store BEFORE hydration, and that must not be mistaken for
// "there is nothing on disk".
let hydrated = false;
let hydration: Promise<DraftMessageStore> | null = null;
let writeTimer: ReturnType<typeof setTimeout> | null = null;
let dirty = false;
// The bytes signature already on disk (see `persistable`). Typing changes the
// words several times a second and the staged pictures not at all; this is what
// keeps the expensive half of the write out of that loop.
let storedBytes = '';

// Recording ids are immutable. Capacitor backs files with IndexedDB on the web.
const recordings = new Map<string, Promise<boolean>>();
const recordingFile = (id: string) => ({ directory: Directory.LibraryNoCloud, path: `vis-draft-${encodeURIComponent(id)}.bin` });
const recordingErrors = new Set<(key: string) => void>();

export function watchRecordingErrors(listener: (key: string) => void): () => void {
  recordingErrors.add(listener);
  return () => { recordingErrors.delete(listener); };
}

function saveRecording(key: string, file: PendingAttachment): void {
  if (recordings.has(file.id)) return;
  const write = bridged(async () => {
    await Filesystem.writeFile({ ...recordingFile(file.id), data: file.base64.slice(file.base64.indexOf(',') + 1) });
    return true;
  }, () => false, 30_000);
  recordings.set(file.id, write);
  void write.then((saved) => {
    if (saved || recordings.get(file.id) !== write) return;
    recordings.delete(file.id);
    for (const listener of recordingErrors) listener(key);
  });
}

async function restoreRecordings(bytes: StoredBytes): Promise<void> {
  await Promise.all(Object.entries(bytes).map(async ([id, value]) => {
    if (!value.startsWith('recording:')) return;
    const data = await bridged(async () => (await Filesystem.readFile(recordingFile(id))).data, () => '', 10_000);
    if (typeof data === 'string' && data) {
      bytes[id] = value.slice('recording:'.length) + data;
      recordings.set(id, Promise.resolve(true));
    } else delete bytes[id];
  }));
}

// Readers outside the composer — the sessions list asks which empty rows are
// still holding unsent words. They read a SNAPSHOT, replaced whenever they are
// woken (see the notification contract above), because the store itself is
// mutated in place and its identity never moves.
let snapshot: DraftMessageStore = {};
const listeners = new Set<() => void>();

function announce(): void {
  const next = { ...store };
  for (const [key, name] of sendingNames) {
    if (!draftMessageHasUnsent(next[key])) next[key] = { ...EMPTY_DRAFT_MESSAGE, text: name, sending: true };
  }
  snapshot = next;
  for (const listener of listeners) listener();
}

export function subscribe(listener: () => void): () => void {
  listeners.add(listener);
  return () => {
    listeners.delete(listener);
  };
}

/** The bytes half of the store: attachment id -> base64 data URL. */
function parseBytes(raw: string | null): StoredBytes {
  if (!raw) return {};
  try {
    const parsed = JSON.parse(raw) as unknown;
    if (!parsed || typeof parsed !== 'object' || Array.isArray(parsed)) return {};
    const out: StoredBytes = {};
    for (const [id, value] of Object.entries(parsed as Record<string, unknown>)) {
      if (typeof value === 'string' && value) out[id] = value;
    }
    return out;
  } catch {
    return {};
  }
}

/**
 * Attachments a previous run persisted, re-joined with their bytes. `previewUrl`
 * IS the base64 data URL, so it is rebuilt here instead of being stored twice —
 * and a descriptor whose bytes did not survive the budget is DROPPED, because a
 * composer chip with nothing behind it is worse than no chip at all.
 */
function parseAttachments(value: unknown, bytes: StoredBytes): PendingAttachment[] {
  if (!Array.isArray(value)) return [];
  const out: PendingAttachment[] = [];
  for (const item of value) {
    const attachment = (item ?? {}) as Partial<PendingAttachment>;
    if (typeof attachment.id !== 'string') continue;
    const base64 = bytes[attachment.id];
    if (!base64) continue;
    if (typeof attachment.filename !== 'string' || typeof attachment.media_type !== 'string')
      continue;
    out.push({
      id: attachment.id,
      filename: attachment.filename,
      media_type: attachment.media_type,
      native_input: typeof attachment.native_input === 'boolean' ? attachment.native_input : undefined,
      base64,
      previewUrl: base64,
      size: typeof attachment.size === 'number' ? attachment.size : base64.length,
      reference: typeof attachment.reference === 'string' ? attachment.reference : undefined,
      origin: parseOrigin(attachment.origin),
    });
  }
  return out;
}

function parseOrigin(value: unknown): AttachmentOrigin | undefined {
  const { author, delivery, version } = (value ?? {}) as Partial<AttachmentOrigin>;
  if (typeof author !== 'string' || typeof delivery !== 'string' || typeof version !== 'number') return undefined;
  return { author, delivery, version };
}

function parseAttempt(value: unknown): SendAttempt | undefined {
  const { key, content, comments } = (value ?? {}) as Partial<SendAttempt>;
  if (typeof key !== 'string' || typeof content !== 'string' || typeof comments !== 'string') return undefined;
  return { key, content, comments };
}

function parseStore(raw: string | null, bytes: StoredBytes): DraftMessageStore {
  if (!raw) return {};
  try {
    const parsed = JSON.parse(raw) as unknown;
    if (!parsed || typeof parsed !== 'object' || Array.isArray(parsed)) return {};
    const out: DraftMessageStore = {};
    for (const [key, value] of Object.entries(parsed as Record<string, unknown>)) {
      const message = value as Partial<DraftMessage>;
      if (!message || typeof message.text !== 'string') continue;
      out[key] = {
        text: message.text,
        pastes: Array.isArray(message.pastes) ? (message.pastes as ComposerPaste[]) : [],
        attachments: parseAttachments(message.attachments, bytes),
        missingRecording: message.missingRecording === true || Array.isArray(message.attachments) && message.attachments.some(
          (file) => file?.native_input === true && !bytes[file.id],
        ),
        counter: typeof message.counter === 'number' ? message.counter : 0,
        imageCounter: typeof message.imageCounter === 'number' ? message.imageCounter : 0,
        at: typeof message.at === 'number' ? message.at : 0,
        attempt: parseAttempt(message.attempt),
      };
    }
    return out;
  } catch {
    return {};
  }
}

/**
 * Load the store once. Safe to call from every session screen: concurrent
 * callers share the SAME promise, so draft messages are never read twice or raced.
 */
export async function hydrateDraftMessages(): Promise<DraftMessageStore> {
  if (hydrated && store) return store;
  hydration ??= (async () => {
    // Both halves at once: two bounded bridge calls in sequence would double
    // what a silent bridge costs the first composer to open.
    const [raw, rawBytes] = await Promise.all([
      read(DRAFT_MESSAGES_KEY),
      read(DRAFT_ATTACHMENTS_KEY),
    ]);
    const bytes = parseBytes(rawBytes);
    await restoreRecordings(bytes);
    const onDisk = parseStore(raw, bytes);
    // The signature names what DISK holds. Anything already staged in a live
    // composer is newer than disk and unwritten, so it is not counted here.
    storedBytes = persistable(onDisk).signature;
    // A write that landed while we were reading wins: it is newer than disk.
    store = { ...onDisk, ...store };
    hydrated = true;
    announce();
    return store;
  })();
  return hydration;
}

/**
 * One stored key. Bounded: a silent native bridge must not leave the composer
 * without its draft forever (see `lib/bridge.ts`); localStorage holds the same
 * value.
 */
function read(key: string): Promise<string | null> {
  return bridged(
    async () => (await Preferences.get({ key })).value ?? null,
    () => {
      try {
        return globalThis.localStorage?.getItem(key) ?? null;
      } catch {
        return null;
      }
    },
  );
}

/** The draft message for one session, or the empty one. Synchronous after hydration. */
export function peekDraftMessage(key: string): DraftMessage {
  return store?.[key] ?? EMPTY_DRAFT_MESSAGE;
}

/** The draft message for one session, hydrating storage first if needed. */
export async function readDraftMessage(key: string): Promise<DraftMessage> {
  const loaded = await hydrateDraftMessages();
  return loaded[key] ?? EMPTY_DRAFT_MESSAGE;
}

/**
 * Record what is in the composer right now. Empty text with no pastes and no
 * attachments REMOVES the entry — a cleared composer must not resurrect on the
 * next visit.
 */
export function writeDraftMessage(
  key: string,
  message: {
    text: string;
    pastes?: Iterable<ComposerPaste>;
    attachments?: Iterable<PendingAttachment>;
    counter?: number;
    imageCounter?: number;
    /** Omitted, the draft keeps the one it has. */
    attempt?: SendAttempt;
  },
): void {
  const current = (store ??= {});
  // What a reader outside this composer renders: is this session holding unsent
  // work? Compared across the write below, it is the only thing a keystroke can
  // tell them that they did not already know.
  const held = draftMessageHasUnsent(current[key]);
  const text = message.text;
  const pastes = Array.from(message.pastes ?? []).filter(
    (paste) => text.includes(paste.token) && paste.content.length <= MAX_PASTE_CHARS,
  );
  const attachments = Array.from(message.attachments ?? []);
  if (!text.trim() && !pastes.length && !attachments.length) {
    if (!(key in current)) return;
    delete current[key];
  } else {
    const previous = current[key];
    // An annotation can change bytes without changing the attachment id or size.
    if (
      previous &&
      attachments.some((attachment) => {
        const before = previous.attachments.find((item) => item.id === attachment.id);
        return before && before.base64 !== attachment.base64;
      })
    )
      storedBytes = '';
    if (
      previous &&
      previous.text === text &&
      previous.pastes.length === pastes.length &&
      previous.pastes.every((paste, i) => paste.token === pastes[i].token && paste.content === pastes[i].content) &&
      (previous.imageCounter ?? 0) === (message.imageCounter ?? 0) &&
      (!message.attempt || previous.attempt?.key === message.attempt.key) &&
      previous.attachments.length === attachments.length &&
      previous.attachments.every((attachment, index) => attachment === attachments[index])
    )
      return;
    current[key] = {
      text,
      pastes,
      attachments,
      counter: message.counter ?? 0,
      imageCounter: message.imageCounter ?? 0,
      at: Date.now(),
      attempt: message.attempt ?? previous?.attempt,
    };
  }
  dirty = true;
  for (const file of attachments) {
    if (file.native_input) saveRecording(key, file);
  }
  schedule();
  if (draftMessageHasUnsent(current[key]) !== held) announce();
}

// Composers on screen, by draft key. Each owns its live attachments, so a file
// written only to the store would be lost on its next save.
type LiveDraft = {
  attachments: () => PendingAttachment[];
  add: (file: PendingAttachment, maximum: number) => void;
  restore: (message: UnsentMessage) => void;
};
/** A message that left the composer, but whose send failed. */
export type UnsentMessage = Pick<DraftMessage, 'text' | 'pastes' | 'attachments'> & { attempt: SendAttempt };
const liveDrafts = new Map<string, LiveDraft>();

export function holdLiveDraft(key: string, draft: LiveDraft): () => void {
  liveDrafts.set(key, draft);
  return () => {
    if (liveDrafts.get(key) === draft) liveDrafts.delete(key);
  };
}

/** Add one file to a session's draft, open or closed. Text and other files stay. */
export async function addToDraft(
  key: string,
  file: PendingAttachment,
  maximum: number,
): Promise<'added' | 'present' | 'full'> {
  await hydrateDraftMessages();
  const live = liveDrafts.get(key);
  const draft = peekDraftMessage(key);
  const attachments = live?.attachments() ?? draft.attachments;
  const { origin } = file;
  if (origin && attachments.some((held) =>
    held.origin?.delivery === origin.delivery && held.origin.version === origin.version)) return 'present';
  if (attachments.length >= maximum) return 'full';
  if (live) {
    live.add(file, maximum);
    return 'added';
  }
  const staged = insertImageReferences(draft.text, draft.text.length, [file], draft.imageCounter ?? 0);
  writeDraftMessage(key, {
    ...draft,
    text: staged.text,
    attachments: [...attachments, ...staged.attachments],
    imageCounter: staged.counter,
  });
  return 'added';
}

/** Put a message whose send failed back into its draft, open or closed, before newer words. */
export function returnToDraft(key: string, message: UnsentMessage): void {
  const live = liveDrafts.get(key);
  if (live) {
    live.restore(message);
    return;
  }
  const draft = peekDraftMessage(key);
  const restored = restoreImageReferences(
    draft.text, draft.attachments, message.text, message.attachments, draft.imageCounter ?? 0,
  );
  writeDraftMessage(key, {
    text: [restored.text, draft.text].filter(Boolean).join('\n\n'),
    pastes: [...message.pastes, ...draft.pastes],
    attachments: restored.attachments,
    counter: Math.max(draft.counter, ...message.pastes.map((paste) => paste.id)),
    imageCounter: restored.counter,
    attempt: message.attempt,
  });
}

/** What a send of this draft gives the gateway. Two equal drafts give equal text. */
export function draftContent({ text, pastes, attachments }: Pick<DraftMessage, 'text' | 'pastes' | 'attachments'>): string {
  return JSON.stringify([
    text.trim(),
    pastes.filter((paste) => text.includes(paste.token)).map((paste) => [paste.token, paste.content.length]),
    referencedAttachments(text, attachments).map((file) => [file.id, file.base64.length]),
  ]);
}

/** Whether the draft still holds exactly the message that went out with `sendKey`. */
export function draftHoldsSend(key: string, sendKey: string): boolean {
  const draft = peekDraftMessage(key);
  return draft.attempt?.key === sendKey && draft.attempt.content === draftContent(draft);
}

/** Forget one session's draft message (it was sent, or its session is gone). */
export function clearDraftMessage(key: string): void {
  writeDraftMessage(key, { text: '' });
}

/**
 * This draft message is unsent work. An attachment with no words counts: the
 * picture you picked before walking away is as unsent as a typed sentence, and
 * a list that only looks at `text` drops the session holding it.
 */
export function draftMessageHasUnsent(message: DraftMessage | undefined): boolean {
  return Boolean(
    message && !message.sending && (message.missingRecording || message.text.trim() || message.attachments.length > 0),
  );
}

/**
 * Sessions of ONE gateway holding unsent words right now, ascending by id.
 *
 * The single fact about the navigator list the gateway cannot know. It rides
 * down with every list read (`dirty=`), so the row of an untitled session whose
 * composer is full is KEPT and banded by whoever owns the order, instead of
 * being hidden there and rescued back here. Sorted, because the same overlay
 * has to be the same STRING: it is part of the key a window's validator is
 * pinned under.
 */
export function dirtySessionIds(gatewayBase: string): string[] {
  const prefix = `${gatewayBase}\u0000`;
  const ids = new Set<string>();
  // Another person on this browser can have drafts for the same gateway.
  const add = (key: string) => {
    if (!key.startsWith(prefix)) return;
    const [sid] = key.slice(prefix.length).split('\u0000');
    if (draftMessageKey(gatewayBase, sid) === key) ids.add(sid);
  };
  for (const [key, message] of Object.entries(store ?? {})) {
    if (draftMessageHasUnsent(message)) add(key);
  }
  for (const key of sending.keys()) add(key);
  return [...ids].sort();
}

// Messages on their way to the gateway, by draft key. Send clears the draft at
// once, but until the POST answers, the gateway may not yet count the turn. An
// untitled new session would then drop out of the list and come back a moment
// later. So a send in flight keeps the session in the overlay, like a draft.
const sending = new Map<string, number>();
// The text of the newest message on its way, by draft key. The gateway titles the
// session when it starts the turn, before the POST answers. Until then the row of
// an untitled session keeps the name its draft gave it, not "Untitled session".
const sendingNames = new Map<string, string>();

/** Keep the session listed and named while its message is sent. Call the result when the POST settles. */
export function holdSending(key: string, name = ''): () => void {
  sending.set(key, (sending.get(key) ?? 0) + 1);
  if (name.trim()) {
    sendingNames.set(key, name);
    announce();
  }
  let held = true;
  return () => {
    if (!held) return;
    held = false;
    const left = (sending.get(key) ?? 1) - 1;
    if (left > 0) {
      sending.set(key, left);
      return;
    }
    sending.delete(key);
    if (sendingNames.delete(key)) announce();
  };
}
function prune(current: DraftMessageStore): DraftMessageStore {
  const keys = Object.keys(current);
  if (keys.length <= MAX_DRAFT_MESSAGES) return current;
  const kept = keys
    .sort((a, b) => (current[b]?.at ?? 0) - (current[a]?.at ?? 0))
    .slice(0, MAX_DRAFT_MESSAGES);
  const out: DraftMessageStore = {};
  for (const key of kept) out[key] = current[key];
  return out;
}

/** What a message stores about an attachment: everything except the bytes. */
type StoredAttachment = Omit<PendingAttachment, 'previewUrl' | 'base64'>;
type StoredMessage = Omit<DraftMessage, 'attachments'> & { attachments: StoredAttachment[] };
/** The bytes, by attachment id — the half of the store that typing never touches. */
type StoredBytes = Record<string, string>;

/**
 * What goes to disk, split by how often it changes: the words (rewritten on
 * every pause in typing) and the bytes (rewritten only when a picture is staged
 * or removed).
 *
 * Attachments are base64, so a couple of photos dwarf every word in the store:
 * past the budget the NEWEST draft messages keep their attachments and older
 * ones are persisted as text alone. Memory is untouched — dropping a picture
 * from storage must never drop it from a composer you are still looking at.
 *
 * `signature` names the bytes payload without holding it: the same ids, of the
 * same lengths, in the same order produce byte-identical JSON, which is what
 * lets the flush skip writing it again.
 */
function persistable(current: DraftMessageStore): {
  messages: Record<string, StoredMessage>;
  bytes: StoredBytes;
  signature: string;
} {
  const messages: Record<string, StoredMessage> = {};
  const bytes: StoredBytes = {};
  const staged: string[] = [];
  let budget = MAX_STORED_ATTACHMENT_CHARS;
  const newestFirst = Object.keys(current).sort(
    (a, b) => (current[b]?.at ?? 0) - (current[a]?.at ?? 0),
  );
  for (const key of newestFirst) {
    const message = current[key];
    const attachments: StoredAttachment[] = [];
    for (const attachment of message.attachments) {
      if (attachment.native_input) {
        bytes[attachment.id] = `recording:${attachment.base64.slice(0, attachment.base64.indexOf(',') + 1)}`;
      } else {
        if (attachment.base64.length > budget) continue;
        budget -= attachment.base64.length;
        bytes[attachment.id] = attachment.base64;
      }
      staged.push(`${attachment.id}:${attachment.base64.length}`);
      attachments.push({
        id: attachment.id,
        filename: attachment.filename,
        media_type: attachment.media_type,
        size: attachment.size,
        reference: attachment.reference,
        native_input: attachment.native_input,
        origin: attachment.origin,
      });
    }
    messages[key] = { ...message, attachments };
  }
  return { messages, bytes, signature: staged.join(',') };
}

function schedule(): void {
  if (writeTimer) clearTimeout(writeTimer);
  writeTimer = setTimeout(() => void flushDraftMessages(), WRITE_DEBOUNCE_MS);
}

/**
 * Mirror one key into localStorage, SYNCHRONOUSLY. The last flush before the
 * app dies happens inside `pagehide`, where even a microtask may not get to
 * run, and losing that flush is exactly the bug.
 */
function mirror(key: string, value: string): void {
  try {
    globalThis.localStorage?.setItem(key, value);
  } catch {
    // Private-mode/quota: the plugin write is still worth attempting.
  }
}

/** The durable half of the same write, bounded like every bridge call. */
function push(key: string, value: string): Promise<void> {
  return bridged(
    async () => {
      await Preferences.set({ key, value });
    },
    // Already mirrored to localStorage above.
    () => undefined,
  );
}

/**
 * Persist now. The words go every time; the BYTES only when the staged set
 * itself changed.
 *
 * Typing beside a staged photo changes the text and nothing else, so
 * re-serializing that photo and pushing the same megabytes through
 * `localStorage` and the native bridge into `UserDefaults` at every pause in
 * typing bought a payload byte-identical to the one already on disk — and cost
 * the composer a visible stall on the phone every time.
 *
 * This is also where the WORDS reach a reader outside the composer: persisting
 * is the one moment they are settled — every pause in typing, and every way out
 * of the screen — so the sessions list is woken here rather than per keystroke.
 */
export async function flushDraftMessages(): Promise<void> {
  if (writeTimer) {
    clearTimeout(writeTimer);
    writeTimer = null;
  }
  if (!dirty || !store) return;
  dirty = false;
  store = prune(store);
  announce();
  const { messages, bytes, signature } = persistable(store);
  const words = JSON.stringify(messages);
  // Bytes FIRST: a kill between the two writes may then orphan bytes — harmless,
  // and replaced by the next write of the set — but never leaves a descriptor
  // pointing at a picture that is not there.
  const staged = signature === storedBytes ? null : JSON.stringify(bytes);
  if (staged !== null) mirror(DRAFT_ATTACHMENTS_KEY, staged);
  mirror(DRAFT_MESSAGES_KEY, words);
  if (staged !== null) {
    storedBytes = signature;
    await push(DRAFT_ATTACHMENTS_KEY, staged);
  }
  await push(DRAFT_MESSAGES_KEY, words);
  await Promise.all([...recordings].map(async ([id, write]) => {
    await write;
    if (recordings.get(id) !== write || Object.values(store ?? {}).some((m) => m.attachments.some((a) => a.id === id))) return;
    recordings.delete(id);
    await bridged(() => Filesystem.deleteFile(recordingFile(id)), () => undefined);
  }));
}

let listening = false;

/** Flush on every exit the platform gives us. Idempotent. */
export function watchDraftMessageExits(): void {
  if (listening || typeof document === 'undefined') return;
  listening = true;
  const flush = () => void flushDraftMessages();
  document.addEventListener('visibilitychange', () => {
    if (document.visibilityState === 'hidden') flush();
  });
  globalThis.addEventListener?.('pagehide', flush);
  globalThis.addEventListener?.('beforeunload', flush);
}

/**
 * The draft messages this device is holding. Hidden lists do not subscribe;
 * becoming visible reads the latest snapshot without delaying persistence.
 *
 * The sessions list needs them: a session you typed into and left is EMPTY on
 * the gateway, and an empty session is hidden — so without this the words (and
 * the session that owns them) were unreachable from the list. Hydration is
 * kicked off here too, because the list may be the first screen to ask.
 */
export function useDraftMessages(isVisible: boolean): DraftMessageStore {
  useEffect(() => {
    void hydrateDraftMessages();
  }, []);
  const subscribeVisible = useCallback(
    (listener: () => void) => (isVisible ? subscribe(listener) : () => {}),
    [isVisible],
  );
  return useSyncExternalStore(
    subscribeVisible,
    () => snapshot,
    () => snapshot,
  );
}
