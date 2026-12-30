// The sessions list has to know which empty rows are holding unsent words, and
// it lives outside the composer that writes them. These pin the store's
// notification contract: without it a row typed into stays hidden until the
// next full reload, which is the bug that stranded the words in the first place.

import { beforeEach, describe, expect, it, vi } from 'vitest';

// `vi.mock` factories run at import time, before module-scope `const`s of this
// file exist — the shared state has to be hoisted with them.
const native = vi.hoisted(() => ({
  files: new Map<string, string>(),
  store: new Map<string, string>(),
  /** Every native write, in order: which key it landed on and what it carried. */
  writes: [] as { key: string; value: string }[],
}));

vi.mock('@capacitor/filesystem', () => ({
  Directory: { LibraryNoCloud: 'LIBRARY_NO_CLOUD' },
  Filesystem: {
    writeFile: async ({ path, data }: { path: string; data: string }) => native.files.set(path, data),
    readFile: async ({ path }: { path: string }) => ({ data: native.files.get(path) }),
    deleteFile: async ({ path }: { path: string }) => native.files.delete(path),
  },
}));

vi.mock('@capacitor/preferences', () => ({
  Preferences: {
    get: async ({ key }: { key: string }) => ({ value: native.store.get(key) ?? null }),
    set: async ({ key, value }: { key: string; value: string }) => {
      native.store.set(key, value);
      native.writes.push({ key, value });
    },
    remove: async ({ key }: { key: string }) => {
      native.store.delete(key);
    },
  },
}));

import {
  clearDraftMessage,
  dirtySessionIds,
  draftContent,
  draftMessageHasUnsent,
  draftMessageKey,
  flushDraftMessages,
  holdSending,
  hydrateDraftMessages,
  peekDraftMessage,
  returnToDraft,
  type DraftMessage,
  subscribe,
  writeDraftMessage,
  watchRecordingErrors,
} from './draft-messages';
import type { PendingAttachment } from './attachments';

const key = draftMessageKey('http://studio.local:7890', 'abc');

describe('draft message subscribers', () => {
  beforeEach(async () => {
    native.store.clear();
    await hydrateDraftMessages();
    clearDraftMessage(key);
  });

  it('keeps edits to a design annotation when its label stays the same', () => {
    const token = '[Pasted:aaaaaaaaaaaa: Design · Full]';
    for (const content of ['35px', '29px']) {
      writeDraftMessage(key, { text: token, pastes: [{ id: 'aaaaaaaaaaaa', token, content }] });
    }
    expect(peekDraftMessage(key).pastes[0].content).toBe('29px');
  });

  it('notifies on write and on clear, with the new text already readable', async () => {
    const seen: string[] = [];
    const stop = subscribe(() => {
      seen.push(peekDraftMessage(key).text);
    });

    writeDraftMessage(key, { text: 'half a thought' });
    expect(seen).toEqual(['half a thought']);

    clearDraftMessage(key);
    expect(seen).toEqual(['half a thought', '']);

    stop();
    writeDraftMessage(key, { text: 'after unsubscribe' });
    expect(seen).toHaveLength(2);
  });

  // Regression, reported from the phone ("writing in the input of the companion
  // app hangs for half a second, many times, on iOS"): every keystroke woke the
  // sessions list, which stays mounted behind the open transcript, and it re-ran
  // its fleet-wide filter and sort per character for a screen nobody can see.
  // A reader outside the composer learns that a row turned dirty, and learns the
  // words when they are persisted — never once per character in between.
  it('wakes a reader when the row turns dirty and when the words land, not per keystroke', async () => {
    const snapshots: DraftMessage[] = [];
    const stop = subscribe(() => {
      snapshots.push(peekDraftMessage(key));
    });
    writeDraftMessage(key, { text: 'o' });
    writeDraftMessage(key, { text: 'on' });
    writeDraftMessage(key, { text: 'one' });
    expect(snapshots).toHaveLength(1);

    await flushDraftMessages();
    stop();
    expect(snapshots).toHaveLength(2);
    // Each wake carries a NEW object, or a memoised row would not repaint.
    expect(snapshots[0]).not.toBe(snapshots[1]);
    expect(snapshots[1].text).toBe('one');
  });
});

// An unsent message is not only text. A picture staged in the composer was
// dropped the moment the screen unmounted: the store kept the words, forgot the
// image, and a session holding nothing but that image did not even count as
// unsent work — so its row was hidden as "empty".
describe('draft message attachments', () => {
  const image = (name: string): PendingAttachment => {
    const base64 = `data:image/png;base64,${name}`;
    return {
      id: `id-${name}`,
      filename: `${name}.png`,
      media_type: 'image/png',
      base64,
      previewUrl: base64,
      size: base64.length,
    };
  };

  beforeEach(async () => {
    native.store.clear();
    await hydrateDraftMessages();
    clearDraftMessage(key);
  });

  it('recovers the body of a saved paste without a usable key', async () => {
    const token = '[Pasted: unbound]';
    native.store.set('vis.draftMessages', JSON.stringify({
      [key]: { text: `before ${token} after`, pastes: [{ token, content: 'unsent words' }] },
    }));
    vi.resetModules();
    const reloaded = await import('./draft-messages');
    const draft = await reloaded.readDraftMessage(key);
    expect(draft.pastes[0]?.content).toBe('unsent words');
    expect(draft.text).toBe(`before ${draft.pastes[0].token} after`);
    expect(draft.text).not.toContain(token);
    reloaded.clearDraftMessage(key);
  });

  it.each([4, 4_000_004])('restores a native recording (%i chars) and removes its bytes on clear', async (length) => {
    const base64 = `data:audio/wav;base64,${'A'.repeat(length)}`;
    const audio = { id: `recording-${length}`, filename: 'clip.wav', media_type: 'audio/wav', native_input: true,
      base64, previewUrl: base64, size: length * 3 / 4 };
    writeDraftMessage(key, { text: '', attachments: [audio] });
    await flushDraftMessages();
    vi.resetModules();
    const reloaded = await import('./draft-messages');
    const [restored] = (await reloaded.readDraftMessage(key)).attachments;
    expect(restored?.native_input).toBe(true);
    expect(restored?.base64 === base64).toBe(true);
    reloaded.clearDraftMessage(key);
    await reloaded.flushDraftMessages();
    expect(native.files.size).toBe(0);
  });

  it('keeps the key of a send without an answer when the app starts again', async () => {
    const draft = { text: 'Fix the bug', pastes: [], attachments: [] };
    const attempt = { key: 'companion:1', content: draftContent(draft), comments: '[]' };
    returnToDraft(key, { ...draft, attempt });
    await flushDraftMessages();
    vi.resetModules();
    const reloaded = await import('./draft-messages');
    await reloaded.hydrateDraftMessages();
    expect(reloaded.peekDraftMessage(key)).toMatchObject({ text: 'Fix the bug', attempt });
    expect(reloaded.draftHoldsSend(key, 'companion:1')).toBe(true);
    // The next draft is another message.
    reloaded.clearDraftMessage(key);
    reloaded.writeDraftMessage(key, { text: 'Fix the bug' });
    expect(reloaded.peekDraftMessage(key).attempt).toBeUndefined();
  });

  it('warns the active composer on a failed recording write and keeps the recording in memory', async () => {
    const { Filesystem } = await import('@capacitor/filesystem');
    const write = vi.spyOn(Filesystem, 'writeFile').mockRejectedValueOnce(new Error('quota'));
    const warn = vi.fn();
    const stop = watchRecordingErrors(warn);
    try {
      const base64 = 'data:audio/wav;base64,AQID';
      const clip = { id: 'quota', filename: 'clip.wav', media_type: 'audio/wav', native_input: true,
        base64, previewUrl: base64, size: 3 };
      writeDraftMessage(key, { text: '', attachments: [clip] });
      await flushDraftMessages();
      expect(warn).toHaveBeenCalledWith(key);
      expect(peekDraftMessage(key).attachments).toEqual([clip]);
    } finally {
      stop();
      write.mockRestore();
    }
  });

  it('keeps a recording-only session visible when the file could not be restored', async () => {
    const base64 = 'data:video/mp4;base64,AQID';
    const clip = { id: 'video', filename: 'clip.mp4', media_type: 'video/mp4', native_input: true,
      base64, previewUrl: base64, size: 3 };
    writeDraftMessage(key, { text: '', attachments: [clip] });
    await flushDraftMessages();
    native.files.clear();
    vi.resetModules();
    const reloaded = await import('./draft-messages');
    const message = await reloaded.readDraftMessage(key);
    expect(message.attachments).toEqual([]);
    expect(message.missingRecording).toBe(true);
    expect(reloaded.draftMessageHasUnsent(message)).toBe(true);
  });

  it('holds an image with no words, and calls it unsent', () => {
    writeDraftMessage(key, { text: '', attachments: [image('shot')] });
    expect(peekDraftMessage(key).attachments).toEqual([image('shot')]);
    expect(draftMessageHasUnsent(peekDraftMessage(key))).toBe(true);
  });

  it('forgets the message once the last word AND the last attachment are gone', () => {
    writeDraftMessage(key, { text: 'look', attachments: [image('shot')] });
    writeDraftMessage(key, { text: '', attachments: [] });
    expect(peekDraftMessage(key).attachments).toEqual([]);
    expect(draftMessageHasUnsent(peekDraftMessage(key))).toBe(false);
  });

  it('survives a restart, preview rebuilt from the stored data URL', async () => {
    writeDraftMessage(key, { text: 'look at this', attachments: [image('shot')] });
    await flushDraftMessages();

    vi.resetModules();
    const reloaded = await import('./draft-messages');
    const message = await reloaded.readDraftMessage(key);
    expect(message.text).toBe('look at this');
    expect(message.attachments).toEqual([image('shot')]);
  });
});

// Regression: typing beside a staged photo re-wrote the photo. Every keystroke
// marked the store dirty, and the flush behind it serialized the whole base64
// back into localStorage AND pushed the same megabytes across the native bridge
// into UserDefaults — so writing a sentence next to an attached image stalled
// the iOS composer for seconds at every pause in typing, to store a payload
// identical to the one already on disk.
describe('draft message bytes', () => {
  const photo: PendingAttachment = (() => {
    const base64 = `data:image/jpeg;base64,${'A'.repeat(4096)}`;
    return {
      id: 'id-photo',
      filename: 'IMG_0421.jpeg',
      media_type: 'image/jpeg',
      base64,
      previewUrl: base64,
      size: 3072,
    };
  })();

  const written = () => native.writes.map((write) => write.key);

  beforeEach(async () => {
    native.store.clear();
    await hydrateDraftMessages();
    clearDraftMessage(key);
    await flushDraftMessages();
    native.store.clear();
    native.writes.length = 0;
  });

  it('writes the bytes once, and not again while only the words change', async () => {
    writeDraftMessage(key, { text: 'look at', attachments: [photo] });
    await flushDraftMessages();
    expect(written()).toContain('vis.draftAttachments');

    native.writes.length = 0;
    for (const text of ['look at t', 'look at th', 'look at this']) {
      writeDraftMessage(key, { text, attachments: [photo] });
      await flushDraftMessages();
    }
    expect(written()).toEqual(['vis.draftMessages', 'vis.draftMessages', 'vis.draftMessages']);
    expect(native.writes.some((write) => write.value.includes(photo.base64))).toBe(false);
  });

  it('persists image labels, counters and same-size edited bytes without renumbering', async () => {
    const image = { ...photo, reference: '[IMAGE:gggggggggggg]' };
    writeDraftMessage(key, { text: image.reference, attachments: [image] });
    await flushDraftMessages();
    const edited = { ...image, base64: image.base64.replaceAll('A', 'B') };
    writeDraftMessage(key, { text: image.reference, attachments: [edited] });
    await flushDraftMessages();
    expect(JSON.parse(native.store.get('vis.draftAttachments')!)[image.id]).toBe(edited.base64);
    const saved = JSON.parse(native.store.get('vis.draftMessages')!)[key];
    expect(saved).not.toHaveProperty('imageCounter');
    expect(saved.attachments[0].reference).toBe('[IMAGE:gggggggggggg]');
    expect(peekDraftMessage(key).attachments[0].base64).toBe(edited.base64);
  });

  it('writes them again the moment the staged set itself changes', async () => {
    writeDraftMessage(key, { text: 'look at this', attachments: [photo] });
    await flushDraftMessages();
    native.writes.length = 0;

    writeDraftMessage(key, { text: 'look at this', attachments: [] });
    await flushDraftMessages();
    expect(written()).toContain('vis.draftAttachments');
    expect(peekDraftMessage(key).attachments).toEqual([]);
  });
});

// The list is the GATEWAY's now — which rows it holds and in what order — and
// the one fact it cannot see is which of them hold words typed on THIS device.
// That fact rides down with every list read, so what it names has to be exactly
// the sessions of that gateway that are really holding something.
describe('the overlay a device sends the gateway', () => {
  const home = 'http://studio.local:7890';
  const mine = ['abc', 'aaa', 'bbb'].map((sid) => draftMessageKey(home, sid));
  const away = draftMessageKey('http://laptop.local:7890', 'zzz');
  const photo = (): PendingAttachment => ({
    id: 'id-shot',
    filename: 'shot.png',
    media_type: 'image/png',
    base64: 'data:image/png;base64,shot',
    previewUrl: 'data:image/png;base64,shot',
    size: 26,
  });

  beforeEach(async () => {
    await hydrateDraftMessages();
    for (const id of [...mine, away]) clearDraftMessage(id);
  });

  it('names the sessions of this gateway that hold something, and nobody else', () => {
    writeDraftMessage(mine[0], { text: 'half a thought' });
    // Whitespace is not unsent work; a staged picture with no words is.
    writeDraftMessage(mine[1], { text: '   ' });
    writeDraftMessage(mine[2], { text: '', attachments: [photo()] });
    // The same sid on another machine is another thread, in another list.
    writeDraftMessage(away, { text: 'elsewhere' });

    expect(dirtySessionIds(home)).toEqual(['abc', 'bbb']);
  });

  it('answers the same string for the same overlay, so a validator can be pinned to it', () => {
    writeDraftMessage(mine[2], { text: 'second' });
    writeDraftMessage(mine[0], { text: 'first' });

    expect(dirtySessionIds(home).join(',')).toBe('abc,bbb');
  });

  it('keeps a session whose message is still on its way, after its draft is cleared', () => {
    // Send clears the draft before the gateway counts the turn. Without the hold,
    // an untitled new session drops out of the list and comes back a moment later.
    const release = holdSending(mine[1]);
    clearDraftMessage(mine[1]);
    expect(dirtySessionIds(home)).toEqual(['aaa']);

    const second = holdSending(mine[1]);
    release();
    release();
    expect(dirtySessionIds(home)).toEqual(['aaa']);
    second();
    expect(dirtySessionIds(home)).toEqual([]);
  });
});
