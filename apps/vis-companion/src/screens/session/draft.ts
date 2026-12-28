import {
  type SetStateAction, useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState,
} from 'react';
import type { ComposerEditorElement } from '../../components/composer-box';
import { attachmentUploadKey } from '../../lib/attachment-identity';
import { memberAttachmentRefusal, type PendingAttachment } from '../../lib/attachments';
import { insertCommentReferences } from '../../lib/composer-comments';
import { detachLostReferences, insertImageReferences } from '../../lib/composer-images';
import { watchComposerInputDiagnostics } from '../../lib/diagnostics';
import { Reading } from '../../lib/dictation-preview';
import {
  flushDraftMessages, holdLiveDraft, peekDraftMessage, readDraftMessage, watchDraftMessageExits, watchRecordingErrors,
  writeDraftMessage,
} from '../../lib/draft-messages';
import type { ComposerPaste } from '../../lib/paste';
import { useSafeBottomStyle } from '../../lib/viewport';
import { currentConnection } from './conversation';
import { withDictation } from './dictation';
import type { SessionParts } from './model';

export function useDraft({
  route: { subscriptions, sid },
  conversation: { draftMessageId },
  sessionSurfaces: { pendingComments },
}: Pick<SessionParts, 'route' | 'conversation' | 'sessionSurfaces'>) {
  // Dictated audio waiting for a transcript is filed under the SAME identity as
  // the draft message, because that is what it becomes: unsent words belonging
  // to this gateway's copy of this session.
  const voiceMailboxId = draftMessageId;
  // The composer footer carries `--safe-bottom` itself; see `useSafeBottomStyle`.
  const safeBottomStyle = useSafeBottomStyle();
  const composerRef = useRef<ComposerEditorElement>(null);
  // Staged files are part of the unsent message, not a side effect of the screen:
  // they are seeded from the stored draft message on the FIRST frame, exactly like
  // its text, so leaving and reopening a session does not eat the picture.
  const [attachments, setAttachmentsSnapshot] = useState<PendingAttachment[]>(() => [
    ...peekDraftMessage(draftMessageId).attachments,
  ]);
  const attachmentsRef = useRef(attachments);
  const imageCounterRef = useRef(peekDraftMessage(draftMessageId).imageCounter ?? 0);
  // This snapshot drives suggestions, not the native editor. Typing updates it
  // at transition priority so the screen cannot block the next keyboard event.
  const predictionTurn = useRef<string | null>(null);
  const suggestion = useMemo(() => subscriptions.promptSuggestion?.(sid), [subscriptions, sid]);
  const [prediction, setPrediction] = useState(() => suggestion?.text ?? '');
  const [prompt, setPromptSnapshot] = useState(() => peekDraftMessage(draftMessageId).text);
  // The editor shows the hypothesis, but only confirmed words belong in storage.
  const provisional = useRef<{ draft: string; shown: string; reading: Reading } | null>(null);
  const confirmedText = useCallback((value: string) => {
    const preview = provisional.current;
    return preview?.shown === value ? preview.draft : value;
  }, []);
  const dismissPrediction = useCallback(() => {
    predictionTurn.current = null;
    subscriptions.dismissPromptSuggestion?.(sid);
    setPrediction('');
  }, [subscriptions, sid]);
  const setPrompt = useCallback(
    (change: SetStateAction<string>) => {
      const textarea = composerRef.current;
      const current = confirmedText(textarea?.value ?? peekDraftMessage(draftMessageId).text);
      provisional.current?.reading.remove();
      provisional.current = null;
      const next = typeof change === 'function' ? change(current) : change;
      // Application edits are immediate, even if the rendering snapshot is behind
      // (including an empty snapshot while sending a newly typed message).
      if (textarea && textarea.value !== next) textarea.value = next;
      // Programmatic rewrites land here too: dictation, slash handling, restores.
      // A lost token DETACHES its payload instead of destroying bytes the human
      // may not be able to pick again; `removeAttachment` and deleting the marker
      // itself stay the only deletions.
      const detached = detachLostReferences(next, attachmentsRef.current);
      if (detached !== attachmentsRef.current) {
        attachmentsRef.current = detached;
        setAttachmentsSnapshot(detached);
        if (!detached.some((attachment) => attachment.reference)) imageCounterRef.current = 0;
      }
      setPromptSnapshot(next);
    },
    [confirmedText, draftMessageId],
  );
  // A new comment puts its marker at the caret of the message, so the human can
  // place it in the text. A marker that is already there stays.
  const placedCommentsRef = useRef(new Set<string>());
  useEffect(() => {
    const placed = placedCommentsRef.current;
    const editor = composerRef.current;
    const current = editor?.value ?? prompt;
    const fresh = [];
    // A file name or title may itself contain a closing bracket.
    const markers = Array.from(current.matchAll(/\[COMMENT /g), (match) => match.index);
    for (const comment of pendingComments) {
      if (placed.has(comment.key)) continue;
      placed.add(comment.key);
      if (!markers.some((at) => current.startsWith(comment.reference, at))) fresh.push(comment);
    }
    if (!fresh.length) return;
    const staged = insertCommentReferences(current, editor?.selectionStart ?? current.length, fresh);
    setPrompt(staged.text);
    editor?.setSelectionRange(staged.caret, staged.caret);
  }, [pendingComments, prompt, setPrompt]);

  const [readyDraft, setReadyDraft] = useState<string>();
  const draftMessageReady = readyDraft === draftMessageId;
  // Input handlers need the current status even before the next render.
  const draftMessageReadyRef = useRef<string | null>(null);

  // Seed only on a session change. A deferred typing snapshot must never write
  // back over newer native text, marked text or an unreported iOS correction.
  useLayoutEffect(() => {
    predictionTurn.current = suggestion?.tid ?? null;
    const textarea = composerRef.current;
    const text = peekDraftMessage(draftMessageId).text;
    provisional.current?.reading.remove();
    provisional.current = null;
    if (textarea && textarea.value !== text) textarea.value = text;
  }, [draftMessageId, suggestion]);
  const paintPreview = useCallback((voicePreview: string) => {
    const editor = composerRef.current;
    if (!editor || !voicePreview) return;
    const previous = provisional.current;
    const draft = previous?.draft ?? editor.value;
    const shown = withDictation(draft, voicePreview);
    const reading = previous?.reading ?? new Reading();
    if (reading.host.parentNode !== editor) {
      editor.value = draft.trimEnd();
      editor.append(reading.host);
    }
    reading.paint(shown.slice(draft.trimEnd().length));
    provisional.current = { draft, shown, reading };
    editor.scrollTop = editor.scrollHeight;
  }, []);

  return {
    voiceMailboxId, safeBottomStyle, composerRef, attachments, setAttachmentsSnapshot, attachmentsRef,
    imageCounterRef, predictionTurn, suggestion, prediction, setPrediction, prompt, setPromptSnapshot,
    provisional, confirmedText, dismissPrediction, setPrompt, setReadyDraft, draftMessageReady,
    draftMessageReadyRef, paintPreview,
  };
}

export function useDraftAttachments({
  route: { client, subscriptions, sid },
  conversation: { draftMessageId, isArchived },
  draft: { composerRef, setAttachmentsSnapshot, attachmentsRef, imageCounterRef, setPrompt },
  readStatus: { isActive },
}: Pick<SessionParts, 'route' | 'conversation' | 'draft' | 'readStatus'>) {
  const intakeGenerationRef = useRef(0);
  useLayoutEffect(() => {
    intakeGenerationRef.current += 1;
    return () => {
      intakeGenerationRef.current += 1;
      for (const attachment of attachmentsRef.current) {
        client.discardDraftUpload(sid, attachment, true);
      }
    };
  }, [client, draftMessageId, isActive, sid, attachmentsRef]);
  const setAttachments = useCallback(
    (update: SetStateAction<PendingAttachment[]>, outgoing: PendingAttachment[] = []) => {
      const previous = attachmentsRef.current;
      const next = typeof update === 'function' ? update(previous) : update;
      // Send takes ownership of its uploads before the draft is cleared.
      const keep = new Set([...next, ...outgoing].map(attachmentUploadKey));
      for (const attachment of previous) {
        if (!keep.has(attachmentUploadKey(attachment))) client.discardDraftUpload(sid, attachment);
      }
      attachmentsRef.current = next;
      setAttachmentsSnapshot(next);
    },
    [client, sid, attachmentsRef, setAttachmentsSnapshot],
  );
  const stageAttachments = useCallback(
    (incoming: PendingAttachment[], maximum: number) => {
      const held = attachmentsRef.current;
      const accepted = incoming.slice(0, Math.max(0, maximum - held.length));
      const refusal = client.isMember ? memberAttachmentRefusal([...held, ...accepted]) : null;
      if (refusal) return refusal;
      const editor = composerRef.current;
      const text = editor?.value ?? '';
      const staged = insertImageReferences(
        text,
        editor?.selectionStart ?? text.length,
        accepted,
        imageCounterRef.current,
      );
      imageCounterRef.current = staged.counter;
      setAttachments([...held, ...staged.attachments]);
      setPrompt(staged.text);
      editor?.setSelectionRange(staged.caret, staged.caret);
      if (sid && isActive && !isArchived && staged.attachments.length && currentConnection(subscriptions, sid)) {
        for (const attachment of staged.attachments) {
          client.stageTurnAttachment(sid, attachment);
        }
      }
      return null;
    },
    [
  client, isActive, isArchived, setAttachments, setPrompt, sid, subscriptions, composerRef,
  attachmentsRef, imageCounterRef,
],
  );
  // Native hides two distinct acts behind one composer control, so the plus has
  // to ask which one: the OS gallery sheet never opens a shutter.
  const [pastes, setPastes] = useState<Map<number, ComposerPaste>>(
    () => new Map(peekDraftMessage(draftMessageId).pastes.map((paste) => [paste.id, paste])),
  );
  // A paste chip is a HANDLE on its payload, not a tombstone: tapping it opens the
  // content for editing. The selected domain object stays here; the editor owns its
  // unsaved textarea draft and reports content only when the user commits it.
  const [editingPaste, setEditingPaste] = useState<ComposerPaste | null>(null);
  // The paste editor is absolute inside this screen's positioned root, so it
  // inherits the app shell's keyboard pin without a second viewport listener or
  // a lagging fixed WebKit layer.
  const [notice, setComposerNotice] = useState<string | { settingId?: string; message: string; recording?: Blob } | null>(null);
  const composerNotice = typeof notice === 'string' ? notice : notice?.message;
  // A drag carrying files is over the composer: the box has to say so, or the
  // reader is guessing where to let go with a file already in hand.
  const [dropActive, setDropActive] = useState(false);
  const pasteCounterRef = useRef(peekDraftMessage(draftMessageId).counter);

  return {
    intakeGenerationRef, setAttachments, stageAttachments, pastes, setPastes, editingPaste,
    setEditingPaste, notice, setComposerNotice, composerNotice, dropActive, setDropActive, pasteCounterRef,
  };
}

export function useDraftStorage({
  route: { sid },
  conversation: { draftMessageId },
  draft: {
    composerRef, attachments, attachmentsRef, imageCounterRef, prompt, confirmedText, setPrompt,
    setReadyDraft, draftMessageReady, draftMessageReadyRef,
  },
  sessionNotices: { setError },
  draftAttachments: { setAttachments, stageAttachments, pastes, setPastes, pasteCounterRef },
  queuedDrafts: { restoreComposerImages },
}: Pick<SessionParts,
  'route' | 'conversation' | 'draft' | 'sessionNotices' | 'draftAttachments' | 'queuedDrafts'
>) {
  useEffect(() => {
    const textarea = composerRef.current;
    if (textarea) return watchComposerInputDiagnostics(textarea, sid);
  }, [sid, composerRef]);

  const stageRef = useRef(stageAttachments);
  useLayoutEffect(() => { stageRef.current = stageAttachments; }, [stageAttachments]);

  // Cold start: read the stored draft message and adopt it only while the
  // composer is still untouched, so typing that raced the read is never
  // overwritten. Until it resolves nothing is recorded — writing the empty
  // initial composer first would erase the very message we are about to restore.
  useEffect(() => {
    let cancelled = false;
    draftMessageReadyRef.current = null;
    watchDraftMessageExits();
    const stopWatching = watchRecordingErrors((key) => {
      if (key === draftMessageId) setError('Could not save this recording. Send it before closing the app.');
    });
    let release = () => {};
    void readDraftMessage(draftMessageId).then(() => {
      if (cancelled) return;
      // Take over from the store in one step, so no added file falls between.
      const message = peekDraftMessage(draftMessageId);
      release = holdLiveDraft(draftMessageId, {
        attachments: () => attachmentsRef.current,
        add: (file, maximum) => stageRef.current([file], maximum),
        restore: (sent) => {
          const held = [...sent.pastes, ...peekDraftMessage(draftMessageId).pastes];
          const text = restoreComposerImages(sent.text, sent.attachments, true);
          setPastes((current) => new Map([...sent.pastes.map((paste) => [paste.id, paste] as const), ...current]));
          writeDraftMessage(draftMessageId, {
            text,
            pastes: held,
            attachments: attachmentsRef.current,
            imageCounter: imageCounterRef.current,
            counter: pasteCounterRef.current,
            attempt: sent.attempt,
          });
        },
      });
      if (message.missingRecording) setError('An unsent recording could not be restored.');
      if (message.text || message.attachments.length > 0) {
        setPrompt((current) => current || message.text);
        setPastes((current) =>
          current.size ? current : new Map(message.pastes.map((paste) => [paste.id, paste])),
        );
        // A file attached from Council stays, even when the composer already holds its own files.
        setAttachments((current) => [
          ...current,
          ...message.attachments.filter((file) =>
            !current.length || (file.origin && !current.some(({ id }) => id === file.id))),
        ]);
        pasteCounterRef.current = Math.max(pasteCounterRef.current, message.counter);
        imageCounterRef.current = Math.max(imageCounterRef.current, message.imageCounter ?? 0);
      }
      draftMessageReadyRef.current = draftMessageId;
      setReadyDraft(draftMessageId);
    });
    // Leaving the screen is one of the moments the message must be on disk.
    return () => {
      stopWatching();
      cancelled = true;
      release();
      void flushDraftMessages();
    };
  }, [
    draftMessageId, setAttachments, setPrompt, draftMessageReadyRef, setError, setPastes,
    pasteCounterRef, imageCounterRef, setReadyDraft, attachmentsRef, restoreComposerImages,
  ]);

  // Keep the memory draft current before yielding to React. Disk writes remain
  // debounced by the store; leaving/backgrounding must not save an older snapshot.
  const recordComposerDraft = useCallback(
    (text: string) => {
      if (draftMessageReadyRef.current !== draftMessageId) return;
      writeDraftMessage(draftMessageId, {
        text,
        pastes: pastes.values(),
        attachments: attachmentsRef.current,
        imageCounter: imageCounterRef.current,
        counter: pasteCounterRef.current,
      });
    },
    [draftMessageId, pastes, draftMessageReadyRef, attachmentsRef, imageCounterRef, pasteCounterRef],
  );

  // Hydration, application edits and payload changes also update the draft. Read
  // the editor, not a typing snapshot whose transition may have been interrupted.
  useEffect(() => {
    if (!draftMessageReady) return;
    recordComposerDraft(confirmedText(composerRef.current?.value ?? ''));
  }, [attachments, confirmedText, draftMessageReady, prompt, recordComposerDraft, composerRef]);

  return { recordComposerDraft };
}
