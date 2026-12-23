import {
  type ClipboardEvent as ReactClipboardEvent, type DragEvent as ReactDragEvent, useCallback, useEffect,
  useEffectEvent, useMemo, useRef, useState,
} from 'react';
import type {
  ComposerAttachmentCommands, ComposerAttachmentSource,
} from '../../components/ComposerAttachmentPicker';
import type { ComposerEditorElement } from '../../components/ComposerEditor';
import type { ComposerMarkCommands } from '../../components/ComposerMarks';
import type { ComposerPayloadCommands } from '../../components/ComposerPayloadShelf';
import type { AudioRecording } from '../../components/NativeRecorder';
import {
  ATTACHMENTS_UNAVAILABLE, attachmentLimits, attachmentsFromFiles, capturePhotoAttachment,
  dragCarriesFiles, editedAttachment, isVideoMediaType, pickDocumentAttachments, pickMediaAttachments,
  rejectionNotice, type AttachmentLimits, type PickAttachmentResult,
} from '../../lib/attachments';
import { dropCommentReference, type ComposerComment } from '../../lib/composer-comments';
import { sheetDismissed } from '../../lib/image-file';
import { holdKeyboardAcrossSheet } from '../../lib/keyboard';
import {
  createComposerPaste, designLabel, expandPastePlaceholders, insertPasteReference, shouldCollapsePaste,
} from '../../lib/paste';
import { attachmentsFromSharedFiles } from '../../lib/share-files';
import {
  appendSharedText, hydratePendingShare, onSharedText, peekPendingShare, takePendingShare,
} from '../../lib/share-intake';
import type { SessionParts } from './model';

function composerAttachmentIntake(limits: AttachmentLimits | null, attached: number) {
  if (!limits) return { accept: '', disabled: true, refusal: ATTACHMENTS_UNAVAILABLE } as const;
  const accept = limits.mediaTypes.join(',');
  const maximum = limits.maxFiles;
  const remaining = maximum - attached;
  if (remaining <= 0) {
    return { accept, disabled: true, refusal: `You can attach up to ${maximum} files` } as const;
  }
  return { accept, disabled: false, maximum, options: { ...limits, maxFiles: remaining } } as const;
}

export function useRecorderOptions({
  draft: { attachments },
  voiceState: { securePage },
  responseSettings: { modelFleet },
  modelOptions: { activeProvider, selectedModel, modelProvider },
  voiceCapabilities: { capabilities },
}: Pick<SessionParts, 'draft' | 'voiceState' | 'responseSettings' | 'modelOptions' | 'voiceCapabilities'>) {
  // Every chooser ends the same way — the OS sheet, then the ONE gate, then the
  // composer's own notice — so only the picker itself varies. Keeping that shape
  // in one place is what lets a third door (Files) exist without a third idea of
  // what is acceptable or a third way of reporting a refusal.
  const advertisedAttachmentLimits = attachmentLimits(capabilities?.features?.attachments);
  const startRecording = useRef<(kind: 'audio' | 'camera' | 'screen') => void>(null);
  const [audioRecording, setAudioRecording] = useState<AudioRecording | null>(null);
  const [nativeBusy, setRecorderBusy] = useState(false);
  const recordingModels = useMemo(() => (modelFleet ?? []).flatMap((provider) => {
    const status = provider.status;
    if (status?.auth_state === 'rejected') return [];
    if (status?.is_authenticated === false && !(provider.id === activeProvider && status.auth_state === 'unverified')) return [];
    const offered = new Set(provider.models);
    return (provider.model_details ?? []).filter((model) => offered.has(model.name) && model.recording_inputs?.length)
      .map((model) => ({ provider: provider.id, model: model.name, inputs: new Set(model.recording_inputs) }));
  }), [modelFleet, activeProvider]);
  const currentRecorder = recordingModels.find((route) => route.provider === (activeProvider ?? modelProvider?.id)
    && route.model === (selectedModel ?? modelProvider?.default_model));
  const nativeAudio = securePage && !!currentRecorder?.inputs.has('audio') && !!advertisedAttachmentLimits?.maxAudioBytes
    && advertisedAttachmentLimits.mediaTypes.includes('audio/wav');
  const needsAudio = attachments.some((file) => file.native_input && file.media_type.startsWith('audio/'));
  const videoRoute = securePage && advertisedAttachmentLimits?.maxVideoBytes && advertisedAttachmentLimits.mediaTypes.includes('video/mp4')
    ? currentRecorder?.inputs.has('video') ? currentRecorder : recordingModels.find((route) =>
      route.inputs.has('video') && (!needsAudio || route.inputs.has('audio')))
    : undefined;
  const canAttach = advertisedAttachmentLimits !== null;
  const attachmentIntake = composerAttachmentIntake(advertisedAttachmentLimits, attachments.length);

  return {
    advertisedAttachmentLimits, startRecording, audioRecording, setAudioRecording, nativeBusy,
    setRecorderBusy, currentRecorder, nativeAudio, videoRoute, canAttach, attachmentIntake,
  };
}

export function useFileIntake({
  route: { client, sid },
  conversation: { draftMessageId, isArchived },
  draft: { composerRef, setPrompt, draftMessageReady, attachmentsRef },
  modelPreferences: { modelPrefRevisionRef, commitModelPref },
  readStatus: { isActive },
  draftAttachments: { intakeGenerationRef, stageAttachments, setComposerNotice, setDropActive },
  voiceState: { voicePhase, liveVoiceActive, dictatingElsewhere, isVoiceElsewhere },
  recorderOptions: {
    startRecording, nativeBusy, currentRecorder, nativeAudio, videoRoute, canAttach, attachmentIntake,
  },
}: Pick<SessionParts,
  'route' | 'conversation' | 'draft' | 'modelPreferences' | 'readStatus' | 'draftAttachments' |
  'voiceState' | 'recorderOptions'
>) {
  async function chooseAttachments(
    pick: (limits: AttachmentLimits) => Promise<PickAttachmentResult>,
    dismissedNotice: string,
  ) {
    const generation = intakeGenerationRef.current;
    if (attachmentIntake.disabled) {
      setComposerNotice(attachmentIntake.refusal);
      return;
    }
    const { maximum, options } = attachmentIntake;

    // Take the keyboard down HERE, before the sheet: the composer keeps DOM focus
    // across a native sheet, so on cancel nothing puts the keyboard back, and on
    // delivery iOS raises it again itself. Blur first, refocus once it settles.
    const restoreKeyboard = holdKeyboardAcrossSheet(composerRef.current);
    await pick(options)
      .then((result) => {
        if (generation !== intakeGenerationRef.current) return;
        stageAttachments(result.attachments, maximum);
        setComposerNotice(rejectionNotice(result.rejected));
      })
      .catch((cause: unknown) => {
        // A dismissed sheet is a decision, not a failure.
        setComposerNotice(sheetDismissed(cause) ? dismissedNotice : (cause as Error).message);
      });
    restoreKeyboard();
  }

  const drainShare = useEffectEvent(() => {
    const destination = { gateway: client.base, sid };
    if (!canAttach && peekPendingShare(destination)?.files?.length) {
      setComposerNotice(ATTACHMENTS_UNAVAILABLE);
      return;
    }
    const share = takePendingShare(destination);
    if (!share) return;
    setPrompt((current) => appendSharedText(current, share));
    const files = share.files ?? [];
    if (files.length) {
      void chooseAttachments(
        (limits) => attachmentsFromSharedFiles(files, limits),
        'Nothing was shared.',
      );
    }
  });

  // Wait for the composer before taking the one-time handoff.
  useEffect(() => {
    if (!draftMessageReady) return;
    let cancelled = false;
    const drain = () => {
      if (!cancelled) drainShare();
    };
    // Listen before hydration so a new share cannot slip past the first read.
    const stop = onSharedText(drain);
    // Cold: the share outlived the webview and is still coming off storage.
    void hydratePendingShare().then(drain);
    return () => {
      cancelled = true;
      stop();
    };
  }, [draftMessageReady, draftMessageId, canAttach]);

  async function pickNativeAttachments(source: ComposerAttachmentSource) {
    const [pick, dismissedNotice]: [
      (limits: AttachmentLimits) => Promise<PickAttachmentResult>,
      string,
    ] =
      source === 'camera'
        ? [capturePhotoAttachment, 'No photo taken.']
        : source === 'files'
          ? [pickDocumentAttachments, 'No files selected.']
          : [pickMediaAttachments, 'No files selected.'];
    await chooseAttachments(pick, dismissedNotice);
  }

  async function attachRecording(file: File) {
    const generation = intakeGenerationRef.current;
    const revision = modelPrefRevisionRef.current;
    const target = file.type === 'video/mp4' ? videoRoute : currentRecorder;
    if (!target || attachmentIntake.disabled) return 'Cannot attach a recording here.';
    const result = await attachmentsFromFiles([file], attachmentIntake.options);
    if (generation !== intakeGenerationRef.current) return null;
    if (!result.attachments.length) return rejectionNotice(result.rejected) ?? 'Could not attach the recording.';
    if (target !== currentRecorder) {
      if (revision !== modelPrefRevisionRef.current) return 'Model changed. Try again.';
      const pref = await client.setSessionModel(sid, target.provider, target.model);
      if (generation !== intakeGenerationRef.current) return null;
      if (pref?.provider !== target.provider || pref.model !== target.model) return 'Could not switch to a video model.';
      commitModelPref(pref);
    }
    stageAttachments(result.attachments.map((row) => ({ ...row, native_input: true })), attachmentIntake.maximum);
    setComposerNotice(null);
    return null;
  }

  async function addBrowserFiles(files: File[]) {
    const generation = intakeGenerationRef.current;
    if (attachmentIntake.disabled) {
      setComposerNotice(attachmentIntake.refusal);
      return;
    }
    const { maximum, options } = attachmentIntake;
    try {
      const result = await attachmentsFromFiles(files, options);
      if (generation !== intakeGenerationRef.current) return;
      stageAttachments(result.attachments, maximum);
      setComposerNotice(rejectionNotice(result.rejected));
    } catch (cause) {
      setComposerNotice((cause as Error).message);
    }
  }

  // A file dropped anywhere ELSE in the window must not make the browser open
  // it: that replaces the whole app, and the draft goes with it. The composer's
  // own handler has already claimed the event by the time this one runs.
  useEffect(() => {
    const swallow = (event: globalThis.DragEvent) => {
      if (dragCarriesFiles(event.dataTransfer)) event.preventDefault();
    };
    window.addEventListener('dragover', swallow);
    window.addEventListener('drop', swallow);
    return () => {
      window.removeEventListener('dragover', swallow);
      window.removeEventListener('drop', swallow);
    };
  }, []);

  // DRAG AND DROP, the way a desk hands a file to an app. The pointer that can
  // drag a spreadsheet onto this box is exactly the one with no share sheet and
  // no gallery behind the paperclip — and the files land in the SAME gate the
  // paperclip uses, so a drop is refused for the same reasons, in the same
  // words, one line per file.
  function handleDragOver(event: ReactDragEvent<HTMLDivElement>) {
    if (!dragCarriesFiles(event.dataTransfer)) return;
    // Claiming the drag is what shows the copy cursor and what makes the drop
    // event fire here at all.
    event.preventDefault();
    event.dataTransfer.dropEffect = 'copy';
    setDropActive(true);
  }

  function handleDragLeave(event: ReactDragEvent<HTMLDivElement>) {
    // Moving over a CHILD fires `dragleave` on the box; only the pointer
    // actually leaving it ends the highlight.
    if (event.currentTarget.contains(event.relatedTarget as Node | null)) return;
    setDropActive(false);
  }

  function handleDrop(event: ReactDragEvent<HTMLDivElement>) {
    if (!dragCarriesFiles(event.dataTransfer)) return;
    event.preventDefault();
    setDropActive(false);
    const files = Array.from(event.dataTransfer.files);
    if (files.length) void addBrowserFiles(files);
  }

  const recordingDisabled = attachmentIntake.disabled || !!dictatingElsewhere || isVoiceElsewhere || voicePhase !== 'idle' || liveVoiceActive || isArchived;
  const attachmentCommands: ComposerAttachmentCommands = {
    addBrowserFiles,
    pickNative: pickNativeAttachments,
    markdown: !attachmentIntake.disabled && attachmentIntake.options.mediaTypes.includes('text/markdown')
      && isActive && !isArchived && draftMessageReady ? {
        limits: attachmentIntake.options,
        generation: () => intakeGenerationRef.current,
        stage(file) {
          if (attachmentsRef.current.length >= attachmentIntake.maximum) throw new Error('No attachment slots left.');
          stageAttachments([file], attachmentIntake.maximum);
          setComposerNotice(null);
        },
      } : undefined,
    record: isActive && (nativeAudio || videoRoute) ? (kind) => startRecording.current?.(kind) : undefined,
    recordAudio: nativeAudio,
    recordVideo: !!videoRoute,
    recordingDisabled: recordingDisabled || nativeBusy,
  };

  return {
    attachRecording, addBrowserFiles, handleDragOver, handleDragLeave, handleDrop, recordingDisabled,
    attachmentCommands,
  };
}

export function useComposerPayload({
  route: { client, sid },
  draft: { composerRef, attachments, attachmentsRef, imageCounterRef, prompt, setPrompt },
  sessionNotices: { setError },
  draftAttachments: {
    intakeGenerationRef, setAttachments, stageAttachments, pastes, setPastes, editingPaste,
    setEditingPaste, setComposerNotice, pasteCounterRef,
  },
  sessionSurfaces: { setHiddenComments, hideComments },
  voiceCapabilities: { capabilities },
  recorderOptions: { advertisedAttachmentLimits },
  fileIntake: { addBrowserFiles },
}: Pick<SessionParts,
  'route' | 'draft' | 'sessionNotices' | 'draftAttachments' | 'sessionSurfaces' | 'voiceCapabilities'
  | 'recorderOptions' | 'fileIntake'
>) {
  function replaceComposerToken(token: string, replacement: string) {
    const editor = composerRef.current;
    const text = editor?.value ?? '';
    const mapOffset = (at: number) => text.slice(0, at).split(token).join(replacement).length;
    const start = mapOffset(editor?.selectionStart ?? 0);
    const end = mapOffset(editor?.selectionEnd ?? 0);
    setPrompt((current) => current.split(token).join(replacement));
    editor?.setSelectionRange(start, end);
  }

  function removeAttachment(id: string) {
    const attachment = attachmentsRef.current.find((item) => item.id === id);
    if (attachment?.reference) {
      const reference = attachment.reference;
      replaceComposerToken(reference, '');
    }
    setAttachments((current) => current.filter((item) => item.id !== id));
    setComposerNotice(null);
  }

  function removePaste(id: number) {
    const paste = pastes.get(id);
    if (!paste) return;
    replaceComposerToken(paste.token, '');
    setPastes((current) => {
      const next = new Map(current);
      next.delete(id);
      return next;
    });
    if (editingPaste?.id === id) setEditingPaste(null);
  }

  function openPasteEditor(id: number) {
    const paste = pastes.get(id);
    if (!paste) return;
    setEditingPaste(paste);
  }

  function closePasteEditor() {
    // Focus must travel INPUT -> INPUT. Unmounting the dialog first drops focus
    // to <body>, iOS takes the keyboard down with its full animation, and the
    // deferred composer focus drags it straight back up — the shell bounces
    // twice for a plain cancel. Focus the composer while the dialog is STILL
    // mounted and the keyboard is handed over without a frame of "nothing is
    // focused"; `preventScroll` keeps the transcript where it is.
    composerRef.current?.focus({ preventScroll: true });
    setEditingPaste(null);
  }

  function savePasteEdit(content: string) {
    const editing = editingPaste;
    if (!editing) return;
    const previous = pastes.get(editing.id);
    if (!previous) {
      closePasteEditor();
      return;
    }
    if (!content.trim()) {
      removePaste(editing.id);
      closePasteEditor();
      return;
    }
    // The token carries the line/byte count, so an edit rewrites it. Swap the OLD
    // token for the new one in place — literal split/join, never a pattern, so a
    // token containing regex metacharacters can never corrupt the prompt.
    if (!shouldCollapsePaste(content)) {
      // Edited down to something that reads fine inline: drop the chip and let the
      // text live in the composer, exactly as if it had been typed.
      replaceComposerToken(previous.token, content);
      setPastes((current) => {
        const next = new Map(current);
        next.delete(editing.id);
        return next;
      });
      closePasteEditor();
      return;
    }
    const updated = designLabel(editing.token) ? { ...editing, content } : createComposerPaste(editing.id, content);
    replaceComposerToken(previous.token, updated.token);
    setPastes((current) => new Map(current).set(updated.id, updated));
    closePasteEditor();
  }

  // A page of a DOCUMENT arrives here as fresh PNG bytes named after the page it
  // came from (`report-p3.png`). It becomes a NEW pending attachment rather than
  // replacing anything: `attach` keeps the PDF or the HTML page itself off
  // the wire, so the captured — and possibly drawn-on — picture is the only
  // thing that can carry its content to the model, and the name is what says
  // which page that was. A refusal THROWS because the human is still standing in
  // the viewer: the message belongs there, not only in the composer behind it.
  const attachCapturedImage = useCallback(
    async (image: Blob, filename: string) => {
      const generation = intakeGenerationRef.current;
      const limits = attachmentLimits(capabilities?.features?.attachments);
      if (!limits) throw new Error(ATTACHMENTS_UNAVAILABLE);
      const maximum = limits.maxFiles;
      if (attachments.length >= maximum) throw new Error(`You can attach up to ${maximum} files`);
      const result = await attachmentsFromFiles(
        [new File([image], filename, { type: image.type || 'image/png' })],
        { ...limits, maxFiles: 1 },
      );
      if (generation !== intakeGenerationRef.current)
        throw new Error('The original message is no longer open');
      const attached = result.attachments[0];
      if (!attached) throw new Error(result.rejected[0] ?? 'This page could not be attached');
      stageAttachments([attached], maximum);
      setComposerNotice(null);
    },
    [attachments.length, capabilities, stageAttachments, intakeGenerationRef, setComposerNotice],
  );

  // A picture that has not been sent yet is still EDITABLE: the viewer flattens
  // the annotations into fresh bytes and they go back into the same composer
  // slot, so "paste a screenshot, circle the bug, send" stays one gesture chain
  // and the model never receives the un-annotated copy alongside it.
  async function applyAttachmentEdit(id: string, edited: Blob) {
    const target = attachments.find((entry) => entry.id === id);
    if (!target) return;
    const intake = advertisedAttachmentLimits;
    if (!intake) {
      setComposerNotice(ATTACHMENTS_UNAVAILABLE);
      return;
    }
    try {
      const next = await editedAttachment(target, edited, intake);
      setAttachments((current) => current.map((entry) => (entry.id === id ? next : entry)));
      setComposerNotice(null);
    } catch (cause) {
      setComposerNotice(`${target.filename}: ${(cause as Error).message}`);
    }
  }

  const markCommands: ComposerMarkCommands = {
    openPaste: openPasteEditor,
    removePaste,
    editAttachment: applyAttachmentEdit,
    removeAttachment,
  };

  const payloadCommands: ComposerPayloadCommands = {
    editAttachment: applyAttachmentEdit,
    removeAttachment,
    removeComment,
  };

  function removeComment(comment: ComposerComment) {
    hideComments([comment]);
    setPrompt(dropCommentReference(composerRef.current?.value ?? prompt, comment));
    client
      .viewAction(sid, comment.view_id, {
        action: 'draft',
        node_id: comment.node_id,
        thread_id: comment.thread_id,
        body: null,
      })
      .catch((cause: unknown) => {
        setHiddenComments(null);
        setError((cause as Error).message);
      });
  }

  /** Only an explicit chip deletion drops the last copy's payload. */
  function dropDeletedAttachments(deletedText: string, text: string) {
    const remaining = attachmentsRef.current.filter(({ reference }) =>
      !reference || !deletedText.includes(reference) || text.includes(reference),
    );
    if (remaining.length === attachmentsRef.current.length) return;
    setAttachments(remaining);
    if (!remaining.some((item) => item.reference)) imageCounterRef.current = 0;
  }

  /** A paste replaces the selection, chips included, as typing does. */
  function deleteComposerSelection(input: ComposerEditorElement) {
    const start = input.selectionStart ?? 0;
    const end = input.selectionEnd ?? start;
    if (start === end) return;
    const text = input.value.slice(0, start) + input.value.slice(end);
    dropDeletedAttachments(input.value.slice(start, end), text);
    setPrompt(text);
    input.setSelectionRange(start, start);
  }

  function handlePaste(event: ReactClipboardEvent<ComposerEditorElement>) {
    // Media paste (screenshots, copied pictures, a clip) — works on web and in
    // the iOS/Android WKWebView, which surface pasted media as clipboard files.
    // The gateway's own list is the authority; this only keeps text out.
    const mediaFiles = Array.from(event.clipboardData.files).filter(
      (file) => file.type.startsWith('image/') || isVideoMediaType(file.type),
    );
    if (mediaFiles.length) {
      event.preventDefault();
      deleteComposerSelection(event.currentTarget);
      void addBrowserFiles(mediaFiles);
      return;
    }

    const content = event.clipboardData.getData('text/plain').replace(/\r\n?/g, '\n');
    if (!content || !shouldCollapsePaste(content)) return;
    event.preventDefault();

    const id = ++pasteCounterRef.current;
    const paste = createComposerPaste(id, content);
    const input = event.currentTarget;
    deleteComposerSelection(input);
    const { text, caret } = insertPasteReference(input, paste, attachmentsRef.current);
    setPastes((current) => new Map(current).set(id, paste));
    setPrompt(text);
    input.setSelectionRange(caret, caret);
  }

  // The composer shows a long paste as its token. Copy and cut carry the pasted text.
  function handleComposerCopy(event: ReactClipboardEvent<ComposerEditorElement>) {
    const input = event.currentTarget;
    const start = input.selectionStart ?? 0;
    const end = input.selectionEnd ?? start;
    const selected = input.value.slice(start, end);
    const copied = expandPastePlaceholders(selected, pastes);
    if (copied === selected) return;
    event.preventDefault();
    event.clipboardData.setData('text/plain', copied);
    if (event.type !== 'cut') return;
    setPrompt(`${input.value.slice(0, start)}${input.value.slice(end)}`);
    input.setSelectionRange(start, start);
  }

  return {
    closePasteEditor, savePasteEdit, attachCapturedImage, markCommands, payloadCommands,
    dropDeletedAttachments, handlePaste, handleComposerCopy,
  };
}
