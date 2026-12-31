import { LiveVoiceIcon, StopIcon } from '@/components/Icons/Icons';
import { ButtonBase } from '@/components/Button/Button';
import { startTransition } from 'react';
import { ComposerEditor } from '@/components/ComposerEditor/ComposerEditor';
import { composerSuggestionListId } from '@/components/ComposerSuggestions/composer-suggestions';
import { detachLostReferences } from '@/lib/composer-images';
import { isLayerUp } from '@/lib/edge-back';
import { isSubmitEnter, keepKeyboard } from '@/lib/keyboard';
import { isCaretOnFirstLine, isCaretOnLastLine, stepPromptRecall } from '@/lib/prompt-history';
import { noteReaderGesture } from '@/lib/reader-gesture';
import { PAGE_KEY_STEP } from './gestures';
import type { SessionViewModel } from './model';

function supportsPrediction(model: SessionViewModel) {
  const { prediction, attachments } = model.draft;
  return (
    !!prediction &&
    !model.turnState.running &&
    !model.turnQueue.queued.length &&
    !attachments.length &&
    model.voiceState.voicePhase === 'idle' &&
    !model.speechTranscription.inVoice &&
    !model.conversation.isArchived
  );
}

function editorPlaceholder(model: SessionViewModel, showPrediction: boolean, speaking: boolean) {
  const { liveView, inVoice } = model.speechTranscription;
  const { voicePhase, voiceStarting } = model.voiceState;
  const { sessionAgentName, running } = model.turnState;
  if (inVoice) {
    if (!liveView || liveView.phase === 'starting') return 'Connecting…';
    if (speaking) return '';
    if (liveView.muted) return 'Microphone muted';
    if (liveView.state?.agent === 'running') return 'Working…';
    return 'Listening…';
  }
  if (showPrediction) return '';
  if (voicePhase === 'recording') return 'Listening…';
  if (voiceStarting) return 'Starting microphone…';
  const name = sessionAgentName ?? 'Vis';
  return running ? `Message ${name} — queues next` : `Message ${name} or type / or @`;
}

export function DraftEditor({ model }: { model: SessionViewModel }) {
  const { isArchived } = model.conversation;
  const {
    composerRef,
    attachmentsRef,
    prediction,
    prompt,
    setPromptSnapshot,
    confirmedText,
    dismissPrediction,
    setPrompt,
  } = model.draft;
  const { sessionAgentName } = model.turnState;
  const {
    setSlashIndex,
    slashDismissed,
    setSlashDismissed,
    recallHistory,
    promptRecallRef,
    recallDraftRef,
    setCaret,
    setFileIndex,
    setFileDismissed,
  } = model.completionState;
  const { setAttachments } = model.draftAttachments;
  const { voicePhase, deviceVoice } = model.voiceState;
  const { scrollRef } = model.followState;
  const { recallAttachments } = model.queuedDrafts;
  const { inVoice, voicePreview, liveView } = model.speechTranscription;
  const { recordComposerDraft } = model.draftStorage;
  const { markCommands, dropDeletedAttachments, handlePaste, handleComposerCopy } = model.composerPayload;
  const { send } = model.sessionSubmission;
  const { pinBeforeComposerGrowth } = model.transcriptGestures;
  const { slashText, slashMatches, selectedSlash, completeSlash, fileMatches, selectedFile, completeFile } =
    model.completions;
  const { composerMarks } = model.composerMarks;

  const canSuggest = supportsPrediction(model);
  const showPrediction = canSuggest && !prompt;
  const speaking = inVoice && liveView?.phase === 'live' && liveView.state?.output === 'playing'
    && !liveView.outputMuted;
  function acceptPrediction() {
    if (!showPrediction || composerRef.current?.value) return;
    dismissPrediction();
    setPrompt(prediction);
    composerRef.current?.focus();
  }

  return (
    <>
      {/* A suggestion is ghost text in the empty box, as in Codex. Box and ghost
        share one grid cell, so the box grows to the ghost's height. */}
      <div className="grid min-w-0">
        <ComposerEditor
          editorRef={composerRef}
          marks={composerMarks}
          slashCompleted={slashDismissed}
          commands={markCommands}
          disabled={
            inVoice || voicePhase === 'recording' || (voicePhase === 'transcribing' && !!voicePreview) || isArchived
          }
          placeholder={editorPlaceholder(model, showPrediction, speaking)}
          aria-label={`Message ${sessionAgentName ?? 'Vis'}`}
          // Both completion menus are anchored to this box and are mutually
          // exclusive (`fileMention` is only computed while the slash menu is shut),
          // so the announced popup must name whichever one is actually open.
          aria-controls={
            fileMatches.length
              ? composerSuggestionListId('files')
              : slashMatches.length
                ? composerSuggestionListId('slashes')
                : undefined
          }
          aria-autocomplete="list"
          aria-haspopup="listbox"
          // The box grows with its text up to 80px, then scrolls. Its own height is
          // one line between 6px paddings, so the text stands 12px from the top and the sides.
          // Confirmed words keep their color while the person dictates the next ones.
          className={`${isArchived ? 'text-cancelled-foreground' : 'text-dialog-foreground'} col-start-1 ${speaking && voicePreview ? 'row-start-2' : 'row-start-1'}`}
          onPaste={handlePaste}
          onCopy={handleComposerCopy}
          onFocus={pinBeforeComposerGrowth}
          onCaret={(editor) => {
            const position = editor.selectionStart;
            startTransition(() => setCaret(position));
          }}
          onEdit={(editor, deletedText) => {
            const text = editor.value;
            const position = editor.selectionStart;
            if (deletedText) dropDeletedAttachments(deletedText, text);
            const detached = detachLostReferences(text, attachmentsRef.current);
            if (detached !== attachmentsRef.current) {
              setAttachments(detached);
            }
            recordComposerDraft(text);
            startTransition(() => {
              setPromptSnapshot(confirmedText(text));
              setCaret(position);
              setSlashIndex(0);
              setSlashDismissed(false);
              setFileIndex(0);
              setFileDismissed(false);
            });
          }}
          onKeyDown={(event) => {
            if (event.defaultPrevented) return;
            if (
              showPrediction &&
              event.key === 'Tab' &&
              !event.shiftKey &&
              !event.ctrlKey &&
              !event.altKey &&
              !event.metaKey
            ) {
              event.preventDefault();
              acceptPrediction();
              return;
            }
            const enterSends = isSubmitEnter(event.nativeEvent);
            if (fileMatches.length) {
              if (event.key === 'ArrowDown' || event.key === 'ArrowUp') {
                event.preventDefault();
                const delta = event.key === 'ArrowDown' ? 1 : -1;
                setFileIndex((current) => (current + delta + fileMatches.length) % fileMatches.length);
                return;
              }
              if ((event.key === 'Tab' || enterSends) && selectedFile) {
                event.preventDefault();
                completeFile(selectedFile.name);
                return;
              }
              if (event.key === 'Escape') {
                event.preventDefault();
                setFileDismissed(true);
                return;
              }
            }
            if (slashMatches.length && (event.key === 'ArrowDown' || event.key === 'ArrowUp')) {
              event.preventDefault();
              const delta = event.key === 'ArrowDown' ? 1 : -1;
              setSlashIndex((current) => (current + delta + slashMatches.length) % slashMatches.length);
              return;
            }
            if (slashMatches.length && event.key === 'Tab' && selectedSlash) {
              event.preventDefault();
              completeSlash(selectedSlash);
              return;
            }
            if (slashMatches.length && event.key === 'Escape') {
              event.preventDefault();
              setSlashDismissed(true);
              return;
            }
            if (
              event.key === 'Escape' &&
              canSuggest &&
              event.currentTarget.value &&
              !event.nativeEvent.isComposing &&
              !isLayerUp()
            ) {
              event.preventDefault();
              setPrompt('');
              return;
            }
            // Page Up and Page Down page the transcript, as they do with the
            // focus in it. A text field keeps these keys for its caret, so the
            // composer, which holds the focus on desktop and web, swallowed them.
            if (
              (event.key === 'PageUp' || event.key === 'PageDown') &&
              !event.nativeEvent.isComposing &&
              !event.altKey &&
              !event.ctrlKey &&
              !event.metaKey &&
              !event.shiftKey &&
              scrollRef.current
            ) {
              event.preventDefault();
              noteReaderGesture();
              const viewport = scrollRef.current;
              const page = viewport.clientHeight * PAGE_KEY_STEP;
              viewport.scrollBy({ top: event.key === 'PageUp' ? -page : page, behavior: 'smooth' });
              return;
            }
            // Shell-like recall (#372): ↑ on the first line brings back the
            // previous prompt, ↓ on the last line steps forward to the draft.
            // The open menus above own the arrows first.
            if (
              (event.key === 'ArrowUp' || event.key === 'ArrowDown') &&
              !event.nativeEvent.isComposing &&
              !event.altKey &&
              !event.ctrlKey &&
              !event.metaKey &&
              !event.shiftKey
            ) {
              const editor = event.currentTarget;
              const value = editor.value;
              const up = event.key === 'ArrowUp';
              const atEdge = (up ? isCaretOnFirstLine : isCaretOnLastLine)(
                value,
                editor.selectionStart,
                editor.selectionEnd,
              );
              // A send or an edit ends the recall: the shown text is no longer
              // the recalled prompt.
              const recall =
                promptRecallRef.current && recallHistory[promptRecallRef.current.index]?.text === value
                  ? promptRecallRef.current
                  : null;
              const step = atEdge
                ? stepPromptRecall(
                    recallHistory.map((entry) => entry.text),
                    recall,
                    up ? -1 : 1,
                    value,
                  )
                : null;
              if (step) {
                event.preventDefault();
                if (!recall) {
                  recallDraftRef.current = {
                    attachments: attachmentsRef.current,
                  };
                }
                promptRecallRef.current = step.recall;
                setPrompt(step.text);
                recallAttachments(step.recall, step.text);
                editor.setSelectionRange(step.text.length, step.text.length);
                recordComposerDraft(step.text);
                // A recalled command does not open the menus; the draft does.
                const recalled = step.recall !== null;
                startTransition(() => {
                  setCaret(step.text.length);
                  setSlashIndex(0);
                  setSlashDismissed(recalled);
                  setFileIndex(0);
                  setFileDismissed(recalled);
                });
                return;
              }
            }
            if (enterSends) {
              event.preventDefault();
              if (selectedSlash && slashText.toLowerCase() !== selectedSlash.name.toLowerCase()) {
                completeSlash(selectedSlash);
              } else {
                void send({ isNow: event.ctrlKey || event.metaKey });
              }
            }
          }}
        />
        {speaking && (
          <ButtonBase
            aria-label="Stop speech"
            title="Stop speech"
            type="button"
            className="app-focus-ring group relative col-start-1 row-start-1 flex min-h-(--layout-control-height) items-center gap-(--layout-xs) justify-self-start py-(--layout-composer-line-padding) type-composer text-dialog-hint"
            onClick={() => deviceVoice?.session.interrupt()}
          >
            <LiveVoiceIcon className="size-(--icon-row) text-ok-ink motion-safe:animate-pulse group-hover:hidden group-focus-visible:hidden" />
            <StopIcon className="hidden size-(--icon-row) text-ok-ink group-hover:block group-focus-visible:block" />
            Speaking…
          </ButtonBase>
        )}
        {showPrediction && (
          <span
            data-suggestion
            className="pointer-events-none col-start-1 row-start-1 line-clamp-4 break-words py-(--layout-composer-line-padding) pr-(--layout-xs) type-composer text-dialog-hint"
          >
            {prediction}{' '}
            {/* One box: inline-block keeps it from breaking over two lines. Touch has no
            Tab, so the pill itself accepts; a tap on the ghost only focuses the box. */}
            <ButtonBase
              type="button"
              className="app-focus-ring pointer-events-auto inline-block whitespace-nowrap bg-hover px-(--layout-compact) type-composer text-dialog-hint hover:text-dialog-foreground"
              aria-label={`Suggestion: ${prediction}`}
              onMouseDown={keepKeyboard}
              onClick={acceptPrediction}
            >
              <span className="mouse:hidden">Tap to accept</span>
              <span className="hidden mouse:inline">Tab to accept</span>
            </ButtonBase>
          </span>
        )}
      </div>
    </>
  );
}
