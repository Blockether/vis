import { VoiceControls } from './VoiceControls';
import { Button, ButtonBase, CloseButton } from '@/components/ui/button';
import { ComposerAttachmentPicker } from '../../components/ComposerAttachmentPicker';
import { ComposerPayloadShelf } from '../../components/ComposerPayloadShelf';
import { ComposerResponseControls } from '../../components/ComposerResponseControls';
import { ComposerSuggestions } from '../../components/ComposerSuggestions';
import { NativeRecorder } from '../../components/NativeRecorder';
import { SendIcon, StopIcon } from '../../components/icons';
import { downloadArtifact } from '../../lib/artifact-share';
import { keepKeyboard, keepKeyboardInside } from '../../lib/keyboard';
import { useHoldPress } from '../../lib/use-hold-press';
import { MemberModelPicker } from '../RouterScreen';
import { DraftEditor } from './DraftEditor';
import type { SessionViewModel } from './model';

function ComposerNotice({ model }: { model: SessionViewModel }) {
  const { notice, setComposerNotice, composerNotice } = model.draftAttachments;
  const { securePage, voiceRequested } = model.voiceState;
  const { voiceModel } = model.voiceCapabilities;

  return (
    <>
      {(composerNotice ||
        (securePage && voiceModel?.status === 'downloading') ||
        (voiceRequested && voiceModel?.status !== 'ready')) && (
        <div className="pointer-events-none absolute bottom-full left-0 mb-(--layout-sm) flex max-w-full items-center max-sm:left-(--layout-edge) max-sm:max-w-[calc(100%-2*var(--layout-edge))] gap-(--layout-xs) whitespace-pre-line border border-dialog-edge bg-panel px-(--layout-sm) py-(--layout-hairline) face-app type-session-badge text-dialog-hint transition-[opacity,transform,translate,scale,rotate] starting:translate-y-1 starting:opacity-0 motion-reduce:transition-none">
          {composerNotice ? (
            <>
              <span className="min-w-0 break-words">{composerNotice}</span>
              {typeof notice === 'object' && notice?.recording && (
                <ButtonBase
                  type="button"
                  className="pointer-events-auto shrink-0 underline"
                  onClick={() => {
                    if (notice.recording) downloadArtifact(notice.recording, 'dictation.wav');
                  }}
                >
                  Save audio
                </ButtonBase>
              )}
              <CloseButton
                type="button"
                size="sm"
                className="pointer-events-auto"
                aria-label="Dismiss notice"
                onMouseDown={keepKeyboard}
                onClick={() => setComposerNotice(null)}
              />
            </>
          ) : (
            <VoiceModelNotice model={model} />
          )}
        </div>
      )}
    </>
  );
}

function ComposerRecorder({ model }: { model: SessionViewModel }) {
  const { sid } = model.route;
  const { isActive } = model.readStatus;
  const { setComposerNotice } = model.draftAttachments;
  const {
    advertisedAttachmentLimits,
    startRecording,
    audioRecording,
    setAudioRecording,
    setRecorderBusy,
    currentRecorder,
    nativeAudio,
    videoRoute,
  } = model.recorderOptions;
  const { attachRecording, recordingDisabled } = model.fileIntake;
  const recordAudio = nativeAudio && model.voiceState.voicePhase === 'idle';
  if (!audioRecording && !(isActive && (nativeAudio || videoRoute))) return null;
  return (
    <NativeRecorder
      key={sid}
      trigger={startRecording}
      compactAudio={
        currentRecorder?.provider === 'openai-codex' && advertisedAttachmentLimits?.mediaTypes.includes('audio/mp4')
      }
      maxAudioBytes={advertisedAttachmentLimits?.maxAudioBytes}
      maxVideoBytes={advertisedAttachmentLimits?.maxVideoBytes}
      audio={recordAudio}
      video={!!videoRoute}
      switchTo={videoRoute && videoRoute !== currentRecorder ? `${videoRoute.provider}/${videoRoute.model}` : undefined}
      disabled={recordingDisabled}
      onFile={attachRecording}
      onError={setComposerNotice}
      onAudio={setAudioRecording}
      onBusy={setRecorderBusy}
    />
  );
}

function ComposerActions({ model }: { model: SessionViewModel }) {
  const { isArchived } = model.conversation;
  const { running, runningTurn } = model.turnState;
  const { voicePhase, setVoiceToolbar } = model.voiceState;
  const { inVoice } = model.speechTranscription;
  const { nativeBusy, attachmentIntake } = model.recorderOptions;
  const { attachmentCommands } = model.fileIntake;
  const { send, cancel } = model.sessionSubmission;
  const { responseControls } = model.responseControls;
  const { activeWork } = model.sessionTeam;
  // The composer stays focused, so iOS keeps one stable keyboard and
  // viewport while the answer starts streaming.
  const press = useHoldPress(() => void send(), running ? () => void send({ isNow: true }) : undefined);

  return (
    <>
      {/* No control carries a box of its own: one gap spaces both groups. */}
      <div className="composer-actions flex items-center icon-row">
        {/* +, microphone and live voice carry no box of their own: the gap spaces them. */}
        <div className="flex items-center icon-row">
          <ComposerAttachmentPicker
            key={model.conversation.draftMessageId}
            accept={attachmentIntake.accept}
            disabled={attachmentIntake.disabled || isArchived || !model.readStatus.isActive}
            commands={attachmentCommands}
          />
          {/* The microphone dictates; live voice sits beside it. Recording is in the + menu. */}
          {!inVoice && (
            <VoiceControls
              conversation={model.conversation}
              voiceState={model.voiceState}
              voiceCapabilities={model.voiceCapabilities}
              voiceCapture={model.voiceCapture}
              handsFreeVoice={model.handsFreeVoice}
            />
          )}
          <div className="contents" ref={setVoiceToolbar} />
        </div>
        <ComposerRecorder model={model} />
        <div className="min-w-0 flex-1" />
        {model.route.client.isMember ? (
          <MemberModelPicker key={model.route.sid} client={model.route.client} sid={model.route.sid}
            pin={model.modelPreferences.modelPref} onPicked={model.modelPreferences.commitModelPref} />
        ) : (
          <>
            <ComposerResponseControls controls={responseControls} />
            {/* Take back the button's padding so both sides have one gap. */}
            <span data-composer-rule aria-hidden="true" className="-ml-(--layout-composer-model-inset) h-(--vis-icon-mark) w-px shrink-0 bg-edge" />
          </>
        )}
        {/* The stop affordance retires the moment the cancel is
        accepted: the running-turn bubble then carries the single "Vis is
        cancelling" line, and the finished turn carries "Cancelled by
        user." — one state at a time, never a button offering to cancel a
        cancel. */}
        {/* Stop shows only while a turn runs; the draft has its own row, so the
        rail may change width without moving the caret. */}
        {activeWork && !runningTurn?.cancelling && (
          <div className="grid shrink-0 place-items-center icon-row">
            <Button variant="composer-stop" onMouseDown={keepKeyboard} onClick={cancel} aria-label="Stop response">
              <StopIcon className="text-err" />
            </Button>
          </div>
        )}
        <Button
          variant="composer-send"
          // The one filled control in the card: send is the main action.
          className="text-accent-ink enabled:hover:text-white disabled:text-muted"
          onMouseDown={keepKeyboard}
          {...press}
          // Android opens a menu on a long press, which would cancel the hold.
          onContextMenu={(event) => event.preventDefault()}
          // Native keyboard edits can precede React's change event. An
          // empty React snapshot must not block the press that reads the
          // live textarea; send() already rejects genuinely empty input.
          disabled={inVoice || voicePhase !== 'idle' || nativeBusy || isArchived}
          aria-label={running ? 'Queue message' : 'Send message'}
          title={running ? 'Queue behind the running turn. Ctrl+Enter or ⌘Enter sends it now' : 'Send'}
        >
          <SendIcon />
        </Button>
      </div>
    </>
  );
}

export function ComposerCard({ model }: { model: SessionViewModel }) {
  const { slashIndex, fileIndex } = model.completionState;
  const { dropActive } = model.draftAttachments;
  const { pendingComments } = model.sessionSurfaces;
  const { handleDragOver, handleDragLeave, handleDrop } = model.fileIntake;
  const { payloadCommands } = model.composerPayload;
  const { slashMatches, completeSlash, fileMatches, completeFile } = model.completions;
  const { shelvedAttachments } = model.composerMarks;

  return (
    <>
      {/* The draft and its controls: from edge to edge on a phone, in a frame on a wider
        screen. Its own ground sets it apart from the transcript. The completion lists join its top edge.
        A press that misses a control keeps the draft focused: a closing keyboard moves the
        composer and nothing is sent. */}
      <div data-composer-card className="relative bg-input transition-colors sm:border sm:border-field-edge" onMouseDown={keepKeyboardInside}>
        <ComposerSuggestions
          kind="files"
          items={fileMatches}
          selectedIndex={fileIndex}
          onSelect={(file) => completeFile(file.name)}
        />
        <ComposerSuggestions kind="slashes" items={slashMatches} selectedIndex={slashIndex} onSelect={completeSlash} />

        {/* The C-x band stands above this frame, as wide as it. */}
        <div
          data-chord-anchor
          onDragEnter={handleDragOver}
          onDragOver={handleDragOver}
          onDragLeave={handleDragLeave}
          onDrop={handleDrop}
          className={`relative border-0 bg-transparent transition-colors ${dropActive ? 'ring-1 ring-accent ring-inset' : ''}`}
        >
          <ComposerPayloadShelf
            attachments={shelvedAttachments}
            comments={pendingComments}
            commands={payloadCommands}
          />

          <ComposerNotice model={model} />

          {/* The draft on top; attach and voice on the left under it, then the
          model, stop and send on the right. One gutter at the sides, 8px above and below.
          A full-width rule parts the draft from the controls. */}
          <div className="flex flex-col gap-(--layout-composer-gap) edge-inner py-(--layout-composer-padding)">
            <DraftEditor model={model} />

            <ComposerActions model={model} />
          </div>
        </div>
      </div>
    </>
  );
}

function VoiceModelNotice({ model }: { model: SessionViewModel }) {
  const { voiceModel } = model.voiceCapabilities;

  if (voiceModel?.status === 'downloading') {
    const action = voiceModel.phase === 'extracting' ? 'Unpacking' : 'Downloading';
    const progress = voiceModel.progress == null ? '…' : ` · ${Math.round(voiceModel.progress)}%`;
    return (
      <>
        {action} voice model{progress}
      </>
    );
  }
  if (voiceModel?.status === 'failed') {
    return <>Voice model failed{voiceModel.error ? ` · ${voiceModel.error}` : ''}</>;
  }
  if (voiceModel?.status === 'absent') return <>Tap the microphone to install the local voice model</>;
  return null;
}
