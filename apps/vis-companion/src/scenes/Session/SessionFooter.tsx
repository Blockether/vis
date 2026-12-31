import { type ReactNode, useCallback, useId, useRef, useState } from 'react';
import { Button } from '@/components/Button/Button';
import { cn } from '@/lib/utils';
import { AgentDock, TeamPhase } from '@/components/AgentDock/AgentDock';
import { TurnPhaseLine } from '@/scenes/ChatContent/ChatContent';
import { QueueEditDialog } from '@/scenes/QueueEditDialog/QueueEditDialog';
import { QueuedTurnsTray, QueueToggle } from '@/scenes/QueuedTurnsTray/QueuedTurnsTray';
import { SessionArchivedBar } from '@/components/SessionArchivedBar/SessionArchivedBar';
import { iconSize } from '@/lib/ui/classes';
import { ArrowDownIcon, DownloadIcon } from '@/components/Icons/Icons';
import { keepKeyboardInside } from '@/lib/keyboard';
import { QueueFlight } from '@/lib/queue-flight';
import { downloadArtifact } from '@/lib/artifact-share';
import { speechOutput } from '@/lib/speech';
import { liveVoicePanel } from './live-voice-panel';
import { ComposerCard } from './ComposerCard';
import { StatusLines, StatusToggle, type StatusLine } from '@/components/StatusLines/StatusLines';
import { CollapsibleContent } from '@/components/Collapsible/Collapsible';
import { voiceDownloadLines } from './voice-download-lines';
import type { SessionViewModel } from './model';
import { runningTurnIteration, runningTurnPhase } from './turn-phase';

// The floating transcript action returns to the newest messages.
const JUMP_TO_LATEST_CLASS =
  'inline-flex vertical-target min-h-(--layout-composer-action-height) items-center gap-(--layout-xs) rounded-none border border-edge bg-input px-(--layout-md) mouse:px-(--layout-sm) face-app type-session-caption emphasis-strong text-dialog-foreground hover:bg-hover transition-[opacity,transform,translate,scale,rotate,background-color] focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-accent-edge active:scale-[0.97] starting:translate-y-2 starting:opacity-0 motion-reduce:transition-none';

const LiveVoicePanel = liveVoicePanel.Screen;
const stopReading = () => speechOutput.stop();

export function PhaseStatus({ model, joined, controls }: { model: SessionViewModel; joined: boolean; controls?: ReactNode }) {
  const { sessionAgentName, connected, runningTurn } = model.turnState;
  if (runningTurn?.status !== 'running') return null;
  const progress = connected && !runningTurn.cancelling ? runningTurn.progress : undefined;
  const steps = model.visibleTurns.paintedRunningTurn?.steps ?? [];
  const props = {
    phase: runningTurnPhase(
      runningTurn,
      steps,
      connected,
      model.sessionFiles.sessionRoots,
      model.recordingUpdates.watching,
      sessionAgentName ?? 'Vis',
    ),
    iteration: runningTurnIteration(runningTurn, steps),
    wait: progress?.wait,
    busy: progress?.busy,
    startedAt: progress?.extensionWaitStartedAt ?? runningTurn.startedAt,
    controls,
  };
  if (joined) return <TeamPhase {...props} />;
  return (
    <div data-live-phase className="w-full min-w-0 border-b border-edge max-sm:bg-ink sm:border sm:border-b-0 sm:border-field-edge edge-inner">
      <TurnPhaseLine docked {...props} />
    </div>
  );
}

/** The state of a list under the running line. It belongs to one session: another session starts folded. */
function useSessionFold(sid: string) {
  const [openIn, setOpenIn] = useState<string | null>(null);
  return { open: openIn === sid, onOpenChange: (open: boolean) => setOpenIn(open ? sid : null), listId: useId() };
}

/** The running line with the status and the queue right under it. The team, if any, follows them. */
function PhaseAndQueue({ model, joined, hideComposer }: { model: SessionViewModel; joined: boolean; hideComposer?: boolean }) {
  const { client, sid } = model.route;
  const { setError } = model.sessionNotices;
  const { running, runningTurn } = model.turnState;
  const { queueMove, visibleQueue, queuePaused } = model.turnQueue;
  const { editQueued, moveQueued, steerQueued, gatherQueued } = model.queuedDrafts;
  const fold = useSessionFold(sid);
  const statusFold = useSessionFold(sid);
  // A subagent and an archived session take no input, so they show no queue.
  const takesInput = !model.headerModel.isSubagent && !model.conversation.isArchived;
  const queued = takesInput ? visibleQueue : [];
  const lines = takesInput && !hideComposer ? voiceDownloadLines(model) : [];
  // Download errors stay visible. A voice interruption shares the phase toggle.
  const interrupted = takesInput && !hideComposer && model.voiceState.voiceFailure;
  const failedLines = lines.filter((line) => line.state === 'failed');
  const statusLines = lines.filter((line) => line.state === 'running');
  const { notice, composerNotice, setComposerNotice } = model.draftAttachments;
  const recording = typeof notice === 'object' ? notice?.recording : undefined;
  const noticeLine: StatusLine | null = takesInput && !hideComposer && composerNotice ? {
    id: 'composer-notice', state: 'notice', text: composerNotice, onDismiss: () => setComposerNotice(null),
    ...(recording && { action: { label: 'Save audio', leadingIcon: <DownloadIcon className={iconSize.mark} />, run: () => downloadArtifact(recording, 'dictation.wav') } }),
  } : null;
  if (interrupted) statusLines.unshift(interrupted);
  const isRunning = runningTurn?.status === 'running';
  const hasStatus = isRunning && statusLines.length > 0;
  // Without a running line, or with a paused queue to continue, the queue keeps its own header.
  const inPhaseLine = isRunning && !queuePaused && queued.length > 0;
  const rows = { client, sid, queued, running, onError: setError };
  // The count of the transcript goes on in the queue.
  const settled = model.visibleTurns.visibleTurns.at(-1)?.position;
  const lastTurn = runningTurn ? runningTurn.position ?? (settled === undefined ? undefined : settled + 1) : settled;
  const root = useRef<HTMLDivElement>(null);

  return (
    // The draft keeps the keyboard until the editor of a queued message takes it over.
    <div ref={root} className="contents" onMouseDown={keepKeyboardInside}>
      <QueueFlight root={root} sid={sid} queued={queued} open={fold.open} listId={fold.listId} />
      <PhaseStatus model={model} joined={joined} controls={(hasStatus || inPhaseLine) && (
        <>
          {hasStatus && <StatusToggle lines={statusLines} {...statusFold} />}
          {inPhaseLine && <QueueToggle count={queued.length} {...fold} />}
        </>
      )} />
      <StatusLines lines={noticeLine ? [...failedLines, noticeLine] : failedLines} />
      {statusLines.length > 0 && (
        // Without a running line nothing can open the status, so it stays open.
        <CollapsibleContent id={statusFold.listId} open={!isRunning || statusFold.open} isKept growsUp>
          <StatusLines lines={statusLines} />
        </CollapsibleContent>
      )}
      <QueuedTurnsTray
        key={sid}
        {...rows}
        {...fold}
        paused={queuePaused}
        lastTurn={lastTurn}
        moving={queueMove !== null}
        onMove={moveQueued}
        onSteer={steerQueued}
        onGather={gatherQueued}
        onEdit={editQueued}
        inPhaseLine={inPhaseLine}
      />
    </div>
  );
}

function SessionComposer({ model, hidden }: { model: SessionViewModel; hidden?: boolean }) {
  const { client, sid } = model.route;
  const { session, draftMessageId, isArchived, isUnarchiving, unarchiveError } = model.conversation;
  const { setQueued, queueDeltasRef, noteQueueDelta } = model.turnQueue;
  const {
    voicePhase,
    setLiveVoiceActive,
    setSpeechDownload,
    voiceToolbar,
    voiceEnd,
    voiceControlsTarget,
    voiceStarting,
    liveVoiceRequest,
    isVoicePanelShown,
  } = model.voiceState;
  const { rememberQueued, queueEdit, setQueueEdit } = model.queuedDrafts;
  const { advertisedAttachmentLimits } = model.recorderOptions;
  const { composerRef, attachmentsRef } = model.draft;
  const { setComposerNotice } = model.draftAttachments;
  // Voice takes over the message box, so it never starts over a draft written during the download.
  const mayStartAfterDownload = useCallback(() => {
    if (!composerRef.current?.value.trim() && !attachmentsRef.current.length) return true;
    setComposerNotice('Voice is ready. Send or clear the message, then start hands-free voice.');
    return false;
  }, [composerRef, attachmentsRef, setComposerNotice]);
  const { unarchive } = model.sessionSubmission;
  const { title } = model.sessionTitle;

  return (
    <>
      {isArchived && (
        <SessionArchivedBar
          archivedAt={session?.archived_at}
          isUnarchiving={isUnarchiving}
          error={unarchiveError?.key === draftMessageId ? unarchiveError.message : null}
          onUnarchive={() => void unarchive()}
        />
      )}
      {/* Keep the draft mounted while the footer replaces the input controls. */}
      <div className={isArchived || hidden ? 'hidden' : 'contents'} hidden={isArchived || hidden}>
        {isVoicePanelShown && (
          <div className={voiceToolbar ? 'contents' : 'empty:hidden max-sm:border-b max-sm:border-edge max-sm:bg-ink max-sm:edge-inner max-sm:py-(--layout-compact) sm:mb-(--layout-compact)'}>
            <LiveVoicePanel
              key={`${client.base}:${sid}`}
              client={client}
              sid={sid}
              title={title}
              startRequest={liveVoiceRequest.sid === sid ? liveVoiceRequest.count : 0}
              controlsTarget={voiceControlsTarget}
              toolbar={voiceToolbar}
              endTarget={voiceEnd}
              disabled={voiceStarting || voicePhase !== 'idle'}
              onActive={setLiveVoiceActive}
              onDownload={setSpeechDownload}
              mayStartAfterDownload={mayStartAfterDownload}
              onFailure={voiceControlsTarget ? undefined : model.voiceState.setVoiceFailure}
              onBegin={stopReading}
            />
          </div>
        )}

        {queueEdit?.sid === sid && (
          <QueueEditDialog
            edit={queueEdit}
            client={client}
            limits={advertisedAttachmentLimits}
            onClose={() => setQueueEdit(null)}
            onSaved={(row, authored) => {
              if (queueDeltasRef.current.get(row.turnId)?.row === null) return;
              rememberQueued(row.turnId, authored);
              noteQueueDelta(row.turnId, row);
              setQueued((rows) => rows.map((item) => (item.turnId === row.turnId ? { ...item, ...row } : item)));
            }}
          />
        )}
        <ComposerCard model={model} />
      </div>
    </>
  );
}

export function SessionFooter({ model, hideComposer }: { model: SessionViewModel; hideComposer?: boolean }) {
  const { sid, onOpenSession } = model.route;
  const { isArchived } = model.conversation;
  const { safeBottomStyle } = model.draft;
  const { showJump, remainingMessages } = model.transcriptWindow;
  const { artifactsOpen } = model.artifacts;
  const { scrollToEnd } = model.transcriptFollow;
  const { slashMatches, fileMatches } = model.completions;
  const { runningTurnId } = model.visibleTurns;
  const { agents, clocks, runningLeader } = model.sessionTeam;
  const { isSubagent } = model.headerModel;

  return (
    <>
      {/* `sm:pt-(--layout-sm)`, never `sm:py-(--layout-sm)`: the `sm` variant is emitted after the base
        rules, so a shorthand there would drop `--safe-bottom` — and `sm` is
        exactly where a phone lands when it is turned on its side, home
        indicator included.

        It is HIDDEN while the artifacts sheet is open. The sheet is the whole box
        then, and a composer standing under a screen of thumbnails is a band of
        chrome for a message nobody is writing — on a tablet it is the biggest thing
        on a screen that is not about it. Hidden rather than unmounted, so the draft,
        the caret and the queued turns survive a look at what the session made. */}
      <footer
        style={safeBottomStyle}
        className={`relative z-10 shrink-0 composer-insets ${isSubagent ? 'border-edge bg-ink pb-layout-bottom max-sm:has-data-live-phase:border-t max-sm:has-data-agent-dock:border-t sm:pl-(--layout-safe-left) sm:pr-(--layout-safe-right)' : isArchived ? 'bg-panel-2 pb-layout-bottom pl-(--layout-safe-left) pr-(--layout-safe-right)' : 'border-t border-edge bg-input pb-layout-bottom sm:bg-ink sm:pt-(--layout-sm) sm:pb-layout-bottom-extra sm:edge-start sm:edge-end'} ${artifactsOpen ? 'hidden' : ''}`}
      >
        {/* On a phone the composer and the bands above it fill the footer edge to edge: the
          footer draws the top line, and each band the line below it. A wider screen frames them. */}
        {/* Anchored to the footer's top edge, so it always clears the queue
          tray and composer no matter how tall they grow. Hidden while a
          completion list occupies the same strip. */}
        {showJump && !fileMatches.length && !slashMatches.length && (
          <Button
            variant="plain"
            nativeClick
            className={cn(JUMP_TO_LATEST_CLASS, 'absolute bottom-full left-1/2 z-20 mb-(--layout-sm) -translate-x-1/2')}
            onClick={() => scrollToEnd('smooth')}
          >
            <ArrowDownIcon className="size-(--icon-row)" />
            {remainingMessages} {remainingMessages === 1 ? 'message' : 'messages'}
          </Button>
        )}

        {/* The live team of this session, above the composer. */}
        <AgentDock
          renderPhase={joined => <PhaseAndQueue model={model} joined={joined} hideComposer={hideComposer} />}
          agents={agents}
          clocks={clocks}
          sid={sid}
          runningTurnId={runningTurnId}
          onOpen={onOpenSession}
          leader={runningLeader}
        />

        {/* A subagent session takes no input: its leader gives it work. */}
        {!isSubagent && (
          <>
            <SessionComposer model={model} hidden={hideComposer} />
          </>
        )}
      </footer>
    </>
  );
}
