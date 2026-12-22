import { Button } from '@/components/ui/button';
import { cn } from '@/lib/utils';
import { AgentDock, TeamPhase } from '../../components/AgentDock';
import { TurnPhaseLine } from '../../components/ChatContent';
import { QueueEditDialog } from '../../components/QueueEditDialog';
import { QueuedTurnsTray } from '../../components/QueuedTurnsTray';
import { SessionArchivedBar } from '../../components/SessionArchived';
import { ArrowDownIcon } from '../../components/icons';
import { speechOutput } from '../../lib/speech';
import { liveVoicePanel } from './live-voice-panel';
import { ComposerCard } from './ComposerCard';
import type { SessionViewModel } from './model';
import { runningTurnPhase } from './turn-phase';

// The floating transcript action returns to the newest messages.
const JUMP_TO_LATEST_CLASS =
  'inline-flex min-h-6 items-center gap-(--layout-xs) rounded-none border border-edge bg-input px-(--layout-sm) face-app type-session-caption emphasis-strong text-dialog-foreground hover:bg-hover transition-[opacity,transform,translate,scale,rotate,background-color] duration-150 after:absolute after:inset-x-0 after:-top-2 after:-bottom-2 after:content-[""] focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 active:scale-[0.97] starting:translate-y-2 starting:opacity-0 motion-reduce:transition-none mouse:after:content-none';

const LiveVoicePanel = liveVoicePanel.Screen;

export function PhaseStatus({ model, joined }: { model: SessionViewModel; joined: boolean }) {
  const { sessionAgentName, connected, runningTurn } = model.turnState;
  if (runningTurn?.status !== 'running') return null;
  const progress = connected && !runningTurn.cancelling ? runningTurn.progress : undefined;
  const props = {
    phase: runningTurnPhase(
      model.visibleTurns.paintedRunningTurn ?? runningTurn,
      connected,
      model.sessionFiles.sessionRoots,
      model.recordingUpdates.watching,
      sessionAgentName ?? 'Vis',
    ),
    wait: progress?.wait,
    busy: progress?.busy,
    startedAt: progress?.extensionWaitStartedAt ?? runningTurn.startedAt,
  };
  if (joined) return <TeamPhase {...props} />;
  return (
    // The same inset as the queue and the composer. A queue frames the line as the top of its card.
    <div
      data-live-phase
      className={cn(
        'w-full min-w-0 border border-b-0 px-(--layout-gutter)',
        model.turnQueue.visibleQueue.length > 0 ? 'border-edge py-(--layout-sm)' : 'border-transparent pb-(--layout-sm)',
      )}
    >
      <TurnPhaseLine docked {...props} />
    </div>
  );
}

function SessionComposer({ model }: { model: SessionViewModel }) {
  const { client, sid } = model.route;
  const { session, draftMessageId, isArchived, isUnarchiving, unarchiveError } = model.conversation;
  const { setError } = model.sessionNotices;
  const { running } = model.turnState;
  const { setQueued, queueDeltasRef, queueMove, visibleQueue, noteQueueDelta, queuePaused } = model.turnQueue;
  const {
    voicePhase,
    setLiveVoiceActive,
    voiceToolbar,
    voiceControlsTarget,
    voiceStarting,
    liveVoiceRequest,
    isVoicePanelShown,
  } = model.voiceState;
  const { rememberQueued, queueEdit, setQueueEdit, editQueued, moveQueued } = model.queuedDrafts;
  const { advertisedAttachmentLimits } = model.recorderOptions;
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
      <div className={isArchived ? 'hidden' : 'contents'} hidden={isArchived}>
        {isVoicePanelShown && (
          <div className="mb-(--layout-compact) empty:hidden">
            <LiveVoicePanel
              key={`${client.base}:${sid}`}
              client={client}
              sid={sid}
              title={title}
              startRequest={liveVoiceRequest.sid === sid ? liveVoiceRequest.count : 0}
              controlsTarget={voiceControlsTarget}
              toolbar={voiceToolbar}
              disabled={voiceStarting || voicePhase !== 'idle'}
              onActive={setLiveVoiceActive}
              onBegin={() => speechOutput.stop()}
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
        <QueuedTurnsTray
          key={sid}
          client={client}
          sid={sid}
          queued={visibleQueue}
          paused={queuePaused}
          running={running}
          moving={queueMove !== null}
          onMove={moveQueued}
          onEdit={editQueued}
          onError={setError}
        />
        <ComposerCard model={model} />
      </div>
    </>
  );
}

export function SessionFooter({ model }: { model: SessionViewModel }) {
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
        className={`relative z-10 shrink-0 ${isArchived && !isSubagent ? 'bg-panel-2' : 'bg-ink'} ${isSubagent || isArchived ? 'pb-layout-bottom pl-(--layout-safe-left) pr-(--layout-safe-right)' : 'border-t border-edge pt-(--layout-sm) pb-layout-bottom-extra pl-(--layout-safe-left-plus-sm) pr-(--layout-safe-right-plus-sm) sm:pl-(--layout-safe-left-plus-md) sm:pr-(--layout-safe-right-plus-md)'} ${artifactsOpen ? 'hidden' : ''}`}
      >
        {/* The composer fills the footer edge to edge and top to bottom. The footer's
          top line is its one border; focus shows as an accent line inside it. It takes the
          footer's ground, so the card, the footer and the buttons read as one surface. */}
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
            <ArrowDownIcon className="size-3" />
            {remainingMessages} {remainingMessages === 1 ? 'message' : 'messages'}
          </Button>
        )}

        {/* The live team of this session, above the composer. */}
        <AgentDock
          renderPhase={joined => <PhaseStatus model={model} joined={joined} />}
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
            <SessionComposer model={model} />
          </>
        )}
      </footer>
    </>
  );
}
