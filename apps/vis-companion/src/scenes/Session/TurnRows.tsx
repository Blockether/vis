import { useCallback, useMemo, useState } from 'react';
import { storedLeaderLane } from '@/components/AgentTeam/agent-team';
import { AssistantMessage, UserMessage, transcriptEnterClass } from '@/scenes/ChatContent/ChatContent';
import { StoredTurnRow, TurnChunks } from '@/scenes/TranscriptRows/TranscriptRows';
import type { SessionParts, SessionViewModel } from './model';
import { rowId } from './turn-data';

function useStoredRows({
  route: { client, sid, onOpenSession },
  sessionNotices: { setError },
  turnState: { sessionAgentName },
  transcriptWindow: { handedOverRowId },
  historyOffset: { earlierRemaining },
  artifacts: { openLinkedArtifact },
  readingPlace: { revealTarget },
  visibleTurns: { runningTurnId, hasRunningTurn, paintableTurns, renderStart, visibleTurns },
  sessionTeam: { turnsSettled, teamFor },
}: Pick<
  SessionParts,
  | 'route'
  | 'sessionNotices'
  | 'turnState'
  | 'transcriptWindow'
  | 'historyOffset'
  | 'artifacts'
  | 'readingPlace'
  | 'visibleTurns'
  | 'sessionTeam'
>) {
  // The turn a fork is being cut through, so its own verb can say so while the
  // gateway copies the conversation. The fork is a session of its own; the app
  // goes straight into it and this one stays exactly as it was.
  const [forkingTurnId, setForkingTurnId] = useState<string | null>(null);
  const forkThrough = useCallback(
    async (turnId: string) => {
      setForkingTurnId(turnId);
      setError(null);
      try {
        const forked = await client.forkSession(sid, turnId);
        onOpenSession(forked.id, true);
      } catch (cause) {
        setError((cause as Error).message);
      }
      setForkingTurnId(null);
    },
    [client, sid, onOpenSession, setError],
  );

  const turnRows = useMemo(
    () =>
      visibleTurns.map((turn, index) => (
        <StoredTurnRow
          key={turn.turn_id}
          turn={turn}
          feedPosition={earlierRemaining + renderStart + index + 1}
          feedSize={earlierRemaining + paintableTurns.length + Number(!!runningTurnId)}
          agentName={sessionAgentName}
          onFork={turn.turn_id && !client.isMember ? () => void forkThrough(turn.turn_id) : undefined}
          isForking={forkingTurnId === turn.turn_id}
          settled={turnsSettled || hasRunningTurn || index < visibleTurns.length - 1}
          // The row that just replaced the running-turn bubble inherits a trace the
          // reader is looking at: it mounts whole instead of ramping the
          // transcript back down to a screenful and up again.
          searching={revealTarget === turn.turn_id}
          whole={handedOverRowId !== '' && rowId(turn) === handedOverRowId}
          client={client}
          sid={sid}
          onOpenAttachment={openLinkedArtifact}
          team={teamFor(turn.turn_id, storedLeaderLane(turn))}
        />
      )),
    [
      teamFor,
      visibleTurns,
      revealTarget,
      paintableTurns.length,
      earlierRemaining,
      renderStart,
      runningTurnId,
      turnsSettled,
      hasRunningTurn,
      handedOverRowId,
      client,
      sid,
      openLinkedArtifact,
      forkThrough,
      forkingTurnId,
      sessionAgentName,
    ],
  );

  return { turnRows };
}

function useLiveRows({
  route: { client, sid },
  turnState: { sessionAgentName, openedAt, runningTurn },
  historyOffset: { earlierRemaining },
  artifacts: { openLinkedArtifact },
  submissionState: { hidePendingPrompt },
  visibleTurns: { paintableTurns, paintedRunningTurn, openingSteps },
  sessionTeam: { teamFor },
  appViews: { traceViews },
  recordingUpdates: { runningTurnAttachments },
}: Pick<
  SessionParts,
  | 'route'
  | 'turnState'
  | 'historyOffset'
  | 'artifacts'
  | 'submissionState'
  | 'visibleTurns'
  | 'sessionTeam'
  | 'appViews'
  | 'recordingUpdates'
>) {
  // Every live view is now a view. Protocol 7 gave Activity to the form that
  // produced it, so no picture below the transcript is a Python slot's twin and
  // nothing has to be held back from the rail to avoid painting it twice.
  const liveRow = useMemo(() => {
    if (!runningTurn || !paintedRunningTurn) return null;
    // A screenshot just sent lives only in this device's memory until the turn
    // is persisted: the live rail and the queue tray ship no attachment bytes.
    // Before the gateway names the turn, the rail's own copy draws the chips, so the
    // message does not show the bare marker first and wrap again when the id comes.
    const cached = runningTurnAttachments?.length
      ? runningTurnAttachments
      : client.cachedSentAttachments(sid, runningTurn.id);
    const liveAttachments = cached?.length
      ? cached
      : runningTurn.attachments?.length
        ? runningTurn.attachments
        : runningTurn.imagePreviews;
    // A restored turn lands still, like the transcript it joins. Only a turn that starts
    // while the reader watches enters with the live animation.
    const restored = runningTurn.createdAt !== undefined && runningTurn.createdAt < openedAt;
    return (
      <article
        className={restored ? undefined : transcriptEnterClass}
        data-live="true"
        tabIndex={-1}
        aria-posinset={earlierRemaining + paintableTurns.length + 1}
        aria-setsize={earlierRemaining + paintableTurns.length + 1}
        data-turn-id={runningTurn.id}
      >
        {(!hidePendingPrompt || !!runningTurn.id) &&
          runningTurn.requestKind !== 'council' &&
          (runningTurn.request || (liveAttachments?.length ?? 0) > 0) && (
            <UserMessage
              author={runningTurn.author}
              position={runningTurn.position}
              createdAt={runningTurn.createdAt ?? runningTurn.startedAt}
              attachments={liveAttachments}
              client={client}
              sid={sid}
              turnId={runningTurn.id}
            >
              {runningTurn.request}
            </UserMessage>
          )}
        {openingSteps && <div aria-hidden="true" data-anchor="skip" data-earlier-steps="" />}
        <AssistantMessage
          agentName={sessionAgentName}
          turn={paintedRunningTurn}
          streaming
          isNewTurn={!restored}
          phaseInFooter
          client={client}
          sid={sid}
          onOpenAttachment={openLinkedArtifact}
          liveViews={traceViews}
          team={teamFor(runningTurn.id)}
        />
      </article>
    );
  }, [
    teamFor,
    earlierRemaining,
    paintableTurns.length,
    runningTurn,
    paintedRunningTurn,
    openingSteps,
    hidePendingPrompt,
    openedAt,
    client,
    sid,
    runningTurnAttachments,
    traceViews,
    openLinkedArtifact,
    sessionAgentName,
  ]);
  return { liveRow };
}

export function TurnRows({ model }: { model: SessionViewModel }) {
  const { visibleTurns, pinnedTurnId } = model.visibleTurns;
  const { turnRows } = useStoredRows(model);
  const { liveRow } = useLiveRows(model);
  return (
    <>
      <TurnChunks turns={visibleTurns} rows={turnRows} pinnedTurnId={pinnedTurnId} />
      {liveRow}
    </>
  );
}
