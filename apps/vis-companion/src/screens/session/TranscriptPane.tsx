import { Alert } from '@/components/ui/alert';
import { LoadMore } from '@/components/ui/button';
import { Spinner } from '@/components/ui/spinner';
import { ArtifactsSheet } from '../../components/ArtifactsSheet';
import { BrandLogo } from '../../components/BrandLogo';
import { NoticeToast } from '../../components/NoticeToast';
import { SessionAppSlot } from '../../components/SessionAppSlot';
import { transcriptColumnClass } from '../../components/transcript-column';
import { WelcomeProjectPicker } from '../../components/WelcomeProjectPicker';
import { TraceGrowthContext, TraceOpeningContext } from '../../components/trace-growth';
import { dockTeams } from '../../components/agent-team';
import { TRANSCRIPT_SCROLLER_CLASS } from '../../components/transcript-layout';
import { TurnRows } from './TurnRows';
import type { SessionViewModel } from './model';

// Mirrors the TUI's content-loading treatment, but names BOTH phases of a cold
// open: the network has not answered yet, or a known number of recent turns is
// being mounted and positioned. The count is deliberately turns, the unit the
// session list already teaches; DOM nodes and markdown chunks are implementation.
function LoadingSession({ ready, total }: { ready: number; total: number }) {
  const preparing = total > 0;
  const label = preparing ? `Preparing ${Math.min(ready, total)} of ${total} recent turns…` : 'Loading recent turns…';
  return (
    <div
      // A fast open drops the veil before the label shows, so the label never flashes.
      className="flex min-h-[55vh] items-center justify-center face-app type-session-copy text-white transition-opacity delay-500 duration-200 starting:opacity-0 motion-reduce:duration-0"
      role="status"
      aria-label="Loading recent turns"
    >
      <Spinner />
      <span>&nbsp;&nbsp;{label}</span>
    </div>
  );
}

function SessionWelcome({ model }: { model: SessionViewModel }) {
  const { client, sid } = model.route;
  const { session, setSession, turns, isArchived } = model.conversation;
  const { runningTurn } = model.turnState;
  const { isSubagent, waitNote } = model.headerModel;

  return (
    <>
      {/* Keep the new-session cue fluid: it shares the scroller's available
      height, including when a software keyboard changes it. */}
      {!turns.length && !runningTurn && isSubagent ? (
        // A subagent takes no input, so it has no new-session cue: the foot of its
        // transcript says why it did not start.
        waitNote ? (
          <p
            className="mt-auto type-session-copy text-dialog-hint first-letter:casing-heading"
            role="status"
            data-agent-wait=""
          >
            {waitNote}
          </p>
        ) : null
      ) : !turns.length && !runningTurn && !isArchived ? (
        <div className="flex min-h-0 flex-1 flex-col items-center justify-center px-(--layout-md) text-center transition-[opacity,transform,translate,scale,rotate] duration-300 starting:translate-y-2 starting:opacity-0 motion-reduce:transition-none">
          <BrandLogo className="h-14 max-w-full object-contain sm:h-16" />
          <div className="mt-(--layout-lg) max-w-md">
            {session ? (
              <WelcomeProjectPicker key={sid} client={client} session={session} onChange={setSession} />
            ) : (
              <h2 className="type-page emphasis-heading text-balance text-dialog-foreground">What's next?</h2>
            )}
            <p className="mt-(--layout-xs) type-session-copy text-balance text-dialog-hint">
              Describe a change, ask about the code, or paste a screenshot.
            </p>
          </div>
        </div>
      ) : null}
    </>
  );
}

function TranscriptFeed({ model }: { model: SessionViewModel }) {
  const { turns } = model.conversation;
  const { error, setError } = model.sessionNotices;
  const { loading, runningTurn } = model.turnState;
  const { loadingEarlier, earlierFailed, setEarlierFailed } = model.historyRequest;
  const { scrollRef, transcriptRef, ballastRef } = model.followState;
  const { jumpTarget, revealTarget, isOpeningAtEnd } = model.readingPlace;
  const { followTraceGrowth, releasePin } = model.transcriptFollow;
  const { handleDisclosureClick, handleScroll } = model.transcriptGestures;
  const { earlierTotal, runningTurnId } = model.visibleTurns;
  // A docked team keeps the phase line in its own, lower row.
  const isLive = runningTurn?.status === 'running' &&
    dockTeams(model.sessionTeam.agents, model.route.sid, runningTurnId).length === 0;
  const { earlierMarkRef } = model.earlierTurns;
  const { handleFeedKey } = model.transcriptJump;

  return (
    <>
      {/* The scroller is deliberately NOT a live region. role="log" implies
      aria-live="polite", and WebKit answers that by keeping an AXLiveRegionNode
      set for the subtree and re-diffing it on every mutation: with a whole
      transcript inside, a streaming turn pegged the WebContent process at ~100%
      CPU indefinitely (sampled on device: 3505 of 3609 main-thread samples in
      -[UIKitWebAccessibilityObjectWrapper _performLiveRegionUpdate] ->
      -[AXLiveRegionNode isEqual:]). Streaming is announced instead by the small
      sr-only role="status" node each turn renders, which is what a screen reader
      actually wants: one short phase message, not the entire log re-scanned. */}
      <div
        ref={scrollRef}
        className={`${TRANSCRIPT_SCROLLER_CLASS} bg-ink`}
        data-keeps-reading-position
        onClickCapture={handleDisclosureClick}
        onKeyDown={handleFeedKey}
        onBlur={(event) => {
          delete event.target.dataset.feedFocus;
        }}
        onScroll={handleScroll}
        onPointerDown={releasePin}
        onWheel={releasePin}
        onTouchMove={releasePin}
        role="region"
        aria-label="Transcript"
      >
        <div ref={ballastRef} aria-hidden="true" data-scroll-ballast="" />
        <div
          ref={transcriptRef}
          role="feed"
          aria-label="Session turns"
          aria-busy={loading || loadingEarlier || jumpTarget !== null || revealTarget !== null}
          className={transcriptColumnClass({ empty: !turns.length && !runningTurn, isLive })}
        >
          {error && <Alert variant="destructive">{error}</Alert>}

          <>
            <SessionWelcome model={model} />

            {earlierTotal > 0 && (
              // Not anchorable: this row is pinned above the history it loads, so
              // its own top never moves and anchoring on it would hold nothing
              // while 40 000 px lands underneath it.
              <div ref={earlierMarkRef} data-anchor="skip" data-earlier-turns="">
                {earlierFailed && (
                  <LoadMore
                    aria-label="Try loading earlier turns again"
                    variant="destructive"
                    onClick={() => {
                      setEarlierFailed(false);
                      setError(null);
                    }}
                  >
                    Try again
                  </LoadMore>
                )}
              </div>
            )}

            <TraceGrowthContext.Provider value={followTraceGrowth}>
              <TraceOpeningContext.Provider value={isOpeningAtEnd && jumpTarget === null}>
                <TurnRows model={model} />
              </TraceOpeningContext.Provider>
            </TraceGrowthContext.Provider>
          </>
        </div>
      </div>
    </>
  );
}

export function TranscriptPane({ model }: { model: SessionViewModel }) {
  const { client, sid } = model.route;
  const { turns } = model.conversation;
  const { notices } = model.sessionNotices;
  const { loading, runningTurn } = model.turnState;
  const { visibleTurnCount, hydratedTurnCount } = model.transcriptWindow;
  const { artifactsOpen, artifacts, linkedArtifact, closeArtifacts } = model.artifacts;
  const { setVoiceControlsTarget, isVoicePanelShown } = model.voiceState;
  const { restoring } = model.readingPlace;
  const { openingSteps } = model.visibleTurns;
  const { pickedApp } = model.appPicker;
  const { closeApp } = model.sessionShortcuts;

  return (
    <>
      <div className="relative flex min-h-0 flex-1 flex-col">
        {/* Toasts float over the top-left corner of the transcript rectangle, outside
        the scroller, so they stay put while the transcript scrolls and never cover the
        sidebar. */}
        {notices.page && (
          <div className="pointer-events-none absolute top-3 left-3 z-20 flex w-[calc(100%-1.5rem)] max-w-sm flex-col">
            <NoticeToast notices={notices} />
          </div>
        )}
        {/* The gallery belongs to this session but not to this transcript rectangle:
        it portals into the viewport-pinned shell, so its full-screen contract includes
        the session header and every detail opened from it inherits the whole glass. */}
        {artifactsOpen && (
          <ArtifactsSheet
            client={client}
            sid={sid}
            artifacts={artifacts}
            initialArtifact={linkedArtifact}
            voiceControl={isVoicePanelShown ? <div ref={setVoiceControlsTarget} /> : undefined}
            onClose={closeArtifacts}
          />
        )}
        <TranscriptFeed model={model} />
        {pickedApp?.slot === 'chat' && (
          <SessionAppSlot client={client} sid={sid} view={pickedApp.view} slot="chat" onClose={closeApp} />
        )}
        {(restoring ||
          (loading && (!runningTurn || openingSteps))) && (
          <div className="absolute inset-0 z-10 flex items-center justify-center bg-ink">
            <LoadingSession
              ready={Math.min(hydratedTurnCount, visibleTurnCount, turns.length)}
              total={Math.min(visibleTurnCount, turns.length)}
            />
          </div>
        )}
      </div>
    </>
  );
}
