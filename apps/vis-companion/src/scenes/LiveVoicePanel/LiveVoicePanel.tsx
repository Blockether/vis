import { Item } from '@/components/Item/Item';
import { useCallback, useEffect, useEffectEvent, useLayoutEffect, useMemo, useRef, useState, type ReactNode } from 'react';
import { createPortal } from 'react-dom';
import { Capacitor } from '@capacitor/core';
import {
  CircleAlertIcon,
  CloseIcon,
  LoadingIcon,
  MicIcon,
  MicOffIcon,
  MoreIcon,
  SpeakerIcon,
  StopIcon,
} from '@/components/Icons/Icons';
import { DropdownMenu, DropdownMenuContent, DropdownMenuItem } from '@/components/DropdownMenu/DropdownMenu';
import { MENU_WIDTH } from '@/lib/ui/menu-sizes';
import { Button } from '@/components/Button/Button';
import { StatusLines, type StatusLine } from '@/components/StatusLines/StatusLines';
import { Checkbox } from '@/components/Checkbox/Checkbox';
import { menuPosition, type MenuPosition } from '@/lib/anchored-menu';
import {
  createLiveVoiceAudio,
  liveVoiceDeviceReason,
  liveVoiceNeedsVerification,
} from '@/lib/live-voice-audio';
import { LiveVoiceSession, cancellableVoiceTurn, liveVoiceStatus } from '@/lib/live-voice';
import { prepareVoice, voiceModelLabel, type VoiceDownload, type VoiceModelSource } from '@/lib/live-voice-model';
import type { LiveVoiceView, LiveVoiceGateway } from '@/lib/live-voice';
import {
  claimLiveVoice,
  currentLiveVoice,
  isLiveVoiceActive,
  isLiveVoiceOf,
  updateLiveVoice,
  useLiveVoice,
  watchVoiceActivity,
} from '@/lib/live-voice-owner';

const VOICE_ELSEWHERE = 'Hands-free voice is live in another session. End it there first.';

function useSessionVoice(base: string, sid: string, title: string, dismissed: object | null) {
  const voice = useLiveVoice();
  const mine = isLiveVoiceOf(voice, base, sid) ? voice : null;
  const view = mine && mine.session !== dismissed ? mine.view : null;
  const mineSession = mine?.session;
  useEffect(() => {
    if (mineSession) updateLiveVoice(mineSession, { title });
  }, [mineSession, title]);
  return { mine, mineSession, view };
}

/** Run `start` once for each new request, unless the panel leaves first. */
function useStartRequest(request: number, start: () => void) {
  const run = useEffectEvent(start);
  useLayoutEffect(() => {
    let dropped = false;
    if (request) queueMicrotask(() => {
      if (!dropped) run();
    });
    return () => {
      dropped = true;
    };
  }, [request]);
}

/** A start request is the microphone action: it connects at once. Leaving the session keeps the voice. */
export function LiveVoicePanel({
  client,
  sid,
  title,
  disabled,
  startRequest = 0,
  controlsTarget,
  toolbar,
  endTarget,
  onActive,
  onBegin,
  onDownload,
  onFailure,
  mayStartAfterDownload,
}: {
  client: LiveVoiceGateway & VoiceModelSource & { readonly base: string };
  sid: string;
  title: string;
  disabled: boolean;
  onFailure?: (line: StatusLine | null) => void;
  startRequest?: number;
  controlsTarget?: Element | null;
  toolbar?: Element | null;
  /** Holds the button that ends the voice, in the place of Send. */
  endTarget?: Element | null;
  onActive: (active: boolean) => void;
  onBegin: () => void;
  /** The model that a start waits for. Null when nothing downloads. */
  onDownload?: (download: VoiceDownload | null) => void;
  /** Asked once after a download. False ends the start without an error, such as for a draft. */
  mayStartAfterDownload?: () => boolean;
}) {
  // A restart hides the closed view of the voice that it replaces.
  const [dismissed, setDismissed] = useState<object | null>(null);
  const { mine, mineSession, view } = useSessionVoice(client.base, sid, title, dismissed);
  const [reason, setReason] = useState<string | null>(null);
  const [loading, setLoading] = useState(false);
  const [download, setDownload] = useState<VoiceDownload | null>(null);
  const [requested, setRequested] = useState(false);
  const muted = useRef(false);
  const [mobile] = useState(liveVoiceNeedsVerification);
  const [needsConsent] = useState(
    () => liveVoiceNeedsVerification() && Capacitor.getPlatform() !== 'ios',
  );
  const [consent, setConsent] = useState(false);
  const ownSession = useCallback(() => {
    const current = currentLiveVoice();
    return isLiveVoiceOf(current, client.base, sid) ? current?.session ?? null : null;
  }, [client, sid]);
  const attempt = useRef(0);
  const [handledRequest, setHandledRequest] = useState(0);
  const pending = useRef(false);
  const reportActivity = useEffectEvent(onActive);
  const reportDownload = useCallback((next: VoiceDownload | null) => {
    setDownload(next);
    onDownload?.(next);
  }, [onDownload]);
  const dropDownload = useEffectEvent(() => onDownload?.(null));
  // Only a pending start ends with the screen. A started voice belongs to the device.
  useEffect(() => {
    const stop = watchVoiceActivity(client.base, sid, reportActivity);
    return () => {
      stop();
      attempt.current += 1;
      pending.current = false;
      reportActivity(false);
      dropDownload();
    };
  }, [client, sid]);
  const active = view && (view.phase === 'starting' || view.phase === 'live');
  useEffect(() => {
    // A lock-screen control can mute. A retry starts with the same microphone state.
    if (active && view) muted.current = view.muted;
  }, [active, view]);
  const start = useCallback(async () => {
    if (pending.current) return;
    if (disabled) {
      setLoading(false);
      return;
    }
    const other = currentLiveVoice();
    if (isLiveVoiceActive(other) && !isLiveVoiceOf(other, client.base, sid)) {
      setLoading(false);
      setReason(VOICE_ELSEWHERE);
      return;
    }
    const id = ++attempt.current;
    pending.current = true;
    setConsent(false);
    setLoading(true);
    setReason(null);
    onBegin();
    onActive(true);
    const connect = async () => {
      const previous = ownSession();
      await previous?.stop();
      if (attempt.current !== id) return;
      setDismissed(previous);
      const deviceReason = liveVoiceDeviceReason();
      if (deviceReason) throw new Error(deviceReason);
      let capabilities = await client.liveVoiceCapabilities();
      if (attempt.current !== id) return;
      if (capabilities.enabled) {
        // A conversation needs a recognizer and a voice. The microphone waits for both.
        let isDownloaded = false;
        await prepareVoice(client, capabilities, () => attempt.current === id, (next) => {
          isDownloaded = true;
          reportDownload(next);
        });
        if (attempt.current !== id) return;
        if (isDownloaded && mayStartAfterDownload && !mayStartAfterDownload()) {
          reportDownload(null);
          setRequested(false);
          onActive(false);
          return;
        }
        if (!capabilities.available) capabilities = await client.liveVoiceCapabilities();
        if (attempt.current !== id) return;
      }
      if (!capabilities.enabled || !capabilities.available) {
        throw new Error(capabilities.reason ?? 'Hands-free voice is unavailable on this gateway.');
      }
      reportDownload(null);
      const next = new LiveVoiceSession({
        gateway: client,
        sid,
        audio: createLiveVoiceAudio(mobile),
        muted: muted.current,
        changed: (state) => updateLiveVoice(next, { view: state }),
      });
      if (!claimLiveVoice({ base: client.base, sid, title, session: next, view: next.current() }))
        throw new Error(VOICE_ELSEWHERE);
      void next.start();
    };
    await connect().catch((error: unknown) => {
      if (attempt.current !== id) return;
      reportDownload(null);
      setReason(error instanceof Error ? error.message : 'Could not connect to voice. Try again.');
      onActive(false);
    }).finally(() => {
      if (attempt.current === id) {
        pending.current = false;
        setLoading(false);
      }
    });
  }, [client, sid, title, disabled, mobile, onActive, onBegin, ownSession, reportDownload, mayStartAfterDownload]);
  if (startRequest && handledRequest !== startRequest) {
    setHandledRequest(startRequest);
    if (!isLiveVoiceActive(mine)) {
      setRequested(true);
      // The first frame already shows the connection, not the button of a start.
      setLoading(!needsConsent && !disabled);
      setReason(null);
      setConsent(false);
      setDismissed(mineSession ?? null);
    }
  }
  // Android alone waits for the testing checkbox before it connects.
  useStartRequest(startRequest, () => {
    if (!needsConsent && !isLiveVoiceActive(mine)) void start();
  });
  const dismiss = useCallback(() => {
    setDismissed(ownSession());
    setReason(null);
    setRequested(false);
  }, [ownSession]);
  const retry = useCallback(() => {
    if (!needsConsent) return void start();
    setDismissed(ownSession());
    setReason(null);
    setConsent(false);
    setRequested(true);
  }, [needsConsent, ownSession, start]);
  const ownToolbar = controlsTarget ? null : toolbar;
  const ownEnd = controlsTarget ? null : endTarget;
  const renderControls = (content: ReactNode) =>
    controlsTarget ? createPortal(content, controlsTarget) : content;
  if (!requested && !view) return null;
  if (loading) {
    return renderControls(
      <LiveVoicePanelContent
        view={null}
        connecting
        waiting={download && voiceModelLabel(download.kind, download.model)}
        toolbar={ownToolbar}
        endTarget={ownEnd}
        disabled={disabled}
        reason={null}
        onStart={() => undefined}
        onMute={() => undefined}
        onOutputMute={() => undefined}
        onStopSpeech={() => undefined}
        onCancelTask={() => undefined}
        onEnd={() => {
          attempt.current += 1;
          pending.current = false;
          setLoading(false);
          setRequested(false);
          reportDownload(null);
          onActive(false);
        }}
      />,
    );
  }
  if (view?.phase === 'closed' && view.reconciled && !view.message) return null;
  return renderControls(
    <LiveVoicePanelContent
      view={view}
      toolbar={ownToolbar}
      endTarget={ownEnd}
      disabled={disabled}
      mobile={needsConsent}
      allowMobileTest={consent}
      onAllowMobileTest={setConsent}
      reason={reason}
      onFailure={onFailure}
      onRetry={retry}
      onStart={() => void start()}
      onMute={(next) => {
        muted.current = next;
        ownSession()?.setMuted(next);
      }}
      onOutputMute={(next) => ownSession()?.setOutputMuted(next)}
      onStopSpeech={() => ownSession()?.interrupt()}
      onCancelTask={(turnId) => ownSession()?.cancelTask(turnId)}
      onEnd={() => {
        void ownSession()?.stop();
      }}
      onDismiss={dismiss}
    />
  );
}

function useVoiceFailure(stopped: boolean, text: string, disabled: boolean, run: () => void,
  onDismiss?: () => void, onFailure?: (line: StatusLine | null) => void) {
  const failure = useMemo<StatusLine | null>(() => stopped ? {
    id: 'live-voice', state: 'failed', text, summary: 'Voice stopped',
    region: 'Hands-free voice', dismissLabel: 'Close voice panel', onDismiss,
    retry: { label: 'Retry voice', disabled, run },
  } : null, [stopped, text, disabled, onDismiss, run]);
  useLayoutEffect(() => {
    if (!onFailure || !failure) return;
    onFailure(failure);
    return () => onFailure(null);
  }, [onFailure, failure]);
  return failure;
}

/** Present media state without acquiring a device or opening a connection. */
export function LiveVoicePanelContent({
  view,
  connecting = false,
  waiting = null,
  toolbar,
  endTarget,
  disabled,
  reason,
  onFailure,
  onRetry,
  onStart,
  onMute,
  onOutputMute,
  onStopSpeech,
  onCancelTask,
  onEnd,
  onDismiss,
  mobile = false,
  allowMobileTest = false,
  onAllowMobileTest,
}: {
  view: LiveVoiceView | null;
  /** The gateway has no session yet. Only End is available. */
  connecting?: boolean;
  /** What the connection waits for, such as a download. */
  waiting?: string | null;
  toolbar?: Element | null;
  /** Holds the End button. Without it End stands beside the other controls. */
  endTarget?: Element | null;
  disabled: boolean;
  onFailure?: (line: StatusLine | null) => void;
  reason: string | null;
  onRetry?: () => void;
  onStart: () => void;
  onMute: (muted: boolean) => void;
  onOutputMute: (muted: boolean) => void;
  onStopSpeech: () => void;
  onCancelTask: (turnId: string) => void;
  onEnd: () => void;
  /** Hides a stopped panel. The next microphone action shows it again. */
  onDismiss?: () => void;
  mobile?: boolean;
  allowMobileTest?: boolean;
  onAllowMobileTest?: (allowed: boolean) => void;
}) {
  const [menu, setMenu] = useState<MenuPosition | null>(null);
  const { status, stopped, cancelTarget, face, details, live, stoppable } = voicePresentation({ connecting, waiting, view, reason });
  const message = reason || view?.message || 'Voice stopped.';
  const uncertain = view && !view.reconciled;
  const text = uncertain ? 'Check the session before retrying. ' + message : message;
  const run = onRetry ?? onStart;
  const failure = useVoiceFailure(stopped, text, disabled, run, onDismiss, onFailure);
  if (failure) return onFailure ? null : <StatusLines lines={[failure]} />;
  const actions = status && face && (
    <VoiceActions {...{
      toolbar, endTarget, face, details, live, status, onMute, stoppable, onStopSpeech, onEnd, menu, setMenu, view,
      onOutputMute, cancelTarget, onCancelTask,
    }} />
  );
  if (toolbar && status && face) {
    return (
      <>
        {createPortal(actions, toolbar)}
        {view?.message && <StatusLines lines={[{ id: 'voice-notice', text: view.message, state: 'notice' }]} />}
      </>
    );
  }
  return (
    <section
      aria-label="Hands-free voice"
      className="px-(--layout-md) face-app py-(--layout-xs)"
    >
      {face && (
        <div className="flex min-h-11 items-center gap-(--layout-gap) mouse:min-h-7">
          <face.Icon className={`size-(--icon-row) shrink-0 ${face.ink}`} />
          <div role="status" className="min-w-0 flex-1">
            <p className={`type-detail emphasis-strong ${face.ink}`}>{face.title}</p>
            {details.length > 0 && (
              <p className="flex flex-wrap gap-x-(--layout-md) type-detail text-muted">
                {details.map((detail) => (
                  <span key={detail}>{detail}</span>
                ))}
              </p>
            )}
          </div>
          {actions}
        </div>
      )}
      <VoiceNotices {...{
        view, status, mobile, allowMobileTest, onAllowMobileTest, onDismiss,
        disabled, onStart,
      }} />
    </section>
  );
}

function voicePresentation({ connecting, waiting, view, reason }: {
  connecting: boolean;
  waiting: string | null;
  view: LiveVoiceView | null;
  reason: string | null;
}) {
  const status = connecting
    ? ({ state: 'connecting', muted: false, speaking: false, task: null } as const)
    : view
      ? liveVoiceStatus(view)
      : null;
  const stopped = !status && (view !== null || reason !== null);
  const cancelTarget = cancellableVoiceTurn(view);
  const output = view?.state?.output;
  const speech = view && !view.speaks
    ? 'Answers in text'
    : view?.outputMuted || output === 'muted'
      ? 'Speech muted'
      : output === 'playing'
        ? 'Speaking'
        : output === 'committed' || output === 'synthesizing'
          ? 'Preparing speech'
          : null;
  const face = status
    ? {
        connecting: { title: waiting ?? 'Connecting…', Icon: LoadingIcon, ink: 'text-muted' },
        listening: { title: 'Listening', Icon: MicIcon, ink: 'text-ok-ink' },
        speaking: { title: 'Speaking', Icon: SpeakerIcon, ink: 'text-warn' },
        muted: { title: 'Microphone muted', Icon: MicOffIcon, ink: 'text-muted' },
        waiting: {
          title: 'Waiting for you',
          Icon: CircleAlertIcon,
          ink: 'text-accent-ink',
        },
      }[status.state]
    : null;
  // The headline shows one state. The line below shows the task and the speech.
  const details = status
    ? [
        status.state === 'waiting'
          ? 'Use the session input controls.'
          : status.task &&
            { running: 'Task running', queued: 'Task queued', cancelling: 'Cancellation requested' }[
              status.task
            ],
        speech === face?.title ? null : speech,
      ].filter((detail): detail is string => Boolean(detail))
    : [];
  const live = status !== null && status.state !== 'connecting';
  const stoppable =
    live && !view?.outputMuted && (output === 'playing' || output === 'committed' || output === 'synthesizing');
  return { status, stopped, cancelTarget, face, details, live, stoppable };
}

function VoiceActions({
  toolbar, endTarget, face, details, live, status, onMute, stoppable, onStopSpeech, onEnd, menu, setMenu, view,
  onOutputMute, cancelTarget, onCancelTask,
}: {
  toolbar: Element | null | undefined;
  endTarget: Element | null | undefined;
  face: NonNullable<ReturnType<typeof voicePresentation>['face']>;
  details: string[];
  live: boolean;
  status: NonNullable<ReturnType<typeof voicePresentation>['status']>;
  onMute: (muted: boolean) => void;
  stoppable: boolean;
  onStopSpeech: () => void;
  onEnd: () => void;
  menu: MenuPosition | null;
  setMenu: React.Dispatch<React.SetStateAction<MenuPosition | null>>;
  view: LiveVoiceView | null;
  onOutputMute: (muted: boolean) => void;
  cancelTarget: string | null;
  onCancelTask: (turnId: string) => void;
}) {
  // One button for what the reader wants now: stop the speech, or close the microphone.
  const stopsSpeech = stoppable && status.state === 'speaking';
  const end = (
    <Button size="inline" variant="outline" className="shrink-0" aria-label="End voice mode" title="End voice mode" onClick={onEnd}>
      End voice
    </Button>
  );
  return (
    <>
      <div className="flex shrink-0 items-center icon-row">
        {toolbar && <span className="sr-only" role="status">{[face.title, ...details].join('. ')}</span>}
        {live ? (
          <Button
            size="icon"
            variant="ghost"
            className={toolbar ? face.ink : undefined}
            aria-label={stopsSpeech ? 'Stop speech' : status.muted ? 'Unmute microphone' : 'Mute microphone'}
            title={stopsSpeech ? 'Stop speech' : status.muted ? 'Unmute microphone' : 'Mute microphone'}
            aria-pressed={stopsSpeech ? undefined : status.muted}
            onClick={() => stopsSpeech ? onStopSpeech() : onMute(!status.muted)}
          >
            {toolbar || stopsSpeech ? <face.Icon /> : status.muted ? <MicIcon /> : <MicOffIcon />}
          </Button>
        ) : toolbar ? (
          <LoadingIcon className="size-(--icon-row) text-accent-ink" />
        ) : null}
        <VoiceOptions {...{
          live, menu, setMenu, view, onOutputMute, cancelTarget, onCancelTask,
          onMute: stopsSpeech ? onMute : undefined, onStopSpeech: stoppable && !stopsSpeech ? onStopSpeech : undefined,
        }} />
        {!endTarget && end}
      </div>
      {endTarget && createPortal(end, endTarget)}
    </>
  );
}

function VoiceNotices({
  view, status, mobile, allowMobileTest, onAllowMobileTest, onDismiss,
  disabled, onStart,
}: {
  view: LiveVoiceView | null;
  status: ReturnType<typeof voicePresentation>['status'];
  mobile: boolean;
  allowMobileTest: boolean;
  onAllowMobileTest: ((allowed: boolean) => void) | undefined;
  onDismiss: (() => void) | undefined;
  disabled: boolean;
  onStart: () => void;
}) {
  return (
    <>
      {view?.transcript && (
        <p
          aria-label={view.final ? 'Final transcript' : 'Provisional transcript'}
          className={`mt-(--layout-xs) truncate type-copy ${view.final ? '' : 'text-muted'}`}
        >
          {view.transcript}
        </p>
      )}
      {view?.message && (
        <p role="status" className="mt-(--layout-xs) type-detail">
          {view.message}
        </p>
      )}
      <VoiceConsent {...{ status, mobile, allowMobileTest, onAllowMobileTest, onDismiss, disabled, onStart }} />
    </>
  );
}

function VoiceOptions({ live, menu, setMenu, view, onMute, onStopSpeech, onOutputMute, cancelTarget, onCancelTask }: {
  /** Set while the button beside the menu does something else. */
  onMute: ((muted: boolean) => void) | undefined;
  onStopSpeech: (() => void) | undefined;
  live: boolean;
  menu: MenuPosition | null;
  setMenu: React.Dispatch<React.SetStateAction<MenuPosition | null>>;
  view: LiveVoiceView | null;
  onOutputMute: (muted: boolean) => void;
  cancelTarget: string | null;
  onCancelTask: (turnId: string) => void;
}) {
  return (
    <>
      {live && (
        <>
          <Button
            size="icon"
            aria-label="More voice controls"
            variant="ghost"
            aria-haspopup="dialog"
            aria-expanded={menu !== null}
            onClick={(event) =>
              setMenu(menuPosition(event.currentTarget.getBoundingClientRect(), MENU_WIDTH))
            }
          >
            <MoreIcon className="size-(--icon-action)" />
          </Button>
          {menu && view && (
            <DropdownMenu open onOpenChange={() => setMenu(null)}><DropdownMenuContent label="More voice controls" at={menu}>
              {onMute && <DropdownMenuItem
                title="Mute microphone"
                icon={<MicOffIcon className="size-(--icon-row)" />}
                onSelect={() => {
                  setMenu(null);
                  onMute(true);
                }}
              />}
              {onStopSpeech && <DropdownMenuItem
                title="Stop speech"
                icon={<StopIcon className="size-(--icon-row)" />}
                onSelect={() => {
                  setMenu(null);
                  onStopSpeech();
                }}
              />}
              {view.speaks && <DropdownMenuItem
                title={view.outputMuted ? 'Unmute speech' : 'Mute speech'}
                icon={<SpeakerIcon className="size-(--icon-row)" />}
                onSelect={() => {
                  setMenu(null);
                  onOutputMute(!view.outputMuted);
                }}
              />}
              <DropdownMenuItem
                title="Cancel voice task"
                icon={<CloseIcon className="size-(--icon-row)" />}
                variant="destructive"
                disabled={!cancelTarget}
                onSelect={() => {
                  setMenu(null);
                  if (cancelTarget) onCancelTask(cancelTarget);
                }}
              />
            </DropdownMenuContent></DropdownMenu>
          )}
        </>
      )}
    </>
  );
}

function VoiceConsent({ status, mobile, allowMobileTest, onAllowMobileTest, onDismiss, disabled, onStart }: {
  status: ReturnType<typeof voicePresentation>['status'];
  mobile: boolean;
  allowMobileTest: boolean;
  onAllowMobileTest: ((allowed: boolean) => void) | undefined;
  onDismiss: (() => void) | undefined;
  disabled: boolean;
  onStart: () => void;
}) {
  return (
    <>
      {!status && (
        <div>
          {mobile && (
            <>
              <p className="type-detail text-muted">
                Mobile audio is unverified. Use low volume. Test speaker echo before relying on
                hands-free voice.
              </p>
              <Item leading={<Checkbox checked={allowMobileTest} onCheckedChange={onAllowMobileTest} />}>
                Enable mobile audio testing
              </Item>
            </>
          )}
          <Button variant="cancel" onClick={onDismiss}>Cancel</Button>
          <Button disabled={disabled || (mobile && !allowMobileTest)} onClick={onStart}>
            Start voice
          </Button>
        </div>
      )}
    </>
  );
}
