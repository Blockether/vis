import { DictationContext, ReportDictation, type Dictation } from './lib/dictation';
import {
  type ComponentProps,
  memo,
  type ReactNode,
  useDeferredValue,
  useEffect,
  useRef,
  useState,
} from 'react';
import { DIALOG_SELECTOR } from '@/lib/ui/layers';
import { PluginNavigation, OpenBrowserSettings, OpenMachineSettings, OpenScopedSettings } from './lib/open-settings';
import { useFindKey } from './lib/find-key';
import { onGatewayUnauthorized } from './lib/gateway';
import { normalizeBase } from './lib/gateway-base';
import { isMemberAt } from './lib/identity-transport';
import { upsertConnection } from './lib/storage';
import { isIosNativeApp } from './lib/host';
import { splitScreen } from './lib/split-screen';
import { SessionEventsContext } from './lib/session-events';
import { SessionSubscriptionHub } from './lib/subscriptions';
import { type WebLaunch } from './lib/web-launch';
import { paintThemePref } from './lib/theme';
import { getThemePref } from './lib/storage';
import { Button } from '@/components/Button/Button';
import { iconSize } from '@/lib/ui/classes';
import { BrandLogo } from '@/components/BrandLogo/BrandLogo';
import { useBrand, VIS_NAME } from './lib/brand';
import { appIconName } from './lib/view';
import { CommandSurface } from '@/components/CommandSurface/CommandSurface';
import { CommandProvider, CommandScope } from '@/components/CommandSurface/commands';
import { CommandRegistry, useCommands, type CommandHandlers } from './lib/command-registry';
import { SessionActive } from './lib/session-active';
import { UsageBar } from '@/scenes/UsageBar/UsageBar';
import {
  AlertIcon,
  AppIcon,
  ChevronIcon,
  KeyArrowIcon,
  LoadingIcon,
  NewSessionIcon,
  SearchIcon,
  SettingsIcon,
  SidebarIcon,
} from '@/components/Icons/Icons';
import { DropdownMenu, DropdownMenuContent, DropdownMenuItem } from '@/components/DropdownMenu/DropdownMenu';
import { MENU_WIDTH } from '@/lib/ui/menu-sizes';
import { menuPosition, type MenuPosition } from './lib/anchored-menu';
import { GlobalApps } from '@/scenes/GlobalApps/GlobalApps';
import { warmGlobalAppSurface } from '@/scenes/GlobalApps/GlobalAppSurface';
import { LiveVoiceDock } from '@/components/LiveVoiceDock/LiveVoiceDock';
import { isLiveVoiceActive, isLiveVoiceOf, useLiveVoice } from './lib/live-voice-owner';
import { canOpenApp } from './lib/app-view';
import type { LiveView } from './lib/live-view';
import { OpenSharedSpace } from '@/scenes/SessionAttachments/pending-space-share';
import { SessionsScreen } from '@/scenes/Sessions/SessionsScreen';
import { IncompatibleScreen } from '@/scenes/Incompatible/IncompatibleScreen';
import { useVisualViewportShell } from './lib/viewport';
import { isShellChromeVisible, isShellSplit, shellScreen, type ShellScreen } from './lib/shell';
import { useDeskRail } from './lib/fit-rows';
import { sidebarRailClass } from './lib/sidebar';
import { EmptyPane } from '@/components/EmptyPane/EmptyPane';
import { SessionArriving } from '@/components/LoadingSession/LoadingSession';
import { ScopedSettingsScreen, warmScopedSettings } from '@/scenes/Settings/ScopedSettingsScreen';
import { useAddressRecovery, useFleetSync } from './hooks/useAppGateways';
import { useAppNavigation, paneKey, type AppNavigation } from './hooks/useAppNavigation';
import { useAppNotifications } from './hooks/useAppNotifications';

// The launch screen is the session LIST, but the transcript renderer behind it —
// `SessionScreen` with `ChatContent`, react-markdown/remark and Prism plus a
// dozen grammars — sat in the SAME chunk, so every cold start parsed and ran all
// 857 kB before painting a row. Split both heavy screens out and warm them the
// moment the list is up: by the time anything is tapped the module is resolved,
// and `splitScreen` mounts it in the same commit, with no fallback.
//
// Each split screen keeps its own boundary so a miss costs that screen, never the
// app shell. The transcript's fallback has the label of its own loading sheet, so a
// cold open reads as the load it already was; a dialog just arrives a frame later.
const sessionScreen = splitScreen(
  async () => (await import('@/scenes/Session/SessionScreen')).SessionScreen,
  <SessionArriving />,
);
const SessionScreen = sessionScreen.Screen;
const settingsDialog = splitScreen(
  async () => (await import('@/scenes/Settings/SettingsScreen')).SettingsDialog,
  null,
);
const SettingsDialog = settingsDialog.Screen;

function prefetchScreens() {
  sessionScreen.warm();
  settingsDialog.warm();
  warmScopedSettings();
  warmGlobalAppSurface();
}

/**
 * THE PHONE'S LIST IS ONE LAYER, AND THE SESSION PANE COVERS ALL OF IT. The machine
 * strip, the pinned project headers and the set bands carry their own `z-index`, and
 * the pane over the list carries none, so each of them painted over an open session.
 * Reported on a phone: the list's headers stood in the middle of the transcript.
 * `isolate` keeps them inside the list, under the pane that follows it. The class is
 * the same with and without a session on top, so neither way changes the list.
 */
const PHONE_LIST_CLASS = 'isolate h-full';

/**
 * THE PHONE'S LIST WHILE ANOTHER SCREEN FILLS THE SHELL. `display: none` would
 * discard the list's styles, layout and scroll offset, and the way back would
 * rebuild them for every row before its first frame.
 *
 * Under a session the list does not change at all: it keeps its place and its
 * drawing, and the transcript's opaque pane lies over the shell's whole frame above
 * it. Leaving uncovers the list as it was. Moving the list out from under the pane
 * instead made Chromium rebuild every row's compositor layers on the way back, and
 * hiding it any other way costs a pass over every row in WebKit, each way:
 * `content-visibility` drops and rebuilds its rendering, and the inherited
 * `visibility` and `inert` restyle it. `aria-hidden` keeps it from screen readers.
 *
 * The connect and incompatible screens have no background of their own, so behind
 * them the list's contents are skipped instead. An engine without
 * `content-visibility` hides it.
 */
const PARKED_LIST_CLASS =
  'absolute inset-0 -z-10 [content-visibility:hidden] not-supports-[content-visibility:hidden]:invisible';

interface SessionListState {
  screen: ShellScreen;
  isVisible: boolean;
  canSplit: boolean;
  isSplit: boolean;
}

interface SessionListBox {
  className: string;
}

/** The box of the session list: the desk's rail, the phone's page, or parked out of view. */
function sessionListBox({ screen, isVisible, canSplit, isSplit }: SessionListState): SessionListBox {
  if (isVisible && isSplit) return { className: sidebarRailClass(true) };
  if (isVisible) return { className: PHONE_LIST_CLASS };
  if (canSplit) return { className: sidebarRailClass(false) };
  return { className: screen === 'session' ? PHONE_LIST_CLASS : PARKED_LIST_CLASS };
}
const PHONE_PANE_CLASS = 'isolate absolute inset-0 bg-ink';
const DESK_PANE_CLASS = 'h-full min-h-0 min-w-0 flex-1 bg-ink';

const MemoSessionsScreen = memo(SessionsScreen);

/**
 * THE LIST'S OWN UPDATE WAITS FOR THE FRAME THAT SHOWS IT. Leaving a session flips
 * `isVisible` and `openSession`, and the list re-renders every row on them. In the
 * task that uncovers the list, that pass held back its first frame. The rows on screen are
 * already right, so both props follow as a background render that yields to input,
 * and every other render of the shell skips the list while its props stand still.
 */
function SessionsList(props: ComponentProps<typeof SessionsScreen>) {
  const isVisible = useDeferredValue(props.isVisible);
  const openSession = useDeferredValue(props.openSession);
  return <MemoSessionsScreen {...props} isVisible={isVisible} openSession={openSession} />;
}

/** A screen in the background has no way back of its own. */
const ignoreBack = () => {};

interface SessionPaneProps {
  className: string;
  /** Closing now uncovers the phone's list: hold the pane for that list's first frame. */
  isHeld: boolean;
  /** The pane stands under the open one: it keeps its state but takes no input. */
  isBackground?: boolean;
  /** The open session's screen; nothing once no session is open. */
  children: ReactNode;
}

/**
 * THE TRANSCRIPT YOU LEAVE GOES AFTER THE LIST IS BACK ON THE GLASS. Unmounting it
 * tears down thousands of nodes with their effects and subscriptions, and in the
 * task that uncovered the list that work held back the list's first frame. So on a
 * phone, leaving for the list keeps the pane one painted frame longer: moved off to
 * the right, hidden from screen readers, and showing
 * the element it last rendered, so nothing in it renders again. The frame after the
 * list is on screen takes it down. Anything else that closes the pane closes it at
 * once.
 */
function SessionPane({ className, isHeld, isBackground = false, children }: SessionPaneProps) {
  // The screen it last showed, kept the way React keeps a previous prop: the render
  // that closes the pane is the one that still needs it.
  const [held, setHeld] = useState<ReactNode>(null);
  if (children && held !== children) setHeld(children);
  if (!children && held && !isHeld) setHeld(null);
  const isClosing = !children && !!held;
  useEffect(() => {
    if (!isClosing) return;
    let timer = 0;
    const frame = requestAnimationFrame(() => {
      timer = window.setTimeout(() => setHeld(null));
    });
    return () => {
      cancelAnimationFrame(frame);
      window.clearTimeout(timer);
    };
  }, [isClosing]);
  const shown = children || held;
  if (!shown) return null;
  return (
    <div
      className={isClosing ? `${className} translate-x-full` : className}
      aria-hidden={isClosing || isBackground || undefined}
      inert={isBackground || undefined}
    >
      {shown}
    </div>
  );
}

const SpaceConversation = splitScreen(
  async () => (await import('@/scenes/SharedSpaceChat/SharedSpaceChat')).SpaceConversation,
  <p role="status">Loading chat…</p>,
).Screen;

const IdentityHome = splitScreen(
  async () => (await import('@/scenes/IdentityHome/IdentityHome')).IdentityHome,
  <Splash />,
).Screen;

interface AppProps {
  /** Present for the signed-in page. `null` means that its login is lost. */
  identity?: ComponentProps<typeof IdentityHome> | null;
  onInvite?: import('@/scenes/Machines/Machines').ReviewInvitation;
  launch?: WebLaunch | null;
}

export function App(props: AppProps = {}) {
  // A lost login must not mount the paired fleet. Changing the source requires a new root.
  const signedIn = Object.hasOwn(props, 'identity');
  const [initial] = useState(signedIn);
  if (initial !== signedIn) return <output>Session unavailable</output>;
  if (signedIn) {
    return <div className="h-full overflow-y-auto overscroll-contain bg-ink px-(--layout-gutter) py-(--layout-md) text-white">
      {props.identity ? <IdentityHome {...props.identity} /> : <output>Session unavailable</output>}
    </div>;
  }
  return <PairedApp launch={props.launch} onInvite={props.onInvite} />;
}

function PairedApp({ launch = null, onInvite }: AppProps) {
  // Warm the split screens once the shell is up — off the critical path, so the
  // launch frame stays the list and the first tap still opens instantly.
  useEffect(() => {
    if (typeof window.requestIdleCallback === 'function') {
      const handle = window.requestIdleCallback(prefetchScreens, {
        timeout: 2_000,
      });
      return () => window.cancelIdleCallback(handle);
    }
    const timer = window.setTimeout(prefetchScreens, 300);
    return () => window.clearTimeout(timer);
  }, []);

  // The palette is STATIC CSS shipped with the app, so the first frame paints from
  // one stored id — no gateway is asked, and none can repaint this device. That
  // frame is `index.html` + `paintStoredTheme()`; this is only the reconcile with
  // the DURABLE store, which still holds the preference after a webview data
  // reset wiped the localStorage mirror. It repaints nothing when they agree.
  useEffect(() => {
    void getThemePref().then((pref) => {
      paintThemePref(pref);
    });
  }, []);

  // The one hands-free voice of this device, wherever it was started.
  const voice = useLiveVoice();
  const [dictation, setDictation] = useState<Dictation | null>(null);
  // One registry for the life of the shell: screens add the verbs that they can run.
  const [commandRegistry] = useState(() => new CommandRegistry());
  const { gateways, gateway, sessions, settings } = useAppNavigation(launch, dictation);
  const { active, conns, ready } = gateways;
  const { subscriptions } = gateway;
  const { routeApplied, openSearch } = sessions;
  useAddressRecovery(gateways);
  const pairedKey = useAppNotifications(conns);
  useFleetSync(gateways, pairedKey);

  // A dictation may still need its gateway after the user switches machines.
  const hubs = useRef(new Set<SessionSubscriptionHub>());
  useEffect(() => {
    if (subscriptions) hubs.current.add(subscriptions);
    for (const hub of hubs.current) {
      if (hub === subscriptions || hub === dictation?.subscriptions) continue;
      hubs.current.delete(hub);
      hub.dispose();
    }
  }, [subscriptions, dictation]);
  useEffect(() => {
    const activeHubs = hubs.current;
    return () => {
      for (const hub of activeHubs) hub.dispose();
      activeHubs.clear();
    };
  }, []);

  // The visual-viewport pin is owned by <Shell> below. Owning it there (instead of in
  // this component) means a keyboard or rotation frame re-renders only <Shell>'s root,
  // not this whole tree and not the multi-thousand-line session screen. Rotation is
  // coordinated imperatively in lib/viewport.ts without stamping a class on <html>.

  // A media query is a runtime fact, read here so every render asks it once.
  const isDesk = useDeskRail();
  // Cmd/Ctrl+F opens the one search; the open session's hits stand first in it.
  useFindKey(ready && routeApplied && conns.length > 0 && !!active ? openSearch : null);
  if (!ready) return <Splash />;

  return (
    <ReportDictation.Provider value={setDictation}>
    <DictationContext.Provider value={dictation}>
    <CommandProvider registry={commandRegistry}>
      <AppShell {...{ gateways, gateway, settings, sessions, isDesk, voice, dictation, onInvite }} />
    </CommandProvider>
    </DictationContext.Provider>
    </ReportDictation.Provider>
  );
}

interface ShellState extends ReturnType<typeof useAppNavigation> {
  onInvite?: AppProps['onInvite'];
  isDesk: boolean;
  voice: ReturnType<typeof useLiveVoice>;
  dictation: Dictation | null;
}

function shellLayout({ gateways, gateway, sessions, isDesk }: ShellState) {
  const { active, conns, offline } = gateways;
  const { client, subscriptions, sessionConn, compat } = gateway;
  const { openTarget, routeApplied, isSidebarShown, searching } = sessions;
  // A session already open keeps its own screen; the offline gate is about the
  // list, not about the transcript you are reading.
  const spaceOpen = !!sessions.spaceId && sessions.signedIn;
  const blocked = !!offline && !openTarget && !spaceOpen;
  const hasConn = conns.length > 0 && !!active && !blocked;
  const isIncompatible = !!sessionConn && !!compat && !compat.isCompatible;

  const shellView = shellScreen({
    isSessionOpen: !!openTarget || spaceOpen,
    isSessionReady: spaceOpen || (!!client && !!subscriptions),
    isIncompatible: !spaceOpen && isIncompatible,
    hasConn,
  });
  // THE DESK SPLITS THE SHELL: the list is a sidebar and the transcript, or the
  // empty pane that waits for one, fills the rest. The decision is `lib/shell`'s;
  // the width is read here because a media query is a runtime fact. The sidebar
  // can be put away, and then whichever of the two is open takes the whole shell.
  const canSplit = isShellSplit(shellView, isDesk);
  // The search stands in the sidebar, so a hidden sidebar shows while it is open.
  const isSidebarUp = isSidebarShown || searching;
  const isSplit = isShellSplit(shellView, isDesk, isSidebarUp);
  const isChromeVisible = isShellChromeVisible(shellView, isDesk);
  // Keep the list mounted under settings to preserve its scroll position.
  const sessionsMounted = routeApplied && conns.length > 0 && !!active;
  const sessionsVisible = isSplit ||
    (!openTarget && shellView === 'sessions' && (!isDesk || isSidebarUp));
  const isScreenUp = shellView === 'session' && !!openTarget && !!client && !!subscriptions;
  const listBox = sessionListBox({
    screen: shellView,
    isVisible: sessionsVisible,
    canSplit,
    isSplit,
  });
  return { shellView, spaceOpen, blocked, canSplit, isSidebarUp, isChromeVisible, sessionsMounted, sessionsVisible, listBox, isScreenUp };
}

type ShellLayout = ReturnType<typeof shellLayout>;

function sessionNavigation(
  { isSidebarShown, toggleSidebar, previousSession, nextSession, leaveSession, newHere, startNewHere, searching, openSearch }: AppNavigation,
  { openSettings, setSettingsDestination }: ShellState['settings'],
  { isSidebarUp, canSplit, isScreenUp, sessionsMounted, spaceOpen }: ShellLayout,
) {
  // The sidebar toggle and the history arrows belong to the session view. The one exception:
  // with the sidebar put away, the empty pane keeps the toggle that brings it back. There
  // the pencil also starts a new session.
  const isRailUp = canSplit && isSidebarUp;
  const arrows = isScreenUp && (
    <>
      <Button size="icon" variant="ghost" aria-label="Previous session" title="Previous session"
        className="disabled:[&_svg]:opacity-(--disabled-muted-opacity)" disabled={!previousSession} onClick={previousSession?.open}>
        <KeyArrowIcon direction="left" className={iconSize.action} />
      </Button>
      <Button size="icon" variant="ghost" aria-label="Next session" title="Next session"
        className="disabled:[&_svg]:opacity-(--disabled-muted-opacity)" disabled={!nextSession} onClick={nextSession?.open}>
        <KeyArrowIcon direction="right" className={iconSize.action} />
      </Button>
    </>
  );
  const sidebarLabel = isSidebarShown ? 'Hide the session list' : 'Show the session list';
  const sidebarToggle = (
    <Button variant="sidebar" className="w-auto! mouse:w-auto!" aria-label={sidebarLabel}
      title={sidebarLabel} aria-expanded={isSidebarShown} onClick={toggleSidebar} />
  );
  const navigation = isRailUp ? (
    (isScreenUp || spaceOpen) && <div className="edge-start flex shrink-0 items-center icon-row">{sidebarToggle}{arrows}</div>
  ) : (
    <div data-window-top data-tauri-drag-region className="edge-start flex shrink-0 items-center icon-row window-top:pl-(--layout-sheet)">
      {canSplit ? (
        sidebarToggle
      ) : (
        <Button size="icon" variant="ghost" aria-label="Back to sessions" onClick={leaveSession}>
          <SidebarIcon className={iconSize.action} aria-hidden />
        </Button>
      )}
      {arrows}
      {canSplit && !spaceOpen && (
        <Button size="icon" variant="ghost" aria-label="New session" aria-busy={newHere.isBusy || undefined}
          title={newHere.error ?? 'New session in this project'}
          className="disabled:[&_svg]:opacity-(--disabled-muted-opacity)" disabled={!isScreenUp || newHere.isBusy} onClick={() => void startNewHere()}>
          {newHere.isBusy ? (
            <LoadingIcon className="size-(--icon-action)" />
          ) : newHere.error ? (
            <AlertIcon className="size-(--icon-action) text-err-ink" />
          ) : (
            <NewSessionIcon className="size-(--icon-action)" />
          )}
        </Button>
      )}
    </div>
  );
  const railTop = isRailUp && (
    <div className="shrink-0 bg-panel-2 inert:invisible" inert={searching} aria-hidden={searching || undefined}>
      <div data-window-band data-window-top data-tauri-drag-region className="flex h-[var(--rail-band)] items-center gap-(--layout-gap) border-b border-edge edge-start edge-end window-top:pl-(--layout-sheet)">
        <AppName onSettings={openSettings} onMachines={() => setSettingsDestination({ machines: true })} />
        <Button
          size="icon"
          variant="ghost"
          type="button"
          className="ml-auto"
          aria-label="Search sessions"
          aria-keyshortcuts="/"
          title="Search sessions"
          disabled={!sessionsMounted || !openSearch}
          onClick={openSearch ?? undefined}
        >
          <SearchIcon className="size-(--icon-action)" />
        </Button>
      </div>
    </div>
  );
  return { navigation, railTop };
}

function sessionPanes(
  { sessions, gateways, dictation }: ShellState,
  { canSplit, isScreenUp }: ShellLayout,
) {
  const { openTarget, parentSid, openKey, lastPaneKey } = sessions;
  const { conns } = gateways;
  // The pane under the open one: its parent, or until that is known, the session that opened it.
  const underSid = !canSplit && isScreenUp && parentSid !== openTarget?.sid ? parentSid : null;
  const panes: { key: string; target: typeof openTarget; isTop: boolean }[] = [];
  if (underSid && openTarget)
    panes.push({ key: paneKey(openTarget.conn, underSid), target: { conn: openTarget.conn, sid: underSid }, isTop: false });
  const topKey = isScreenUp ? openKey : lastPaneKey;
  if (topKey) panes.push({ key: topKey, target: isScreenUp ? openTarget : null, isTop: true });
  const dictationConn = dictation && conns.find((conn) => normalizeBase(conn.url) === dictation.client.base);
  const dictationKey = dictation && dictationConn && paneKey(dictationConn, dictation.sid);
  const docked = dictationKey && (!isScreenUp || dictationKey !== openKey);
  let hiddenKey: string | undefined;
  if (docked && dictation && dictationConn) {
    // Preserve the keyed composer, including pending microphone permission and ASR.
    const existing = panes.find((pane) => pane.key === dictationKey);
    if (!existing?.target) {
      hiddenKey = dictationKey;
      if (existing) panes.splice(panes.indexOf(existing), 1);
      panes.unshift({ key: dictationKey, target: { conn: dictationConn, sid: dictation.sid }, isTop: false });
    }
  }
  return { panes, dictationKey, docked, dictationConn, hiddenKey };
}

type PaneStack = ReturnType<typeof sessionPanes>;

function SessionDocks({
  state: { gateways, sessions, voice, dictation },
  shellView,
  stack: { docked, dictationConn },
}: { state: ShellState; shellView: ShellScreen; stack: PaneStack }) {
  const { conns } = gateways;
  const { openTarget, openGatewaySession } = sessions;
  // Voice that runs in a session that is not on screen keeps a way back and a way out.
  const voiceConn = voice && conns.find((conn) => normalizeBase(conn.url) === voice.base);
  const isVoiceDocked =
    isLiveVoiceActive(voice) &&
    !(shellView === 'session' && openTarget && isLiveVoiceOf(voice, normalizeBase(openTarget.conn.url), openTarget.sid));
  return (
    <>
      {docked && dictation && dictationConn && (
        <section aria-label="Dictation in another session" className="flex shrink-0 items-center gap-(--layout-gap) border-b border-field-edge px-(--layout-md) py-(--layout-compact) face-app type-detail">
          <p role="status" className="min-w-0 flex-1 truncate">{dictation.phase} · {dictation.title}</p>
          <Button variant="outline" size="inline" onClick={() => openGatewaySession(dictationConn, dictation.sid)}>
            Open session
          </Button>
          {dictation.phase === 'Recording audio' && (
            <Button variant="outline" size="inline" onClick={dictation.finish}>Stop recording</Button>
          )}
          {dictation.phase === 'Dictating' && (
            <Button variant="outline" size="inline" onClick={dictation.finish}>Finish dictation</Button>
          )}
        </section>
      )}
      {isVoiceDocked && voice && (
        <LiveVoiceDock
          voice={voice}
          onOpen={voiceConn ? () => openGatewaySession(voiceConn, voice.sid) : null}
        />
      )}
    </>
  );
}

function SessionRail({
  state: { gateways, gateway, sessions, settings },
  layout: { sessionsVisible, listBox },
  railTop,
}: { state: ShellState; layout: ShellLayout; railTop: ReactNode }) {
  const { conns, primary, handleUnreachable } = gateways;
  const { subscriptions } = gateway;
  const { openSettings } = settings;
  const {
    query, setQuery, openSharedTarget, openTarget, pendingShare, discardShare,
    searching, openSearch, closeSearch,
  } = sessions;
  return (
    <div
      className={railTop ? `${listBox.className} flex flex-col rail-header-layout` : listBox.className}
      aria-hidden={!sessionsVisible || undefined}
      inert={!sessionsVisible}
    >
      {railTop}
      <div className={railTop ? 'relative min-h-0 flex-1' : 'contents'}>
      <SessionsList
        conns={conns}
        primary={primary}
        machineActions={<SessionActions onAppSettings={openSettings} />}
        isVisible={sessionsVisible}
        query={query}
        onQuery={setQuery}
        subscriptions={subscriptions}
        onUnreachable={handleUnreachable}
        onOpen={openSharedTarget}
        // WHICH ROW THE TRANSCRIPT BELONGS TO. On a desk the list stands beside
        // the session it opened, so that row wears the open session's mark.
        openSession={openTarget}
        sharedSpaces={!sessions.checkingSpace && Array.isArray(sessions.sharedSpaces) ? sessions.sharedSpaces : undefined}
        spaceId={sessions.spaceId}
        onOpenSpace={sessions.openSpace}
        // A parked share turns this list into the chooser it already is:
        // the row the human taps IS the destination.
        share={pendingShare}
        onDiscardShare={discardShare}
        // The search row at the top of the list opens the same dialog as the app bar.
        onSearch={searching ? null : openSearch}
        isSearchOpen={searching}
        onCloseSearch={closeSearch}
      />
      </div>
    </div>
  );
}

function SessionStack({
  state: { gateway, sessions, settings, dictation },
  layout: { shellView, canSplit },
  stack: { panes, dictationKey, hiddenKey },
  navigation,
}: { state: ShellState; layout: ShellLayout; stack: PaneStack; navigation: ReactNode }) {
  const { client, subscriptions } = gateway;
  const { openProviderSettings } = settings;
  const {
    searchLanding, freshKeys, leaveSession, openGatewaySession, reportParent, returnToSession,
  } = sessions;
  return (
    <>
      {panes.map((entry) => {
        const owner = entry.key === dictationKey ? dictation : null;
        const paneClient = owner?.client ?? client;
        const paneEvents = owner?.subscriptions ?? subscriptions;
        return (
          <SessionPane
            key={entry.key}
            className={entry.key === hiddenKey ? 'hidden' : canSplit ? DESK_PANE_CLASS : PHONE_PANE_CLASS}
            isHeld={entry.isTop && !canSplit && shellView === 'sessions'}
            isBackground={!entry.isTop}
          >
            {entry.target && paneClient && paneEvents && (
              <SessionActive.Provider value={entry.isTop}>
                <CommandScope isOn={entry.isTop}>
                  <SessionEventsContext.Provider value={paneEvents}>
                    <SessionScreen
                      client={paneClient}
                      subscriptions={paneEvents}
                      sid={entry.target.sid}
                      navigation={navigation}
                      searchTarget={entry.isTop && searchLanding?.pane === entry.key ? searchLanding.hit : undefined}
                      fresh={freshKeys.has(entry.key)}
                      talk={entry.isTop ? entry.target.talk : undefined}
                      onBack={entry.isTop ? leaveSession : ignoreBack}
                      onOpenSession={(sid, fresh) =>
                        void openGatewaySession(entry.target!.conn, sid, fresh, undefined, entry.target!.sid)
                      }
                      onParent={reportParent}
                      onOpenParent={(sid) => returnToSession(entry.target!.conn, sid)}
                      onManageProviders={openProviderSettings}
                    />
                  </SessionEventsContext.Provider>
                </CommandScope>
              </SessionActive.Provider>
            )}
          </SessionPane>
        );
      })}
    </>
  );
}

function SpacePane({ sessions, navigation, canSplit }: { sessions: AppNavigation; navigation: React.ReactNode; canSplit: boolean }) {
  const { sharedSpaces, spaceId, refreshSpaces } = sessions;
  const space = Array.isArray(sharedSpaces) && sharedSpaces.find(item => item.id === spaceId);
  return <div className={`flex flex-col ${canSplit ? DESK_PANE_CLASS : PHONE_PANE_CLASS}`}>
    <div data-window-band className="flex h-[var(--rail-band)] shrink-0 items-center">{navigation}</div>
    <div className="flex min-h-0 flex-1 flex-col overflow-y-auto edge-start edge-end pb-(--layout-safe-bottom-plus-md)">
      {sessions.through !== undefined && <p role="status">File shared.</p>}
      {space ? <SpaceConversation shortcuts={sessions.shortcuts} key={space.id} space={space} through={sessions.through} checking={sessions.checkingSpace} retryAccess={refreshSpaces} generation={sessions.spaceGeneration} /> : sharedSpaces === 'failed' ? (
        <Button variant="outline" onClick={refreshSpaces}>Retry loading Shared Spaces</Button>
      ) : <p role="status">{sharedSpaces ? 'This Space is no longer available.' : 'Loading chat…'}</p>}
    </div>
  </div>;
}

function SessionWorkspace({ state, layout, stack }: { state: ShellState; layout: ShellLayout; stack: PaneStack }) {
  const { gateway, sessions, settings } = state;
  const { sessionConn, compat } = gateway;
  const { shellView, canSplit, sessionsMounted } = layout;
  const { navigation, railTop } = sessionNavigation(sessions, settings, layout);
  return (
    <main
      className={`h-full min-h-0 min-w-0 w-full flex-1 overflow-x-hidden overscroll-contain ${canSplit ? 'flex' : ''} ${shellView === 'session' ? 'overflow-hidden' : 'overflow-y-auto'}`}
    >
      {/* THE DESK'S SIDEBAR. On a phone the list is a screen the transcript replaces;
          on a desk it has one fixed width of 26rem, so the list
          is up in BOTH shell states and the same mounted component simply changes
          width — its scroll, scope and folds are the reader's frame either way. */}
      {sessionsMounted && <SessionRail state={state} layout={layout} railTop={railTop} />}
      {shellView === 'incompatible' && sessionConn && compat && (
        <IncompatibleScreen compat={compat} conn={sessionConn} />
      )}
      {/* The list's toggle stands on the pane's leading edge — in the empty pane's
          band, then in the session header's — never in the app bar beside the mark. */}
      {canSplit && shellView === 'sessions' && (
        <EmptyPane navigation={navigation} />
      )}
      {layout.spaceOpen && shellView === 'session' && <SpacePane sessions={sessions} navigation={navigation} canSplit={canSplit} />}
      <OpenSharedSpace.Provider value={(space, through) => {
        sessions.openSpace(space.id, through);
        void sessions.refreshSpaces();
      }}>
        <SessionStack {...{ state, layout, stack, navigation }} />
      </OpenSharedSpace.Provider>
    </main>
  );
}

function useFirstPairing({ gateways: { active, conns }, sessions: { openTarget } }: ShellState) {
  // A member signs in with their identity, not a machine token.
  const address = !openTarget && active && !active.token && conns.length === 1 && !isMemberAt(normalizeBase(active.url))
    ? active.url
    : undefined;
  const [refused, setRefused] = useState<string>();
  useEffect(() => {
    if (!address || address !== window.location.origin) return;
    return onGatewayUnauthorized(base => {
      if (base === address) setRefused(address);
    });
  }, [address]);
  return refused === address ? refused : undefined;
}

function SettingsOverlay({
  state,
  layout: { shellView, blocked },
}: { state: ShellState; layout: ShellLayout }) {
  const { gateways, settings, sessions } = state;
  const {
    active, conns, primary, addConnection, selectMachineAddress,
    launchNotice, setLaunchNotice, setOffline, refresh,
  } = gateways;
  const { settingsDestination, setSettingsDestination } = settings;
  const { openTarget } = sessions;
  const firstPairing = useFirstPairing(state);
  if (!firstPairing && !settingsDestination && shellView !== 'settings' && !launchNotice) return null;
  return (
    <SettingsDialog
      gateways={conns}
      startOnMachines={shellView === 'settings' || !!launchNotice || settingsDestination?.machines}
      startOnBrowser={settingsDestination?.browser}
      startOnPlugins={settingsDestination?.plugins}
      pluginSession={settings.plugins.session}
      notice={launchNotice}
      onDismissNotice={() => setLaunchNotice(null)}
      recovery={blocked ? { url: active?.url, onRecovered: () => setOffline(null) } : undefined}
      primaryUrl={primary?.url}
      providerMachineUrl={settingsDestination?.providerMachineUrl}
      providerId={settingsDestination?.providerId}
      machineUrl={settingsDestination?.machineUrl ?? firstPairing}
      contextSession={openTarget ? { url: openTarget.conn.url, sid: openTarget.sid } : undefined}
      onInvite={state.onInvite}
      onAddMachine={addConnection}
      onRemoveMachine={gateways.removeMachine}
      onRename={async (conn, label) => {
        const updated = { ...conn, label };
        await upsertConnection(updated);
        await refresh();
      }}
      onSelectAddress={selectMachineAddress}
      onClose={firstPairing || shellView === 'settings' ? undefined : () => {
        setLaunchNotice(null);
        setSettingsDestination(null);
      }}
    />
  );
}

function AppShell(state: ShellState) {
  const { gateway, settings, sessions } = state;
  const {
    client, sessionConn, subscriptions, visibleSid, globalAppId, globalApps, listedApps,
    openGlobalApp, closeGlobalApp,
  } = gateway;
  const {
    openSettings, openBrowserSettings, openMachineSettings, openScopedSettings, setSettingsDestination,
    scopedSettings, setScopedSettings,
  } = settings;
  const { openSearch, toggleSidebar } = sessions;
  const layout = shellLayout(state);
  const { isChromeVisible, sessionsMounted, canSplit, shellView } = layout;
  const stack = sessionPanes(state, layout);
  return (
    <OpenMachineSettings.Provider value={openMachineSettings}>
      <OpenScopedSettings.Provider value={openScopedSettings}>
        {/* The shell's own verbs for the C-x keys and the command palette. */}
        <ShellCommands
          handlers={{
            'show-sessions': sessionsMounted && openSearch,
            'switch-project': canSplit && toggleSidebar,
            settings: openSettings,
          }}
        />
        <CommandSurface />
        <Shell>
          {isChromeVisible && (
            <Header
              // There is nothing to search until a session list stands behind the dialog.
              onSearch={sessionsMounted ? openSearch : null}
              globalApps={{ apps: listedApps, openId: globalAppId, onOpen: openGlobalApp }}
            />
          )}
          <SessionDocks state={state} shellView={shellView} stack={stack} />
          <OpenBrowserSettings.Provider value={openBrowserSettings}>
            <PluginNavigation.Provider value={settings.plugins}>
              <SessionWorkspace {...{ state, layout, stack }} />
            </PluginNavigation.Provider>
          </OpenBrowserSettings.Provider>
          {(canSplit || shellView === 'sessions') && client && !client.isMember && sessionConn && (
            <UsageBar
              compact={!canSplit}
              key={JSON.stringify([client.base, visibleSid])}
              client={client}
              sessionId={visibleSid}
              onManage={(providerId) => setSettingsDestination({ providerMachineUrl: sessionConn.url, providerId })}
            />
          )}
          <SettingsOverlay state={state} layout={layout} />
          {client && (
            <GlobalApps
              client={client}
              hub={subscriptions}
              apps={globalApps}
              openId={globalAppId}
              onClose={closeGlobalApp}
            />
          )}
          {scopedSettings && (
            <ScopedSettingsScreen
              client={scopedSettings.client}
              target={scopedSettings.target}
              onClose={() => setScopedSettings(null)}
            />
          )}
        </Shell>
      </OpenScopedSettings.Provider>
    </OpenMachineSettings.Provider>
  );
}

interface ShellCommandsProps {
  handlers: CommandHandlers;
}

/** Registers the shell's verbs inside the provider that the shell itself renders. */
function ShellCommands({ handlers }: ShellCommandsProps) {
  useCommands(handlers);
  return null;
}

interface HeaderProps {
  /** Open the search dialog. `null` while there is no session list to search. */
  onSearch: (() => void) | null;
  /** The listed global apps: one icon button each, which opens that app. */
  globalApps?: { apps: readonly LiveView[]; openId: string | null; onOpen: (view: LiveView) => void };
}

function AppName({ onSettings, onMachines }: {
  onSettings: () => void;
  onMachines: () => void;
}) {
  const name = useBrand().name ?? VIS_NAME;
  const [menu, setMenu] = useState<MenuPosition | null>(null);
  const trigger = useRef<HTMLButtonElement>(null);
  const openMenu = () => {
    if (trigger.current) setMenu(menuPosition(trigger.current.getBoundingClientRect(), MENU_WIDTH));
  };
  return (
    <div data-app-name className="flex min-w-0 items-center">
      <Button variant="plain"
        ref={trigger}
        type="button"
        aria-label={`${name} menu`}
        aria-haspopup="dialog"
        aria-expanded={menu !== null}
        onClick={openMenu}
        className="flex min-w-0 items-center gap-(--layout-compact) type-navigation-heading emphasis-heading text-white outline-none focus-visible:ring-(length:--focus-thin-width) focus-visible:ring-accent-edge"
      >
        <span className="truncate">{name}</span>
        <ChevronIcon open className="size-(--icon-row) shrink-0 text-dialog-hint" />
      </Button>
      {menu && (
        <DropdownMenu open onOpenChange={() => setMenu(null)}>
          <DropdownMenuContent label={`${name} menu`} at={menu}>
            <DropdownMenuItem
              title="Preferences"
              icon={<SettingsIcon className="size-(--icon-row)" />}
              onSelect={() => {
                setMenu(null);
                onSettings();
              }}
            />
            <DropdownMenuItem
              title="Machines"
              onSelect={() => {
                setMenu(null);
                onMachines();
              }}
            />
          </DropdownMenuContent>
        </DropdownMenu>
      )}
    </div>
  );
}

function SessionActions({ onAppSettings }: { onAppSettings: () => void }) {
  return (
    <>
      <Button
        size="icon"
        variant="ghost"
        type="button"
        aria-label="Open preferences"
        title="Preferences"
        onClick={onAppSettings}
      >
        <SettingsIcon className="size-(--icon-action)" />
      </Button>
    </>
  );
}

export function Header({ onSearch, globalApps }: HeaderProps) {
  // `/` opens the search from anywhere on the shell except a field, where it is a
  // character someone is typing. From a field, C-x s s opens it, as in the TUI
  // (`CommandSurface`). A chord with a modifier is never this key. Another dialog
  // keeps the keyboard while it holds focus, and a key something inside already
  // handled stays its own. The search dialog it opens owns Escape.
  useEffect(() => {
    if (!onSearch) return;
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== '/' || event.metaKey || event.altKey || event.ctrlKey || event.defaultPrevented) return;
      const at = document.activeElement as HTMLElement | null;
      if (at?.closest(DIALOG_SELECTOR)) return;
      const isField =
        !!at &&
        (at.isContentEditable ||
          at.tagName === 'INPUT' ||
          at.tagName === 'TEXTAREA' ||
          at.tagName === 'SELECT');
      if (isField) return;
      event.preventDefault();
      onSearch();
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [onSearch]);
  // Reserve the iPhone island inside the header background so every action sits
  // below it. iPad has no island; browsers keep their visible status-bar inset.
  const nativeIos = isIosNativeApp();
  const brand = useBrand();
  const name = brand.name ?? VIS_NAME;
  const mark = (brand.logo || brand.name) && (
    <>
      {brand.logo && <BrandLogo className="h-8 w-auto max-w-32 object-contain" />}
      {brand.name && (
        <span className="truncate face-app type-head emphasis-brand spacing-brand text-white">
          {brand.name}
        </span>
      )}
    </>
  );
  const inset = `shrink-0 pt-(--layout-safe-top) ${nativeIos ? 'sm:pt-0' : ''}`;
  if (!mark && !globalApps?.apps.length && !brand.links?.length) {
    return <div aria-hidden="true" className={inset} />;
  }
  return (
    // On the macOS desktop the bar is also the title bar: its empty parts drag the window.
    <header
      data-app-header
      data-tauri-drag-region
      className={`relative z-30 border-b border-edge-strong bg-panel-2 ${inset}`}
    >
      <div
        data-tauri-drag-region
        className="edge-start edge-end flex w-full items-center gap-(--layout-md) titlebar:pl-(--layout-hero)"
      >
        {/* `data-wordmark` places the memory overlay's dot just after the wordmark. */}
        {mark && (brand.href ? (
          <a
            href={brand.href}
            target="_blank"
            rel="noopener noreferrer"
            className="flex h-12 min-w-0 items-center gap-(--layout-control)"
            aria-label={name}
            data-wordmark
          >
            {mark}
          </a>
        ) : (
          <div
            className="flex h-12 min-w-0 items-center gap-(--layout-control) titlebar:*:pointer-events-none"
            aria-label={name}
            data-wordmark
            data-tauri-drag-region
          >
            {mark}
          </div>
        ))}
        {/* Global destinations share the same labelled icon controls. An icon control has no
            empty face, so the last glyph ends on the bar's inset as the mark starts on it. */}
        <div data-tauri-drag-region className="ml-auto flex h-12 items-center icon-row">
          {/* The icon links of a white label. A phone has no room for them beside the mark. */}
          {brand.links && brand.links.length > 0 && (
            <div className="hidden items-center icon-row sm:flex">
              {brand.links.map((link) => (
                <Button key={`${link.label} ${link.href}`} asChild variant="external-link">
                  <a href={link.href} target="_blank" rel="noopener noreferrer" aria-label={link.label} title={link.label}>
                    <AppIcon name={appIconName(link.icon)} className="size-(--icon-action)" />
                  </a>
                </Button>
              ))}
            </div>
          )}
          {/* Each global app has its own icon here, so it opens with one tap. */}
          {globalApps?.apps.map((view) => (
            <Button
              size="icon"
              key={view.id}
              type="button"
              aria-label={`Open ${view.title}`}
              title={view.title}
              variant={globalApps.openId === view.id ? 'default' : 'ghost'}
              aria-haspopup="dialog"
              aria-expanded={globalApps.openId === view.id}
              disabled={!canOpenApp(view)}
              onClick={() => globalApps.onOpen(view)}
            >
              <AppIcon name={view.icon} className="size-(--icon-action)" />
            </Button>
          ))}
        </div>
      </div>
    </header>
  );
}

function Splash() {
  const name = useBrand().name ?? VIS_NAME;
  return (
    <div className="flex h-full items-center justify-center bg-ink" aria-label={`Loading ${name}`}>
      <BrandLogo alt={name} className="h-16 w-auto animate-pulse motion-reduce:animate-none object-contain" />
    </div>
  );
}

interface ShellProps {
  children: ReactNode;
}

export function Shell({ children }: ShellProps) {
  // Keep the shell in the page's layout layer: absolute positioning avoids the
  // lagging fixed WebKit layer during rotation. The viewport hook mutates only
  // this root's geometry synchronously, without a React render between focus
  // and the composer moving above the keyboard.
  const shellRef = useRef<HTMLDivElement>(null);
  useVisualViewportShell(shellRef);
  return (
    <div
      ref={shellRef}
      data-viewport-shell
      className="isolate absolute inset-0 flex h-full min-h-0 flex-col overflow-hidden bg-ink type-copy"
    >
      {children}
    </div>
  );
}
