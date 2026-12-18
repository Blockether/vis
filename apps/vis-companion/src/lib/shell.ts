export type ShellScreen = 'settings' | 'incompatible' | 'session' | 'sessions';

export interface ShellState {
  /** A session is open — `openTarget` is set. */
  isSessionOpen: boolean;
  /** Its transport exists (gateway client + subscription hub). */
  isSessionReady: boolean;
  /** The gateway for this screen speaks a protocol this build cannot use. */
  isIncompatible: boolean;
  /** At least one saved machine, one of them active, and no offline gate. */
  hasConn: boolean;
}

// A notification can open a session before the saved machines finish loading.
export function shellScreen(state: ShellState): ShellScreen {
  if (state.isSessionOpen && state.isIncompatible) return 'incompatible';
  if (state.isSessionOpen && state.isSessionReady) return 'session';
  if (!state.hasConn) return 'settings';
  if (state.isIncompatible) return 'incompatible';
  return 'sessions';
}

/**
 * THE DESK IS A SPLIT: the list stands in a sidebar beside the transcript, the
 * ChatGPT shape, so both of those screens are up at once and neither owns the
 * whole shell. Every other screen fills it alone, on a desk as on a phone. The
 * sidebar can be put away (`isSidebarShown`): then the desk hands whichever of the
 * two is open the whole shell, and the bar keeps the way to bring it back.
 */
export function isShellSplit(
  screen: ShellScreen,
  isDesk: boolean,
  isSidebarShown = true,
): boolean {
  return isDesk && isSidebarShown && (screen === 'session' || screen === 'sessions');
}

/**
 * The shell owns the header and the tab bar for every screen except a phone's
 * session: that one brings its own header, back control and safe-area padding.
 * A desk keeps the bar over every screen — it holds the sidebar toggle, and with
 * the list beside or behind the transcript the session's own header is the
 * transcript's, not the app's.
 */
export function isShellChromeVisible(screen: ShellScreen, isDesk = false): boolean {
  return isDesk || screen !== 'session';
}
