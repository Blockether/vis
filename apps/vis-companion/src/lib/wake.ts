import { App } from '@capacitor/app';

/**
 * Coalesce native resume, DOM visibility/pageshow and network recovery into one app-wide
 * wake event. A clock check also detects a pause without a lifecycle signal.
 */

/** Time the app was inactive or could not run JavaScript. */
export type WakeInfo = { awayMs: number; foregroundGapMs?: number };

type WakeListener = (info: WakeInfo) => void;
type AwayListener = () => void;

/**
 * The platforms fire several wake signals together. The first one wakes the app, and the
 * others of this time do not wake it again. It is also the longest wait for a page that is
 * not ready yet (`isReady`).
 */
const BURST_MS = 250;
const CLOCK_CHECK_MS = 5_000;
// Allow for normal timer delays, but do not wait for the SSE stall timeout.
const FOREGROUND_GAP_MS = 15_000;

const listeners = new Set<WakeListener>();
const awayListeners = new Set<AwayListener>();
let installed = false;
let uninstallNative: (() => void) | null = null;
let timer: ReturnType<typeof setTimeout> | null = null;
// The end of the burst that already woke the app.
let quietUntil = 0;
let clockCheck: ReturnType<typeof setInterval> | null = null;
let lastClockCheckAt = 0;
let foregroundGapMs = 0;
// When the app went away, so a wake can say for how long. Null means "never
// left" — a network `online` burst or a bfcache-less reload is a wake with no
// absence behind it, and reporting 0 keeps those from being mistaken for one.
let sleptAt: number | null = null;

// Report a gap only when we did not get an away signal. Check from both the
// timer and normal wake events so their order after a freeze does not matter.
function checkClock(now: number): void {
  const gap = now - lastClockCheckAt;
  lastClockCheckAt = now;
  if (sleptAt === null && gap >= FOREGROUND_GAP_MS) foregroundGapMs = gap;
}

/**
 * Check for a foreground freeze now. The interval calls this, and so does the first
 * stream read after a freeze, which can run before the overdue interval.
 */
export function checkForegroundClock(): void {
  if (!installed) return;
  const now = Date.now();
  if (document.visibilityState === 'hidden') {
    lastClockCheckAt = now;
    return;
  }
  checkClock(now);
  if (foregroundGapMs > 0) schedule();
}

/** The page is on the screen and the device has a network, so a request can work now. */
function isReady(): boolean {
  return document.visibilityState !== 'hidden' && navigator.onLine !== false;
}

function emit(): void {
  timer = null;
  const now = Date.now();
  // After a wake that did not wait for a late network, the network signal wakes again.
  quietUntil = isReady() ? now + BURST_MS : 0;
  checkClock(now);
  const info: WakeInfo = sleptAt === null && foregroundGapMs > 0
    ? { awayMs: foregroundGapMs, foregroundGapMs }
    : { awayMs: sleptAt === null ? 0 : Math.max(0, now - sleptAt) };
  foregroundGapMs = 0;
  sleptAt = null;
  for (const listener of [...listeners]) {
    try {
      listener(info);
    } catch {
      // One bad subscriber must never starve the others.
    }
  }
}

// Stamp and announce the FIRST away signal only: iOS fires visibilitychange,
// pagehide and native pause together. Subscribers must retire live transports
// before WebKit freezes them, while a duplicate signal has nothing left to do.
function markAway(): void {
  if (sleptAt !== null) return;
  if (timer !== null) clearTimeout(timer);
  timer = null;
  quietUntil = 0;
  foregroundGapMs = 0;
  sleptAt = Date.now();
  for (const listener of [...awayListeners]) {
    try {
      listener();
    } catch {
      // One bad subscriber must never starve the others.
    }
  }
}

// `force` is for the NATIVE resume signals. A Capacitor iOS webview reports
// `document.visibilityState === 'hidden'` for a while AFTER the app is already
// foreground — sometimes until the user touches the screen — so gating the
// native signal on it threw away the one wake event the platform guarantees,
// and the app reconnected only when a tap/focus finally flipped the DOM. DOM
// signals keep the guard: `online`/`pageshow` do fire in the background.
//
// The first signal can come before the page is visible or the network is up. The wake then
// waits for the signal that says so, but not longer than one burst: both facts can stay wrong.
function schedule(force = false): void {
  if (!force && document.visibilityState === 'hidden') return;
  const ready = isReady();
  if (timer === null ? Date.now() < quietUntil : !ready) return;
  if (timer !== null) clearTimeout(timer);
  // Not in this call: a stream read can bring the signal, and a wake replaces that stream.
  timer = setTimeout(emit, ready ? 0 : BURST_MS);
}

// Listeners are wired to these, never to `schedule` itself: a DOM handler is
// called with an Event, which would read as a truthy `force`.
function scheduleFromDom(): void {
  schedule();
}

function scheduleFromNative(): void {
  schedule(true);
}

// The first `pageshow` of a document is its load, not a return: the screens that
// just mounted read everything already. Only a page that went away comes back.
function onPageShow(event: Event): void {
  if (sleptAt !== null || (event as PageTransitionEvent).persisted) scheduleFromDom();
}

function onVisibility(): void {
  if (document.visibilityState === 'visible') {
    // Focus while already foreground is not a resume. A late DOM-visible signal
    // after native resume must not restart streams and reload the session either.
    if (sleptAt !== null) scheduleFromDom();
  } else markAway();
}

function install(): void {
  if (installed || typeof window === 'undefined') return;
  installed = true;
  // A tab can load in the background without receiving a visibility change.
  if (document.visibilityState === 'hidden') sleptAt ??= Date.now();
  document.addEventListener('visibilitychange', onVisibility);
  window.addEventListener('pageshow', onPageShow);
  window.addEventListener('pagehide', markAway);
  window.addEventListener('focus', onVisibility);
  window.addEventListener('online', scheduleFromDom);
  lastClockCheckAt = Date.now();
  clockCheck = setInterval(checkForegroundClock, CLOCK_CHECK_MS);

  // Native resume also works when DOM visibility is stale.
  // No-op on the web build, where the plugin is a stub.
  try {
    const pending: Array<{ remove: () => void }> = [];
    let removed = false;
    const track = (sub: { remove: () => void }) => {
      if (removed) sub.remove();
      else pending.push(sub);
    };
    void App.addListener('resume', scheduleFromNative)
      .then(track)
      .catch(() => {});
    void App.addListener('pause', markAway)
      .then(track)
      .catch(() => {});
    void App.addListener('appStateChange', ({ isActive }) => {
      if (isActive) scheduleFromNative();
      else markAway();
    })
      .then(track)
      .catch(() => {});
    uninstallNative = () => {
      removed = true;
      for (const sub of pending.splice(0)) sub.remove();
    };
  } catch {
    uninstallNative = null;
  }
}

function uninstall(): void {
  if (!installed) return;
  installed = false;
  document.removeEventListener('visibilitychange', onVisibility);
  window.removeEventListener('pageshow', onPageShow);
  window.removeEventListener('pagehide', markAway);
  window.removeEventListener('focus', onVisibility);
  window.removeEventListener('online', scheduleFromDom);
  uninstallNative?.();
  uninstallNative = null;
  if (clockCheck !== null) clearInterval(clockCheck);
  clockCheck = null;
  quietUntil = 0;
  foregroundGapMs = 0;
  if (timer !== null) {
    clearTimeout(timer);
    timer = null;
  }
}

/**
 * Run `listener` whenever the app wakes. Returns the unsubscribe; the shared
 * platform listeners exist only while someone is subscribed.
 */
export function onWake(listener: WakeListener): () => void {
  listeners.add(listener);
  install();
  return () => {
    listeners.delete(listener);
    if (listeners.size === 0 && awayListeners.size === 0) uninstall();
  };
}

/**
 * Run a wake CHORE — a sweep whose answer cannot change in seconds — at most
 * once every `minGapMs`.
 *
 * Every resume is a wake, and a phone produces them in handfuls: a glance at a
 * notification, switching apps, the lock screen. Each one re-entered the full
 * push and address sweeps, so a minute of ordinary phone use re-asked every
 * paired machine everything it had just answered, and the live streams reopened
 * behind that traffic. The gap starts at subscription, because these callers run
 * their chore once on mount already.
 */
export function onWakeThrottled(minGapMs: number, listener: WakeListener): () => void {
  let lastRunAt = Date.now();
  return onWake((info) => {
    const now = Date.now();
    if (now - lastRunAt < minGapMs) return;
    lastRunAt = now;
    listener(info);
  });
}

/**
 * Run `listener` synchronously on the first signal that the app is leaving the
 * foreground. This is the last safe moment to retire WebKit network streams.
 */
export function onAway(listener: AwayListener, includeCurrent = false): () => void {
  awayListeners.add(listener);
  install();
  if (includeCurrent && sleptAt !== null) listener();
  return () => {
    awayListeners.delete(listener);
    if (listeners.size === 0 && awayListeners.size === 0) uninstall();
  };
}
