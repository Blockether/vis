// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

const native = vi.hoisted(() => new Map<string, (info?: { isActive: boolean }) => void>());
vi.mock('@capacitor/app', () => ({
  App: {
    addListener: async (name: string, listener: (info?: { isActive: boolean }) => void) => {
      native.set(name, listener);
      return { remove: () => native.delete(name) };
    },
  },
}));

let visibility: DocumentVisibilityState;
let isOnline: boolean;
const stops: Array<() => void> = [];
beforeEach(() => {
  vi.resetModules();
  vi.useFakeTimers();
  vi.setSystemTime(new Date('2026-09-08T12:00:00Z'));
  visibility = 'visible';
  isOnline = true;
  vi.spyOn(document, 'visibilityState', 'get').mockImplementation(() => visibility);
  vi.spyOn(navigator, 'onLine', 'get').mockImplementation(() => isOnline);
});
afterEach(async () => {
  for (const stop of stops.splice(0)) stop();
  await Promise.resolve();
  native.clear();
  vi.useRealTimers();
  vi.restoreAllMocks();
});

async function subscribe() {
  const { onWake, onAway } = await import('./wake');
  const wake = vi.fn();
  const away = vi.fn();
  stops.push(onWake(wake), onAway(away));
  return { wake, away };
}

// Input-lag report: foreground focus must not restart streams and reload session data.
// The supplied diagnostics recorded repeated wakes with no intervening background event.
describe('foreground wake signals', () => {
  it('does not wake an already-visible app when the window receives focus', async () => {
    const { wake, away } = await subscribe();
    for (let index = 0; index < 3; index += 1) {
      window.dispatchEvent(new Event('focus'));
      vi.advanceTimersByTime(800);
    }
    expect(wake).not.toHaveBeenCalled();
    expect(away).not.toHaveBeenCalled();
  });

  // Regression, session e2a68329-6a26-4cc7-a9f2-8b91a318a65d: the load's own `pageshow`
  // woke every screen 250 ms after open, so a session read all its data twice.
  it('does not wake on the pageshow of a page load, only on a return', async () => {
    const { wake } = await subscribe();
    window.dispatchEvent(new Event('pageshow'));
    vi.advanceTimersByTime(800);
    expect(wake).not.toHaveBeenCalled();
    const restored = new Event('pageshow') as PageTransitionEvent;
    Object.defineProperty(restored, 'persisted', { value: true });
    window.dispatchEvent(restored);
    vi.advanceTimersByTime(250);
    expect(wake).toHaveBeenCalledExactlyOnceWith({ awayMs: 0 });
  });

  it('does not treat a duplicate visible notification as another resume', async () => {
    const { wake } = await subscribe();
    document.dispatchEvent(new Event('visibilitychange'));
    vi.advanceTimersByTime(800);
    expect(wake).not.toHaveBeenCalled();
  });

  it('keeps focus as a fallback after a real absence', async () => {
    const { wake, away } = await subscribe();
    window.dispatchEvent(new Event('pagehide'));
    vi.advanceTimersByTime(1_000);
    window.dispatchEvent(new Event('focus'));
    vi.advanceTimersByTime(250);
    expect(away).toHaveBeenCalledOnce();
    expect(wake).toHaveBeenCalledExactlyOnceWith({ awayMs: 1_000 });
  });

  it('resumes through stale native visibility without reloading again on later focus', async () => {
    const { wake } = await subscribe();
    visibility = 'hidden';
    native.get('pause')!();
    vi.advanceTimersByTime(1_000);
    native.get('appStateChange')!({ isActive: true });
    native.get('resume')!();
    vi.advanceTimersByTime(250);
    expect(wake).toHaveBeenCalledExactlyOnceWith({ awayMs: 1_250 });

    vi.advanceTimersByTime(800);
    visibility = 'visible';
    document.dispatchEvent(new Event('visibilitychange'));
    window.dispatchEvent(new Event('focus'));
    vi.advanceTimersByTime(250);
    expect(wake).toHaveBeenCalledOnce();
  });

  it('still accepts a native resume when the earlier pause was not observed', async () => {
    const { wake } = await subscribe();
    visibility = 'hidden';
    native.get('resume')!();
    vi.advanceTimersByTime(250);
    expect(wake).toHaveBeenCalledExactlyOnceWith({ awayMs: 0 });
  });

  it('coalesces a foreground freeze with nearby lifecycle signals', async () => {
    const { wake, away } = await subscribe();
    vi.setSystemTime(Date.now() + 300_000);
    await vi.advanceTimersByTimeAsync(5_000);
    window.dispatchEvent(new Event('online'));
    await vi.advanceTimersByTimeAsync(10_000);
    expect(wake).toHaveBeenCalledExactlyOnceWith({ awayMs: 305_000, foregroundGapMs: 305_000 });
    expect(away).not.toHaveBeenCalled();
  });

  it('wakes from the first callback after a foreground freeze', async () => {
    const { wake } = await subscribe();
    const { checkForegroundClock } = await import('./wake');
    vi.setSystemTime(Date.now() + 300_000);
    checkForegroundClock();
    await vi.advanceTimersByTimeAsync(250);
    expect(wake).toHaveBeenCalledExactlyOnceWith({ awayMs: 300_000, foregroundGapMs: 300_000 });
  });

  it('still refreshes after network recovery while visible', async () => {
    const { wake } = await subscribe();
    window.dispatchEvent(new Event('online'));
    vi.advanceTimersByTime(250);
    expect(wake).toHaveBeenCalledExactlyOnceWith({ awayMs: 0 });
  });

  it('ignores network recovery while hidden and coalesces the real return', async () => {
    const { wake, away } = await subscribe();
    visibility = 'hidden';
    document.dispatchEvent(new Event('visibilitychange'));
    window.dispatchEvent(new Event('pagehide'));
    window.dispatchEvent(new Event('online'));
    vi.advanceTimersByTime(1_000);
    expect(wake).not.toHaveBeenCalled();
    expect(away).toHaveBeenCalledOnce();

    visibility = 'visible';
    document.dispatchEvent(new Event('visibilitychange'));
    window.dispatchEvent(new Event('focus'));
    window.dispatchEvent(new Event('pageshow'));
    vi.advanceTimersByTime(250);
    expect(wake).toHaveBeenCalledExactlyOnceWith({ awayMs: 1_000 });
  });
});

// Each return waited 250 ms for the rest of its signals before the app opened its stream.
describe('the first signal of a return', () => {
  const show = () => {
    visibility = 'visible';
    document.dispatchEvent(new Event('visibilitychange'));
  };
  const hide = () => {
    visibility = 'hidden';
    document.dispatchEvent(new Event('visibilitychange'));
  };

  it('wakes the app at once, and the rest of the burst adds no second wake', async () => {
    const { wake } = await subscribe();
    hide();
    vi.advanceTimersByTime(1_000);
    show();
    vi.advanceTimersByTime(1);
    expect(wake).toHaveBeenCalledExactlyOnceWith({ awayMs: 1_000 });

    const restored = new Event('pageshow') as PageTransitionEvent;
    Object.defineProperty(restored, 'persisted', { value: true });
    window.dispatchEvent(new Event('focus'));
    window.dispatchEvent(restored);
    vi.advanceTimersByTime(100);
    native.get('appStateChange')!({ isActive: true });
    vi.advanceTimersByTime(100);
    native.get('resume')!();
    window.dispatchEvent(new Event('online'));
    vi.advanceTimersByTime(800);
    expect(wake).toHaveBeenCalledOnce();
  });

  it('wakes again when the app leaves and returns inside one burst', async () => {
    const { wake, away } = await subscribe();
    for (let round = 1; round <= 3; round += 1) {
      hide();
      vi.advanceTimersByTime(20);
      show();
      vi.advanceTimersByTime(20);
      expect(away).toHaveBeenCalledTimes(round);
      expect(wake).toHaveBeenCalledTimes(round);
    }
  });

  it('waits for the network when it is not up yet', async () => {
    const { wake } = await subscribe();
    hide();
    isOnline = false;
    vi.advanceTimersByTime(1_000);
    show();
    vi.advanceTimersByTime(120);
    expect(wake).not.toHaveBeenCalled();
    isOnline = true;
    window.dispatchEvent(new Event('online'));
    vi.advanceTimersByTime(1);
    expect(wake).toHaveBeenCalledExactlyOnceWith({ awayMs: 1_120 });
    vi.advanceTimersByTime(800);
    expect(wake).toHaveBeenCalledOnce();
  });

  it('does not wait longer than one burst, and still hears a late network', async () => {
    const { wake } = await subscribe();
    hide();
    isOnline = false;
    vi.advanceTimersByTime(1_000);
    show();
    vi.advanceTimersByTime(250);
    expect(wake).toHaveBeenCalledExactlyOnceWith({ awayMs: 1_250 });
    vi.advanceTimersByTime(100);
    isOnline = true;
    window.dispatchEvent(new Event('online'));
    vi.advanceTimersByTime(1);
    expect(wake).toHaveBeenCalledTimes(2);
    expect(wake).toHaveBeenLastCalledWith({ awayMs: 0 });
  });

  it('waits for a page that native resume finds hidden, until it is visible', async () => {
    const { wake } = await subscribe();
    hide();
    native.get('pause')!();
    vi.advanceTimersByTime(1_000);
    native.get('resume')!();
    vi.advanceTimersByTime(60);
    expect(wake).not.toHaveBeenCalled();
    show();
    vi.advanceTimersByTime(1);
    expect(wake).toHaveBeenCalledExactlyOnceWith({ awayMs: 1_060 });
    native.get('appStateChange')!({ isActive: true });
    vi.advanceTimersByTime(800);
    expect(wake).toHaveBeenCalledOnce();
  });
});

// Regression, user report ("it disconnects me all the time"): a phone produces
// wakes in handfuls — a glance at a notification, switching apps, the lock
// screen. The diagnostics export from one phone holds forty-six of them in
// fourteen hours, and each one re-entered the full push and address sweeps, so
// the streams reopened behind traffic that had just been answered.
describe('wake chores', () => {
  async function chore(minGapMs: number) {
    const { onWakeThrottled } = await import('./wake');
    const run = vi.fn();
    stops.push(onWakeThrottled(minGapMs, run));
    return run;
  }

  function resume(): void {
    window.dispatchEvent(new Event('pagehide'));
    window.dispatchEvent(new Event('pageshow'));
    vi.advanceTimersByTime(250);
  }

  it('does not re-run a sweep the app has just finished', async () => {
    const run = await chore(30_000);
    for (let index = 0; index < 3; index += 1) {
      resume();
      vi.advanceTimersByTime(1_000);
    }
    expect(run).not.toHaveBeenCalled();
  });

  it('runs once the gap has passed, and once only', async () => {
    const run = await chore(30_000);
    vi.advanceTimersByTime(31_000);
    resume();
    expect(run).toHaveBeenCalledOnce();
    resume();
    expect(run).toHaveBeenCalledOnce();
    vi.advanceTimersByTime(31_000);
    resume();
    expect(run).toHaveBeenCalledTimes(2);
  });
});
