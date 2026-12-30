// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { act, fireEvent, screen, waitFor } from '@testing-library/react';

import { GatewayError } from '@/lib/gateway';
import { renderSessionScreen } from './session-screen-harness';

type Watcher = { notify: IntersectionObserverCallback; targets: Set<Element> };
const watchers = new Set<Watcher>();

/** jsdom has no layout. The test says when the mark above the oldest turn comes near. */
function scrollNearOldest() {
  for (const watcher of [...watchers]) {
    for (const target of watcher.targets) {
      if (!target.hasAttribute('data-earlier-turns')) continue;
      watcher.notify([{ target, isIntersecting: true } as IntersectionObserverEntry], {} as never);
    }
  }
}

const row = (index: number) => ({
  turn_id: `t${index}`,
  request: `Turn ${index}`,
  status: 'completed',
  steps: [], revisions: [],
});
const rows = (from: number, to: number) => Array.from({ length: to - from }, (_, at) => row(from + at));

/** A session of `total` turns that holds the newest `held` of them. */
function sessionHolding(
  held: number,
  total: number,
  transcriptEarlier: (signal: AbortSignal) => Promise<unknown>,
  subscriptions = {},
) {
  let offset = total - held;
  return renderSessionScreen({
    subscriptions,
    client: {
      cachedTranscript: () => rows(offset, total),
      transcriptWindow: () => ({ offset, total }),
      transcriptEarlier: (_sid: string, signal: AbortSignal) =>
        transcriptEarlier(signal).then((older) => {
          offset = 0;
          return older;
        }),
    },
  });
}

// User report: the transcript had a "Load earlier" button. Scrolling up now loads earlier turns.
describe('scrolling up to the oldest turn', () => {
  beforeEach(() => {
    vi.stubGlobal(
      'IntersectionObserver',
      class {
        private readonly watcher: Watcher;
        constructor(notify: IntersectionObserverCallback) {
          this.watcher = { notify, targets: new Set() };
          watchers.add(this.watcher);
        }
        observe(target: Element) {
          this.watcher.targets.add(target);
        }
        unobserve(target: Element) {
          this.watcher.targets.delete(target);
        }
        disconnect() {
          watchers.delete(this.watcher);
        }
        takeRecords() {
          return [];
        }
      },
    );
  });

  afterEach(() => {
    watchers.clear();
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
  });

  it('reveals the last four held turns even if the observer misses the scroll', async () => {
    sessionHolding(12, 12, vi.fn(async () => null));
    await screen.findByText('Turn 4');
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    Object.defineProperty(viewport, 'clientHeight', { value: 600 });
    fireEvent.scroll(viewport, { target: { scrollTop: 0 } });
    expect(await screen.findByText('Turn 0')).toBeInTheDocument();
  });

  it('continues through a gateway page without another scroll or observer report', async () => {
    const transcriptEarlier = vi.fn(async () => rows(0, 12));
    sessionHolding(8, 12, transcriptEarlier);
    await screen.findByText('Turn 4');
    const viewport = screen.getByRole('region', { name: 'Transcript' });
    Object.defineProperty(viewport, 'clientHeight', { value: 600 });
    fireEvent.scroll(viewport, { target: { scrollTop: 0 } });
    expect(await screen.findByText('Turn 0')).toBeInTheDocument();
    expect(transcriptEarlier).toHaveBeenCalledOnce();
  });

  it('shows no count above the first mounted turn', async () => {
    sessionHolding(12, 12, vi.fn(async () => null));
    await screen.findByText('Turn 4');
    expect(screen.queryByText('4 earlier')).not.toBeInTheDocument();
  });

  it('loads the earlier page without a click', async () => {
    const transcriptEarlier = vi.fn(() => Promise.resolve(rows(0, 30)));
    sessionHolding(6, 30, transcriptEarlier);
    await screen.findByText('Turn 24');

    await waitFor(() => {
      scrollNearOldest();
      expect(transcriptEarlier).toHaveBeenCalledOnce();
    });
    // The page joins the held turns. The mark, still near, then reveals them.
    await waitFor(() => {
      scrollNearOldest();
      expect(screen.getByText('Turn 23')).toBeInTheDocument();
    });
  });

  // User report: the transcript jumped some turns back in the first flick of a session.
  // The session opened with fewer turns than its window takes, and the page that landed
  // in the flick mounted into the spare room, above the reader.
  it('holds a page that lands while the window has spare room', async () => {
    const transcriptEarlier = vi.fn(() => Promise.resolve(rows(0, 30)));
    sessionHolding(3, 30, transcriptEarlier);
    await screen.findByText('Turn 27');

    await waitFor(() => {
      scrollNearOldest();
      expect(transcriptEarlier).toHaveBeenCalledOnce();
    });
    await act(async () => {
      await transcriptEarlier.mock.results[0].value;
    });
    // Each turn of the page is still held above the three turns on screen.
    expect(screen.queryByText('Turn 26')).not.toBeInTheDocument();

    await waitFor(() => {
      scrollNearOldest();
      expect(screen.getByText('Turn 26')).toBeInTheDocument();
    });
  });

  // User report: do not land earlier rows in the middle of a flick.
  it('reveals held turns without waiting for hidden traces', async () => {
    const transcriptEarlier = vi.fn(async () => null);
    sessionHolding(12, 12, transcriptEarlier);
    await waitFor(() => {
      scrollNearOldest();
      expect(screen.getByText('Turn 3')).toBeInTheDocument();
    });
    expect(transcriptEarlier).not.toHaveBeenCalled();
  });

  it('reads the next page while held turns are still above the reader', async () => {
    const transcriptEarlier = vi.fn(() => new Promise<unknown>(() => {}));
    sessionHolding(12, 40, transcriptEarlier);
    await screen.findByText('Turn 39');
    expect(screen.queryByText('Turn 31')).not.toBeInTheDocument();

    await waitFor(() => {
      scrollNearOldest();
      expect(screen.getByText('Turn 31')).toBeInTheDocument();
    });
    expect(transcriptEarlier).toHaveBeenCalledOnce();
  });

  it('keeps paging without a retry prompt when the same session renews its subscription', async () => {
    const message = 'network error: The operation was aborted.';
    const transcriptEarlier = vi.fn(async (_signal: AbortSignal) => rows(0, 30))
      .mockImplementationOnce((signal) => new Promise((_, reject) => {
        signal.addEventListener('abort', () => reject(new Error(message)), { once: true });
      }));
    const view = sessionHolding(6, 30, transcriptEarlier);
    await screen.findByText('Turn 24');
    await waitFor(() => {
      scrollNearOldest();
      expect(transcriptEarlier).toHaveBeenCalledOnce();
    });
    await act(async () => view.rerenderSession('s1'));
    expect(transcriptEarlier.mock.calls[0][0].aborted).toBe(true);
    expect(screen.queryByText(message)).not.toBeInTheDocument();
    expect(screen.queryByRole('button', { name: 'Try loading earlier turns again' })).not.toBeInTheDocument();
    await waitFor(() => {
      scrollNearOldest();
      expect(transcriptEarlier).toHaveBeenCalledTimes(2);
    });
  });

  it('silently resumes older history when the gateway returns', async () => {
    const listeners = new Set<(live: boolean) => void>();
    const message = 'network error: Failed to fetch';
    const read = vi.fn(async () => rows(0, 30))
      .mockRejectedValueOnce(new GatewayError(0, message));
    sessionHolding(6, 30, read, {
      subscribeConnection(fn: (live: boolean) => void) {
        listeners.add(fn);
        fn(false);
        return () => listeners.delete(fn);
      },
    });
    await screen.findByText('Turn 24');
    await waitFor(() => {
      scrollNearOldest();
      expect(read).toHaveBeenCalledOnce();
    });
    expect(screen.queryByText(message)).not.toBeInTheDocument();
    expect(screen.queryByText('Try again')).not.toBeInTheDocument();
    act(() => listeners.forEach((fn) => fn(true)));
    await waitFor(() => expect(read).toHaveBeenCalledTimes(2));
    await waitFor(() => {
      scrollNearOldest();
      expect(screen.getByText('Turn 23')).toBeInTheDocument();
    });
    expect(read).toHaveBeenCalledTimes(2);
  });

  it('waits for the reader to retry a failed page', async () => {
    const transcriptEarlier = vi.fn(() => Promise.reject(new Error('gateway down')));
    sessionHolding(6, 30, transcriptEarlier);
    await screen.findByText('Turn 24');

    await waitFor(() => {
      scrollNearOldest();
      expect(transcriptEarlier).toHaveBeenCalledOnce();
    });
    const retry = await screen.findByRole('button', { name: 'Try loading earlier turns again' });
    await act(async () => scrollNearOldest());
    expect(transcriptEarlier).toHaveBeenCalledOnce();

    fireEvent.click(retry);
    await waitFor(() => {
      scrollNearOldest();
      expect(transcriptEarlier).toHaveBeenCalledTimes(2);
    });
  });
});
