// @vitest-environment jsdom
import { act, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import { mockGateway } from '../test-gateway';
import { AssistantMessage, AttachmentRail } from './ChatContent';
import { earlierStepsPendingInView } from './chat-content';
import { GatewayClient } from '../lib/gateway';
import type { HeldTurn } from '../lib/types';
import { stepRevisions, storySteps } from '../dev/story-steps';
import { iterationAttachment } from '../test-wire';
import type { Step } from '../lib/wire.generated';

/** The test decides when the trace nears the reader. Only marks above loading content hear it. */
function stubNearness() {
  const watchers: { notify: IntersectionObserverCallback; targets: Element[] }[] = [];
  vi.stubGlobal('IntersectionObserver', class {
    private readonly watcher: { notify: IntersectionObserverCallback; targets: Element[] };
    constructor(notify: IntersectionObserverCallback) {
      this.watcher = { notify, targets: [] };
      watchers.push(this.watcher);
    }
    observe(target: Element) { this.watcher.targets.push(target); }
    unobserve() {}
    disconnect() { this.watcher.targets = []; }
    takeRecords() { return []; }
  });
  return (isIntersecting: boolean) => act(() => {
    for (const { notify, targets } of watchers) {
      const marks = targets.filter((target) => target.matches('[data-anchor="skip"]'));
      if (!marks.length) continue;
      notify(marks.map((target) => ({ target, isIntersecting }) as IntersectionObserverEntry), {} as IntersectionObserver);
    }
  });
}

/** A client that reads the steps of a turn, and holds `cached` from an earlier visit. */
function traceClient(turnSteps: unknown, cached: Step[] | null = null) {
  return { turnSteps, heldTurnSteps: () => cached } as unknown as GatewayClient;
}

// Large session switches must not download hidden steps before painting an answer.
describe('a windowed turn trace', () => {
  const [earliest, newest] = storySteps([
    { id: 'i1', position: 1, assistant_prose: 'Earlier progress' },
    { id: 'i100', position: 100, assistant_prose: 'Latest progress' },
  ]);
  const revisions = stepRevisions([earliest, newest]);
  const turn: HeldTurn = {
    turn_id: 't1', status: 'done', steps: [newest], revisions,
    content: [{ id: 'answer', type: 'prose', markdown: 'The answer is ready.' }],
  };
  const stepsAnswer = (steps: Step[]) =>
    Response.json({ turn_id: 't1', revisions: stepRevisions(steps), steps });

  afterEach(() => {
    vi.unstubAllGlobals();
    vi.restoreAllMocks();
  });

  // Regression, user request: in Compact mode the digests are the fold. A control that
  // counted 26 hidden steps opened as two notes and two digests.
  it('paints the answer without reading history, then reads earlier steps as the trace nears', async () => {
    const near = stubNearness();
    let resolve!: (rows: Step[]) => void;
    const turnTrace = vi.fn(() => new Promise<Step[]>((done) => { resolve = done; }));
    const client = traceClient(turnTrace);
    const view = render(<AssistantMessage turn={turn} client={client} sid="s1" />);
    expect(screen.getByText('The answer is ready.')).toBeVisible();
    expect(screen.getByText('Latest progress')).toBeVisible();
    expect(screen.queryByRole('button', { name: /earlier step/ })).toBeNull();
    near(false);
    expect(turnTrace).not.toHaveBeenCalled();
    near(true);
    near(true);
    expect(turnTrace).toHaveBeenCalledExactlyOnceWith('s1', 't1', expect.any(AbortSignal), true);
    const updated = { ...newest, revision: 2, assistant_prose: 'Newer streamed progress' };
    view.rerender(<AssistantMessage turn={{ ...turn, steps: [updated], revisions: stepRevisions([earliest, updated]) }} client={client} sid="s1" />);
    await act(async () => resolve([earliest, newest]));
    expect(await screen.findByText('Earlier progress')).toBeVisible();
    expect(screen.getByText('Newer streamed progress')).toBeVisible();
    expect(screen.queryByText('Latest progress')).toBeNull();
    expect(view.container.querySelector('[data-anchor="skip"]')).toBeNull();
  });

  // Regression: the loading sheet of a long turn waits for this read, and the read stood
  // behind the polls that the same session switch started.
  it('reads the steps in view ahead of waiting polls, and gives the slots back to them', async () => {
    const near = stubNearness();
    const held: (() => void)[] = [];
    const hold = (body: () => unknown) => () => new Promise((resolve) => { held.push(() => resolve(body())); });
    const gateway = mockGateway({ status: hold(() => ({})), turnSteps: hold(() => stepsAnswer([earliest, newest])) });
    const client = new GatewayClient({ url: 'http://trace-urgent.example.com' });
    const polls = Array.from({ length: 6 }, () => client.status().catch(() => null));
    render(<AssistantMessage turn={turn} client={client} sid="s1" />);

    near(true);

    // Two polls are on the wire and four wait. The steps take a slot that polls may not use.
    expect(gateway.calls.slice(2)).toMatchObject([{ route: 'turnSteps', params: { sid: 's1', tid: 't1' } }]);
    held[2]!();
    expect(await screen.findByText('Earlier progress')).toBeVisible();
    await act(async () => { for (let next = 0; next < held.length; next += 1) { held[next]!(); await new Promise((done) => setTimeout(done, 0)); } });
    await Promise.all(polls);
    expect(gateway.calls).toHaveLength(7);
  });

  it('keeps visible steps and offers a retry when the gateway cannot read the steps', async () => {
    const near = stubNearness();
    const fetchSteps = vi.fn()
      .mockImplementationOnce(async () => Response.json({ error: { type: 'invalid-request', message: 'No steps' } }, { status: 400 }))
      .mockImplementationOnce(async () => stepsAnswer([earliest, newest]));
    vi.stubGlobal('fetch', fetchSteps);
    const client = new GatewayClient({ url: 'http://trace-failure.example.com' });
    render(<AssistantMessage turn={turn} client={client} sid="s1" />);
    near(true);
    const retry = await screen.findByRole('button', { name: 'Try loading earlier steps again' });
    expect(screen.getByText('Latest progress')).toBeVisible();
    fireEvent.click(retry);
    expect(await screen.findByText('Earlier progress')).toBeVisible();
    expect(fetchSteps).toHaveBeenCalledTimes(2);
  });

  it('keeps the fetched steps when a refresh brings a newer revision of a held step', async () => {
    const near = stubNearness();
    const fetchSteps = vi.fn(async () => stepsAnswer([earliest, newest]));
    vi.stubGlobal('fetch', fetchSteps);
    const client = new GatewayClient({ url: 'http://trace-refresh.example.com' });
    const view = render(<AssistantMessage turn={turn} client={client} sid="s1" />);
    near(true);
    expect(await screen.findByText('Earlier progress')).toBeVisible();
    const replacement = { ...newest, revision: 2, assistant_prose: 'Replacement suffix' };
    view.rerender(<AssistantMessage
      turn={{ ...turn, steps: [replacement], revisions: stepRevisions([earliest, replacement]) }}
      client={client} sid="s1" />);
    expect(screen.getByText('Earlier progress')).toBeVisible();
    expect(screen.getByText('Replacement suffix')).toBeVisible();
    near(true);
    expect(fetchSteps).toHaveBeenCalledOnce();
  });

  // User report: on return to a session, the newest turn painted from its eighth-last
  // step and the steps above landed while the reader scrolled up to them.
  it('reads earlier steps two screens before the reader reaches them', () => {
    const margins: (string | undefined)[] = [];
    vi.stubGlobal('IntersectionObserver', class {
      constructor(_notify: IntersectionObserverCallback, options?: IntersectionObserverInit) {
        margins.push(options?.rootMargin);
      }
      observe() {}
      unobserve() {}
      disconnect() {}
      takeRecords() { return []; }
    });
    render(<AssistantMessage turn={turn} client={traceClient(vi.fn())} sid="s1" />);
    expect(margins).toContain('200% 0px 0px 0px');
  });

  it('can open an earlier trace without an intersection observer', async () => {
    vi.stubGlobal('IntersectionObserver', undefined);
    const turnTrace = vi.fn().mockResolvedValue([earliest, newest]);
    render(<AssistantMessage turn={turn} client={traceClient(turnTrace)} sid="s1" />);
    expect(turnTrace).not.toHaveBeenCalled();
    fireEvent.click(screen.getByRole('button', { name: 'Load earlier steps' }));
    expect(await screen.findByText('Earlier progress')).toBeVisible();
  });

  it('keeps the answer and retries a failed history read on request', async () => {
    const near = stubNearness();
    const turnTrace = vi.fn().mockRejectedValueOnce(new Error('History is offline')).mockResolvedValueOnce([newest]);
    render(<AssistantMessage turn={turn} client={traceClient(turnTrace)} sid="s1" />);
    near(true);
    expect(await screen.findByText('History is offline')).toBeVisible();
    expect(screen.getByText('The answer is ready.')).toBeVisible();
    // The error is on screen before the effect that drops the observer.
    await act(async () => {});
    near(true);
    expect(turnTrace).toHaveBeenCalledTimes(1);
    fireEvent.click(screen.getByRole('button', { name: 'Try loading earlier steps again' }));
    await waitFor(() => expect(screen.queryByText('History is offline')).toBeNull());
    expect(turnTrace).toHaveBeenCalledTimes(2);
  });

  it('keeps history reachable when the latest tool step alone exceeds the byte budget', async () => {
    const near = stubNearness();
    const turnTrace = vi.fn().mockResolvedValue([newest]);
    render(<AssistantMessage turn={{ ...turn, steps: [] }}
      client={traceClient(turnTrace)} sid="s1" />);
    expect(screen.getByText('The answer is ready.')).toBeVisible();
    expect(turnTrace).not.toHaveBeenCalled();
    near(true);
    expect(await screen.findByText('Latest progress')).toBeVisible();
  });

  it('stops reading history when the turn leaves the screen', () => {
    const near = stubNearness();
    const turnTrace = vi.fn(() => new Promise<never>(() => {}));
    const view = render(<AssistantMessage turn={turn} client={traceClient(turnTrace)} sid="s1" />);
    near(true);
    const signal = (turnTrace.mock.calls[0] as unknown[])[2] as AbortSignal;
    expect(signal.aborted).toBe(false);
    view.unmount();
    expect(signal.aborted).toBe(true);
  });

  it('keeps the painted steps mounted when the whole turn arrives', () => {
    stubNearness();
    const client = traceClient(vi.fn());
    const view = render(<AssistantMessage turn={turn} client={client} sid="s1" />);
    const painted = screen.getByText('Latest progress');
    view.rerender(<AssistantMessage turn={{ ...turn, steps: [earliest, newest] }} client={client} sid="s1" />);
    expect(screen.getByText('Earlier progress')).toBeVisible();
    expect(screen.getByText('Latest progress')).toBe(painted);
    expect(view.container.querySelector('[data-earlier-steps]')).toBeNull();
  });

  // Regression, user report: opening a session grew a long turn in view a moment later.
  it('paints the steps that an earlier visit read without reading them again', () => {
    const near = stubNearness();
    const turnTrace = vi.fn();
    const view = render(
      <AssistantMessage turn={turn} client={traceClient(turnTrace, [earliest, newest])} sid="s1" />,
    );
    expect(screen.getByText('Earlier progress')).toBeVisible();
    expect(screen.getByText('Latest progress')).toBeVisible();
    expect(view.container.querySelector('[data-earlier-steps]')).toBeNull();
    near(true);
    expect(turnTrace).not.toHaveBeenCalled();
  });

  it('reports a turn in view until its earlier steps land', async () => {
    const near = stubNearness();
    let resolve!: (rows: Step[]) => void;
    const turnTrace = vi.fn(() => new Promise<Step[]>((done) => { resolve = done; }));
    render(
      <div data-testid="reader">
        <AssistantMessage turn={turn} client={traceClient(turnTrace)} sid="s1" />
      </div>,
    );
    const reader = screen.getByTestId('reader');
    let markTop = 300;
    vi.spyOn(Element.prototype, 'getBoundingClientRect').mockImplementation(function (this: Element) {
      const top = this === reader ? 0 : markTop;
      return { top, bottom: top + 800, left: 0, right: 400, width: 400, height: 800, x: 0, y: top } as DOMRect;
    });
    expect(earlierStepsPendingInView(reader)).toBe(true);
    // Steps that land above the view move nothing that the reader sees.
    markTop = -40;
    expect(earlierStepsPendingInView(reader)).toBe(false);
    markTop = 300;
    near(true);
    await act(async () => resolve([earliest, newest]));
    expect(await screen.findByText('Earlier progress')).toBeVisible();
    expect(earlierStepsPendingInView(reader)).toBe(false);
  });

  // Regression, user report: on iOS Safari, a scroll up through a long session jumped
  // by some pixels. Earlier steps landed mid-flick, where no correction can hold the line.
  it('lands earlier steps only when the transcript stops moving', async () => {
    const near = stubNearness();
    let resolve!: (rows: Step[]) => void;
    const turnTrace = vi.fn(() => new Promise<Step[]>((done) => { resolve = done; }));
    render(<AssistantMessage turn={turn} client={traceClient(turnTrace)} sid="s1" />);
    near(true);
    // A flick starts with the reader's gesture; momentum then scrolls in each frame.
    window.dispatchEvent(new Event('wheel'));
    window.dispatchEvent(new Event('scroll'));
    const flick = window.setInterval(() => window.dispatchEvent(new Event('scroll')), 16);
    try {
      await act(async () => resolve([earliest, newest]));
      await act(() => new Promise((done) => setTimeout(done, 300)));
      expect(screen.queryByText('Earlier progress')).toBeNull();
    } finally {
      window.clearInterval(flick);
    }
    expect(await screen.findByText('Earlier progress')).toBeVisible();
  });
});

// Hidden artifacts must not compete with the transcript during a session switch.
describe('attachment visibility', () => {
  afterEach(() => vi.unstubAllGlobals());

  it('loads an artifact only when its reserved slot approaches the viewport', async () => {
    let notify!: IntersectionObserverCallback;
    const observe = vi.fn();
    const disconnect = vi.fn();
    vi.stubGlobal('IntersectionObserver', class {
      constructor(callback: IntersectionObserverCallback) { notify = callback; }
      observe = observe;
      disconnect = disconnect;
    });
    const release = vi.fn();
    const attachmentUrl = vi.fn().mockResolvedValue('blob:visible');
    const retainAttachment = vi.fn(() => release);
    const client = { attachmentUrl, retainAttachment } as unknown as GatewayClient;
    const view = render(<AttachmentRail client={client} sid="s1" attachments={[
      iterationAttachment({ iteration_id: 'i1', index: 0, filename: 'earlier.png', media_type: 'image/png' }),
    ]} />);
    expect(observe).toHaveBeenCalledOnce();
    expect(attachmentUrl).not.toHaveBeenCalled();
    expect(retainAttachment).not.toHaveBeenCalled();
    const target = observe.mock.calls[0][0];
    act(() => notify([{ target, isIntersecting: false } as IntersectionObserverEntry], {} as IntersectionObserver));
    expect(attachmentUrl).not.toHaveBeenCalled();
    act(() => notify([{ target, isIntersecting: true } as IntersectionObserverEntry], {} as IntersectionObserver));
    await waitFor(() => expect(screen.getByAltText('earlier.png')).toHaveAttribute('src', 'blob:visible'));
    expect(attachmentUrl).toHaveBeenCalledExactlyOnceWith('s1', 'i1', 0, false);
    const picture = screen.getByAltText('earlier.png');
    Object.defineProperties(picture, { naturalWidth: { value: 400 }, naturalHeight: { value: 860 } });
    fireEvent.load(picture);
    expect(screen.getByRole('button', { name: 'Open earlier.png full screen' }).parentElement).toHaveStyle({ aspectRatio: '400 / 860' });
    expect(retainAttachment).toHaveBeenCalledExactlyOnceWith('s1', 'i1', 0);
    view.unmount();
    expect(release).toHaveBeenCalledOnce();
    expect(disconnect).toHaveBeenCalled();
  });

  it('loads a recording and a clip as long files, so they leave a place to pictures', () => {
    vi.stubGlobal('IntersectionObserver', undefined);
    const attachmentUrl = vi.fn(() => new Promise<string>(() => {}));
    const client = { attachmentUrl, retainAttachment: () => () => {} } as unknown as GatewayClient;
    render(<AttachmentRail client={client} sid="s1" attachments={[
      iterationAttachment({ iteration_id: 'i1', index: 0, filename: 'talk.mp3', media_type: 'audio/mpeg' }),
      iterationAttachment({ iteration_id: 'i1', index: 1, filename: 'clip.mp4', media_type: 'video/mp4' }),
      iterationAttachment({ iteration_id: 'i1', index: 2, filename: 'plot.png', media_type: 'image/png' }),
    ]} />);
    expect(attachmentUrl.mock.calls).toEqual([['s1', 'i1', 0, true], ['s1', 'i1', 1, true], ['s1', 'i1', 2, false]]);
  });

  // User report: a step with many pictures was a tall grid with a "Load more" row.
  it('puts every picture in one carousel and loads the rest when the viewer opens', async () => {
    const seen = new Map<Element, IntersectionObserverCallback>();
    vi.stubGlobal('IntersectionObserver', class {
      private readonly callback: IntersectionObserverCallback;
      constructor(callback: IntersectionObserverCallback) { this.callback = callback; }
      observe = (node: Element) => { seen.set(node, this.callback); };
      disconnect = () => {};
    });
    const attachmentUrl = vi.fn(async (_sid: string, _step: string, index: number) => `blob:picture-${index}`);
    const client = { attachmentUrl, retainAttachment: () => () => {} } as unknown as GatewayClient;
    render(<AttachmentRail client={client} sid="s1" attachments={Array.from({ length: 10 }, (_, index) =>
      iterationAttachment({
        iteration_id: 'i1', index, filename: `shot-${index}.png`, media_type: 'image/png', size: 4 * 1024 * 1024,
      }))} />);

    expect(seen.size).toBe(10);
    expect(screen.queryByRole('button', { name: /^Load/ })).toBeNull();
    expect(screen.getByRole('group', { name: '10 images · 40.0MB' })).toBeVisible();
    expect(attachmentUrl).not.toHaveBeenCalled();

    const [target, notify] = [...seen][0];
    act(() => notify([{ target, isIntersecting: true } as IntersectionObserverEntry], {} as IntersectionObserver));
    const first = await screen.findByRole('button', { name: 'Open shot-0.png full screen' });
    // User report: empty bands stood beside a picture whose ratio was not that of its tile.
    const picture = screen.getByAltText('shot-0.png');
    Object.defineProperties(picture, { naturalWidth: { value: 400 }, naturalHeight: { value: 860 } });
    fireEvent.load(picture);
    expect(first.parentElement).toHaveStyle({ aspectRatio: '400 / 860' });
    expect(attachmentUrl).toHaveBeenCalledOnce();
    fireEvent.click(first);
    expect(await screen.findAllByText('1 of 10')).not.toHaveLength(0);
    expect(attachmentUrl).toHaveBeenCalledTimes(10);
  });
});
