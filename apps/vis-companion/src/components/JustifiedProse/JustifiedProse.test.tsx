// @vitest-environment jsdom
import { act, render } from '@testing-library/react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { UserMessage } from '@/scenes/ChatContent/ChatContent';
import { Markdown } from '@/components/Markdown/Markdown';
import { JustifiedProse } from './JustifiedProse';
import { ProseLanguage } from '@/lib/text-language';
import { PROSE } from '@/components/Text/Text';

/** Every glyph and natural space is this wide; every line is this tall. */
const CHAR = 8;
const LINE = 20;
const paragraph =
  'A paragraph should keep the lines that the browser chose for it. The final line can remain naturally short.';
/**
 * At 240px the code does not fit after "Look at", which then stretches its one gap across
 * the column. The two lines after it fill the column with gaps of at most two spaces.
 */
const coded = 'Look at `src/components/Prose.tsx` for a list of the details in this change.';
const codedText = coded.replaceAll('`', '');
let width = 240;
/** Like `text-wrap: pretty`: a lone word on the last line takes the word before it along. */
let pretty = false;
/** `break-all` also splits a word wider than the column, as in a bare URL. */
let wordBreak = 'normal';
let resize: ResizeObserverCallback;
let disconnect: ReturnType<typeof vi.fn>;
let reads: ReturnType<typeof vi.fn>;
let fonts: EventTarget & { ready: Promise<void>; status: 'loaded' | 'loading' };
const originalFonts = Object.getOwnPropertyDescriptor(document, 'fonts');
const originalRects = Object.getOwnPropertyDescriptor(Range.prototype, 'getClientRects');
const nativeStyle = window.getComputedStyle;

type Box = { line: number; left: number; width: number };

/**
 * Lay out the prose as a browser does: greedy breaks at spaces, also inside inline code,
 * every line but the last justified by stretching its gaps.
 */
function layoutOf(root: Element): Box[] {
  const text = root.textContent ?? '';
  const breakable = (index: number) => /\s/.test(text[index]);
  const words: [number, number][] = [];
  for (let index = 0; index < text.length; ) {
    while (index < text.length && breakable(index)) index++;
    const start = index;
    while (index < text.length && !breakable(index)) index++;
    const step = wordBreak === 'break-all' ? Math.floor(width / CHAR) : Infinity;
    for (let at = start; at < index; at += step) words.push([at, Math.min(index, at + step)]);
  }
  const lines: [number, number][][] = [];
  /** Every placed word, in reading order. */
  const order: [number, number][] = [];
  let x = 0;
  for (const word of words) {
    const size = (word[1] - word[0]) * CHAR;
    const line = lines.at(-1);
    if (line && x + CHAR + size <= width) {
      line.push(word);
      x += CHAR + size;
    } else {
      lines.push([word]);
      x = size;
    }
    order.push(word);
  }
  const [before, last] = lines.slice(-2);
  if (pretty && last?.length === 1 && before?.length > 1) {
    const moved = before.at(-1)!;
    if ((last[0][1] - moved[0]) * CHAR <= width) last.unshift(before.pop()!);
  }
  const boxes: Box[] = Array.from(text, () => ({ line: 0, left: 0, width: 0 }));
  for (const [number, line] of lines.entries()) {
    const used = line.reduce((sum, [start, end]) => sum + (end - start) * CHAR, 0);
    const gap =
      number < lines.length - 1 && line.length > 1
        ? (width - used) / (line.length - 1)
        : CHAR;
    let left = 0;
    for (const [index, [start, end]] of line.entries()) {
      for (let at = start; at < end; at++)
        boxes[at] = { line: number, left: left + (at - start) * CHAR, width: CHAR };
      left += (end - start) * CHAR;
      const next = line[index + 1] ?? order[order.indexOf(line[index]) + 1];
      for (let at = end; at < (next?.[0] ?? text.length); at++) {
        const first = at === end && index < line.length - 1;
        boxes[at] = { line: number, left, width: first ? gap : 0 };
      }
      left += gap;
    }
  }
  return boxes;
}

function offsetIn(root: Element, node: Node, offset: number) {
  let total = 0;
  const walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT);
  while (walker.nextNode()) {
    if (walker.currentNode === node) return total + offset;
    total += (walker.currentNode as Text).length;
  }
  return total;
}

function clientRects(this: Range) {
  const root = (this.startContainer.parentElement ?? this.startContainer as Element).closest(
    'p, li',
  )!;
  const boxes = layoutOf(root);
  const start = offsetIn(root, this.startContainer, this.startOffset);
  const end = offsetIn(root, this.endContainer, this.endOffset);
  const lines = new Map<number, { left: number; right: number }>();
  for (const box of boxes.slice(start, end)) {
    const line = lines.get(box.line);
    if (line) line.right = Math.max(line.right, box.left + box.width);
    else lines.set(box.line, { left: box.left, right: box.left + box.width });
  }
  // Chromium also reports an empty box at the old line end for the first letter after a split.
  const old = boxes[start - 1];
  const split = old && boxes[start]?.line > old.line && /\S\S/.test((root.textContent ?? '').slice(start - 1, start + 1));
  const end0 = old ? old.left + old.width : 0;
  const found = [...lines];
  if (split) found.unshift([old.line, { left: end0, right: end0 }]);
  return found.map(([line, { left, right }]) => {
    const top = line * LINE;
    const bottom = top + LINE;
    return { left, right, x: left, y: top, top, bottom, width: right - left, height: LINE };
  });
}

beforeEach(() => {
  width = 240;
  pretty = false;
  wordBreak = 'normal';
  disconnect = vi.fn();
  fonts = Object.assign(new EventTarget(), {
    ready: Promise.resolve(),
    status: 'loaded' as 'loaded' | 'loading',
  });
  Object.defineProperty(document, 'fonts', { configurable: true, value: fonts });
  vi.stubGlobal(
    'ResizeObserver',
    class {
      constructor(callback: ResizeObserverCallback) {
        resize = callback;
      }
      observe() {}
      unobserve() {}
      disconnect = disconnect;
    },
  );
  vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) =>
    setTimeout(callback, 0),
  );
  vi.stubGlobal('cancelAnimationFrame', clearTimeout);
  vi.spyOn(Element.prototype, 'clientWidth', 'get').mockImplementation(() => width);
  vi.stubGlobal('getComputedStyle', (element: Element) => {
    const style = nativeStyle(element);
    const overrides: Partial<CSSStyleDeclaration> = {
      width: `${width}px`,
      direction: 'ltr',
      writingMode: 'horizontal-tb',
      whiteSpace: 'normal',
      textTransform: 'none',
      textIndent: '0px',
      paddingLeft: '0px',
      paddingRight: '0px',
      hyphens: 'manual',
      wordBreak,
      overflowWrap: 'normal',
    };
    return new Proxy(style, {
      get(target, name) {
        if (Object.hasOwn(overrides, name)) return Reflect.get(overrides, name);
        const value = Reflect.get(target, name);
        return typeof value === 'function' ? value.bind(target) : value;
      },
    });
  });
  vi.spyOn(HTMLCanvasElement.prototype, 'getContext').mockReturnValue({
    font: '',
    measureText: () => ({ width: CHAR }),
  } as unknown as CanvasRenderingContext2D);
  vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(
    () => ({ left: 0, top: 0, right: width, bottom: LINE, width, height: LINE }) as DOMRect,
  );
  reads = vi.fn(clientRects);
  Object.defineProperty(Range.prototype, 'getClientRects', { configurable: true, value: reads });
});

afterEach(() => {
  window.getSelection()?.removeAllRanges();
  vi.useRealTimers();
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
  if (originalFonts) Object.defineProperty(document, 'fonts', originalFonts);
  else Reflect.deleteProperty(document, 'fonts');
  if (originalRects) Object.defineProperty(Range.prototype, 'getClientRects', originalRects);
  else Reflect.deleteProperty(Range.prototype, 'getClientRects');
});

/** Let the placement that follows a commit run, as it does before the browser paints. */
async function settle() {
  await act(async () => {});
}

/** Let a scheduled frame and its placement run. */
async function frame(ms = 0) {
  await act(() => new Promise((resolve) => setTimeout(resolve, ms)));
}

/** Report the paragraph's current width to the shared ResizeObserver. */
function delivered(element: Element) {
  act(() => resize([{ target: element } as ResizeObserverEntry], {} as ResizeObserver));
}

/** The text alignment of each composed line: `justify`, or `start` where it stays ragged. */
function endings(prose: Element) {
  return [...prose.children]
    .filter(
      (line): line is HTMLElement =>
        line instanceof HTMLElement && line.style.display === 'inline-block',
    )
    .map((line) => line.style.textAlignLast);
}

describe('justified prose', () => {
  // Regression, user report: on an iPhone half of the lines were ragged. WebKit applies
  // `text-wrap: pretty` to every line and breaks it early, so its gaps pass the limit.
  it('fills each line instead of balancing it', () => {
    expect(PROSE).toContain('text-justify');
    expect(PROSE).not.toMatch(/text-(?:pretty|balance)/);
  });

  // User report: Polish words were split by English rules, as in "zapy-tać".
  it('marks an answer and a request with their own language', async () => {
    const answer = render(<Markdown>Zmiana jest na main, a testy przechodzą.</Markdown>);
    expect(answer.getByText(/Zmiana/).closest('[lang]')).toHaveAttribute('lang', 'pl');
    answer.unmount();
    const request = render(<UserMessage>The change is on main and the tests pass.</UserMessage>);
    expect(request.getByText(/change/).closest('[lang]')).toHaveAttribute('lang', 'en');
    await settle();
  });

  it('reads the lines again when the language of the message changes', async () => {
    const prose = (language?: string) => (
      <ProseLanguage value={language}><JustifiedProse>{codedText}</JustifiedProse></ProseLanguage>
    );
    const view = render(prose());
    await settle();
    const first = reads.mock.calls.length;
    expect(first).toBeGreaterThan(0);
    view.rerender(prose('pl'));
    await settle();
    expect(reads.mock.calls.length).toBeGreaterThan(first);
  });

  // Regression, user report: on a phone, short words left holes across a user message.
  it('leaves no hole between short words in a narrow column', async () => {
    width = 320;
    const text = 'dawaj poprawiaj, lecimy typowanie, rozkminianie optymalizowane';
    const view = render(<UserMessage>{text}</UserMessage>);
    await settle();
    const prose = view.getByText(/rozkminianie/).closest('p')!;
    // The gaps stop at their limit and the letters take the rest.
    expect(endings(prose)).toEqual(['justify', 'start']);
    expect(parseFloat((prose.firstElementChild as HTMLElement).style.letterSpacing)).toBeCloseTo(0.35, 1);
    expect(prose.textContent).toBe(text);
  });

  it('leaves ordinary prose in a wide column native without reading a single line', async () => {
    width = 800;
    const view = render(<Markdown>{paragraph}</Markdown>);
    await settle();
    const prose = view.getByRole('paragraph');
    expect(prose).not.toHaveAttribute('data-justified-lines');
    expect(prose.textContent).toBe(paragraph);
    expect(reads).not.toHaveBeenCalled();
  });

  it('lets measured lines wrap while a wider font is loading', async () => {
    const view = render(<Markdown>{coded}</Markdown>);
    await settle();
    const prose = view.getByRole('paragraph');
    expect(prose).toHaveAttribute('data-justified-lines');
    for (const line of prose.children) {
      expect((line as HTMLElement).style.whiteSpace).toBe('normal');
      expect((line as HTMLElement).style.overflowWrap).toBe('anywhere');
    }
  });

  // #282 follow-up: opening Markdown must not paint native text, then reflow it.
  it('sets a hole beside inline code ragged before the first frame, on the native breaks', async () => {
    vi.stubGlobal('requestAnimationFrame', () => 0);
    const view = render(<Markdown>{coded}</Markdown>);
    await settle();
    const prose = view.getByRole('paragraph');
    expect(prose).toHaveAttribute('data-justified-lines');
    expect(endings(prose)).toEqual(['start', 'justify', 'justify', 'start']);
    expect(prose.textContent).toBe(codedText);
    expect(prose.querySelector('code')?.textContent).toBe('src/components/Prose.tsx');
  });

  // Regression, user report: code wider than the column took its own lines, and the short
  // line before it stayed natively justified, with gaps across the whole column.
  it('breaks code wider than the column at its spaces and keeps those spaces natural', async () => {
    const wide =
      'Read it in `c6a8ef275 fix(trace): show the running step below a closed digest`. It stays short.';
    const view = render(<Markdown>{wide}</Markdown>);
    await settle();
    const prose = view.getByRole('paragraph');
    expect(prose).toHaveAttribute('data-justified-lines');
    expect(prose.textContent).toBe(wide.replaceAll('`', ''));
    const lines = [...prose.children].filter(
      (line): line is HTMLElement =>
        line instanceof HTMLElement && line.style.display === 'inline-block',
    );
    expect(lines.map((line) => line.textContent)).toEqual([
      'Read it in c6a8ef275 ',
      'fix(trace): show the running ',
      'step below a closed digest. It',
      'stays short.',
    ]);
    expect(endings(prose)).toEqual(['start', 'start', 'justify', 'start']);
  });

  it('reads a paragraph with a long token even without code', async () => {
    const text = 'Read it in averyveryverylongidentifier now please.';
    const view = render(<JustifiedProse>{text}</JustifiedProse>);
    await settle();
    const prose = view.getByRole('paragraph');
    expect(endings(prose)).toEqual(['start', 'justify', 'start']);
    expect(prose.textContent).toBe(text);
  });

  // Regression, user report: `text-wrap: pretty` moved the word before a link down beside
  // it, and the short line above kept native justification, with gaps across the column.
  it('sets a line ragged when pretty wrapping moves words down beside a long token', async () => {
    pretty = true;
    const text = 'Missing pieces here: https://github.com/v/368';
    const view = render(<JustifiedProse>{text}</JustifiedProse>);
    await settle();
    const prose = view.getByRole('paragraph');
    const lines = [...prose.children].filter(
      (line): line is HTMLElement =>
        line instanceof HTMLElement && line.style.display === 'inline-block',
    );
    expect(lines.map((line) => line.textContent)).toEqual([
      'Missing pieces',
      'here: https://github.com/v/368',
    ]);
    expect(endings(prose)).toEqual(['start', 'start']);
  });

  // User report: a line with one gap beside a long ID ended short of its column.
  it('spreads a small rest between letters when the gaps reach their limit', async () => {
    width = 400;
    const text = 'sion 19d66300_df3e_459b_ad35_e157d1d2f46a); Playwright follows here.';
    const view = render(<JustifiedProse>{text}</JustifiedProse>);
    await settle();
    const prose = view.getByRole('paragraph');
    expect(endings(prose)).toEqual(['justify', 'start']);
    const spacing = parseFloat((prose.firstElementChild as HTMLElement).style.letterSpacing);
    expect(spacing).toBeGreaterThan(0);
    expect(spacing).toBeLessThan(CHAR * 0.16);
    expect(prose.textContent).toBe(text);
  });

  // Regression, user report: on a phone, a path or an ID moved to the next line whole or got
  // a false hyphen, and the lines beside it ended short.
  it('breaks a path or an ID at its separators and never hyphenates it', async () => {
    const text = 'Open (sample session /#/s/19d66300-df3e-459b-ad35-e157d1d2f46a) or src/typography.test.ts, and/or e.g. this.';
    const view = render(<JustifiedProse enabled>{text}</JustifiedProse>);
    const prose = view.getByRole('paragraph');
    const tokens = [...prose.querySelectorAll('.hyphens-none')].map((token) =>
      token.innerHTML.replaceAll('<wbr class="sm:hidden">', '').split('<wbr>'));
    expect(tokens).toEqual([
      ['/#/', 's/', '19d66300-', 'df3e-', '459b-', 'ad35-', 'e157d1d2f46a)'],
      ['src/', 'typography.', 'test.ts,'],
    ]);
    // Only a phone also breaks inside a long part.
    expect(prose.innerHTML).toContain('e157<wbr class="sm:hidden">d1d2<wbr class="sm:hidden">f46a)');
    expect(prose.textContent).toBe(text);
    await settle();
    expect(prose.textContent).toBe(text);
  });

  // Regression, user report: a URL split across lines showed the whole address twice.
  it('shows a split URL once', async () => {
    width = 160;
    wordBreak = 'break-all';
    const text = 'Vite runs on http://127.0.0.1:15273 for this check.';
    const view = render(<Markdown>{text}</Markdown>);
    await settle();
    const parts = view.getAllByRole('link');
    // The column holds 20 letters: one more would wrap inside its line and open a hole.
    expect(parts.map((part) => part.textContent)).toEqual(['http://127.0.0.1:152', '73']);
    expect(parts.map((part) => part.querySelectorAll('svg').length)).toEqual([1, 0]);
    expect(view.getByRole('paragraph').textContent).toBe(text);
  });

  it('keeps native lines when the risky token opens no wide gap', async () => {
    width = 400;
    const view = render(<Markdown>{coded}</Markdown>);
    await settle();
    expect(view.getByRole('paragraph')).not.toHaveAttribute('data-justified-lines');
    expect(reads).toHaveBeenCalled();
  });

  it('keeps native text when it is disabled or cannot be measured', async () => {
    const disabled = render(<JustifiedProse enabled={false}>{coded}</JustifiedProse>);
    await settle();
    expect(disabled.getByRole('paragraph')).not.toHaveAttribute('data-justified-lines');
    expect(reads).not.toHaveBeenCalled();
    disabled.unmount();
    reads.mockImplementation(() => []);
    const view = render(<Markdown>{coded}</Markdown>);
    await settle();
    const prose = view.getByRole('paragraph');
    expect(prose).not.toHaveAttribute('data-justified-lines');
    expect(prose.textContent).toBe(codedText);
  });

  it('keeps its lines when a parent repeats the same prose with new elements', async () => {
    const view = render(<Markdown>{coded}</Markdown>);
    await settle();
    const line = view.getByRole('paragraph').firstElementChild;
    const before = reads.mock.calls.length;
    view.rerender(<Markdown>{coded}</Markdown>);
    await settle();
    expect(view.getByRole('paragraph').firstElementChild).toBe(line);
    expect(reads.mock.calls.length).toBe(before);
  });

  it('reads streamed text again and shows it at once', async () => {
    const view = render(<Markdown>{coded}</Markdown>);
    await settle();
    const streamed = `${coded} More words arrive while the answer streams.`;
    view.rerender(<Markdown>{streamed}</Markdown>);
    await settle();
    const prose = view.getByRole('paragraph');
    expect(prose.textContent).toBe(streamed.replaceAll('`', ''));
    expect(endings(prose)[0]).toBe('start');
  });

  it('leaves the observed box intact until the frame after a resize', async () => {
    const view = render(<Markdown>{coded}</Markdown>);
    await settle();
    const prose = view.getByRole('paragraph');
    const line = prose.firstChild;
    const measured = reads.mock.calls.length;
    width = 400;
    delivered(prose);
    delivered(prose);
    expect(prose.firstChild).toBe(line);
    expect(reads.mock.calls.length).toBe(measured);
    await frame();
    expect(prose).not.toHaveAttribute('data-justified-lines');
    expect(reads.mock.calls.length).toBeGreaterThan(measured);
  });

  it('reads one step of its column again and returns to native lines that read well', async () => {
    const view = render(<Markdown>{coded}</Markdown>);
    await settle();
    const prose = view.getByRole('paragraph');
    // The first delivery reports the width that the placement already read.
    delivered(prose);
    expect(prose).toHaveAttribute('data-justified-lines');
    width = 400;
    delivered(prose);
    await frame();
    expect(prose).not.toHaveAttribute('data-justified-lines');
    width = 240;
    await frame(100);
    delivered(prose);
    await frame();
    expect(endings(prose)).toEqual(['start', 'justify', 'justify', 'start']);
  });

  it('does not count an already measured theme inset as a second resize', async () => {
    const view = render(<Markdown>{coded}</Markdown>);
    await settle();
    const prose = view.getByRole('paragraph');
    delivered(prose);
    width = 400;
    const root = document.documentElement.style;
    try {
      root.setProperty('--edge', '16px');
      await settle();
      await frame();
      delivered(prose);
      // The next width is a single step, not a drag.
      width = 240;
      delivered(prose);
      await frame();
      expect(endings(prose)).toEqual(['start', 'justify', 'justify', 'start']);
    } finally {
      root.removeProperty('--edge');
    }
  });

  it('rides native lines while its column moves and reads them where it rests', async () => {
    // Keep the two frames inside the drag interval even on a busy runner.
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'performance'] });
    const view = render(<Markdown>{coded}</Markdown>);
    await settle();
    const prose = view.getByRole('paragraph');
    delivered(prose);
    width = 400;
    delivered(prose);
    await act(() => vi.advanceTimersByTimeAsync(16));
    width = 240;
    delivered(prose);
    await act(() => vi.advanceTimersByTimeAsync(16));
    expect(prose).not.toHaveAttribute('data-justified-lines');
    await act(() => vi.advanceTimersByTimeAsync(120));
    expect(endings(prose)).toEqual(['start', 'justify', 'justify', 'start']);
  });

  it('keeps the lines a selection covers until the selection clears', async () => {
    const view = render(<Markdown>{coded}</Markdown>);
    await settle();
    const prose = view.getByRole('paragraph');
    delivered(prose);
    const range = document.createRange();
    // A reader's selection runs across the paragraph, as jsdom's `containsNode` requires.
    range.setStartBefore(prose);
    range.setEndAfter(prose);
    window.getSelection()!.addRange(range);
    const markup = prose.innerHTML;
    width = 400;
    delivered(prose);
    await frame();
    expect(prose.innerHTML).toBe(markup);
    expect(window.getSelection()!.toString()).toBe(codedText);
    window.getSelection()!.removeAllRanges();
    act(() => {
      document.dispatchEvent(new Event('selectionchange'));
    });
    await frame();
    expect(prose).not.toHaveAttribute('data-justified-lines');
  });

  it('measures a new transcript font even when the column width stays fixed', async () => {
    render(<Markdown>{coded}</Markdown>);
    await settle();
    const before = reads.mock.calls.length;
    const root = document.documentElement.style;
    try {
      root.setProperty('--font-app', 'serif');
      await settle();
      await frame();
      expect(reads.mock.calls.length).toBeGreaterThan(before);
    } finally {
      root.removeProperty('--font-app');
    }
  });

  it('reads its lines again after fonts load', async () => {
    const view = render(<Markdown>{coded}</Markdown>);
    await settle();
    const before = reads.mock.calls.length;
    act(() => {
      fonts.dispatchEvent(new Event('loadingdone'));
    });
    await frame();
    expect(reads.mock.calls.length).toBeGreaterThan(before);
    expect(view.getByRole('paragraph')).toHaveAttribute('data-justified-lines');
  });

  it('checks a window resize at once, and a window drag once where it comes to rest', async () => {
    // A busy runner can turn a real 16 ms timeout into the end of the drag.
    vi.useFakeTimers({ toFake: ['setTimeout', 'clearTimeout', 'performance'] });
    const advance = (ms: number) => act(() => vi.advanceTimersByTimeAsync(ms));
    render(<Markdown>{coded}</Markdown>);
    await settle();
    const resized = () =>
      act(() => {
        window.dispatchEvent(new Event('resize'));
      });
    // A zoom changes the lines before the box observer reports anything.
    width = 400;
    let before = reads.mock.calls.length;
    resized();
    await advance(0);
    expect(reads.mock.calls.length).toBeGreaterThan(before);
    await advance(100);
    // The drag starts as a single resize, then goes on.
    width -= 10;
    resized();
    await advance(16);
    before = reads.mock.calls.length;
    for (let step = 0; step < 6; step++) {
      width -= 10;
      resized();
      await advance(16);
    }
    expect(reads.mock.calls.length).toBe(before);
    await advance(100);
    expect(reads.mock.calls.length).toBeGreaterThan(before);
  });

  it('releases its observer on unmount', async () => {
    const view = render(<Markdown>{coded}</Markdown>);
    await settle();
    view.unmount();
    expect(disconnect).toHaveBeenCalled();
  });
});

describe('request and Markdown prose', () => {
  it('justifies requests and answers on phones and caps gaps per line', async () => {
    vi.stubGlobal('matchMedia', (query: string) => ({
      matches: query === '(width < 40rem)', addEventListener: vi.fn(), removeEventListener: vi.fn(),
    }));
    const view = render(<><UserMessage>{paragraph}</UserMessage><Markdown>{coded}</Markdown></>);
    await settle();
    const [request, answer] = view.getAllByRole('paragraph');
    expect(request).toHaveClass('text-justify');
    expect(answer).toHaveClass('text-justify');
    expect(endings(answer)).toEqual(['start', 'justify', 'justify', 'start']);
    expect(answer.querySelector('code')).toHaveClass('wrap-break-word');
  });

  it('keeps tabs and indented commands left-aligned', async () => {
    const text = `${paragraph}
  git  status
git\tstatus`;
    const view = render(<UserMessage>{text}</UserMessage>);
    await settle();
    const lines = [...view.container.querySelectorAll('article p')];
    for (const line of lines.slice(1)) {
      expect(line).not.toHaveAttribute('data-justified-lines');
    }
    expect(lines.map((line) => line.textContent)).toEqual(text.split('\n'));
  });

  it('keeps nested block structure and task controls native while reading child paragraphs', async () => {
    const view = render(
      <Markdown>{`- [ ] **Keep this control**\n\n- ${coded}\n\n  Another paragraph in the same item.`}</Markdown>,
    );
    await settle();
    expect(view.getByRole('checkbox')).not.toBeChecked();
    for (const item of view.getAllByRole('listitem'))
      expect(item).not.toHaveAttribute('data-justified-lines');
    const [, prose] = view.getAllByRole('paragraph');
    expect(prose).toHaveAttribute('data-justified-lines');
    expect(prose.textContent).toBe(codedText);
  });

  it('reads Markdown paragraphs and list items, but not compact results or rich hard breaks', async () => {
    const view = render(<Markdown>{`${coded}\n\n- ${coded}`}</Markdown>);
    await settle();
    expect(view.getByRole('paragraph')).toHaveAttribute('data-justified-lines');
    expect(view.getByRole('listitem')).toHaveAttribute('data-justified-lines');
    view.rerender(<Markdown nested>{coded}</Markdown>);
    await settle();
    expect(view.getByRole('paragraph')).not.toHaveAttribute('data-justified-lines');
    view.rerender(<Markdown hardBreaks>{`${coded}\nSecond line with **emphasis**.`}</Markdown>);
    await settle();
    expect(view.getByRole('paragraph')).not.toHaveAttribute('data-justified-lines');
    expect(view.container.querySelectorAll('br')).toHaveLength(1);
    expect(view.getByText('emphasis').tagName).toBe('STRONG');
  });
});
