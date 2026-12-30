// @vitest-environment jsdom
import { act, fireEvent, render } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { StepTrace, UserMessage } from './ChatContent';
import type { GatewayClient } from '@/lib/gateway';
import { storySteps, type StoryStep } from '@/test-data/steps';
import { attachmentPreview } from '@/test-wire';
import type { MessageAuthor, Step } from '@/lib/wire.generated';
import authorFixture from '../../../../../contract/fixtures/message-authors.json';

// User report 2026-12-28: with a token, each message that you sent said `Unknown author`.
it.each([
  { phone: false, isSignedIn: false, unnamed: 'You' },
  { phone: true, isSignedIn: false, unnamed: 'You' },
  { phone: false, isSignedIn: true, unnamed: 'Unknown author' },
])('names a message without an author $unnamed when the reader signed in is $isSignedIn', ({ phone, isSignedIn, unnamed }) => {
  vi.stubGlobal('matchMedia', (query: string) => ({
    matches: phone && query === '(width < 40rem)',
    addEventListener: vi.fn(), removeEventListener: vi.fn(),
  }));
  const client = { isSignedIn } as unknown as GatewayClient;
  try {
    const { container } = render(<>
      <UserMessage client={client}>An old message.</UserMessage>
      <UserMessage client={client} author={authorFixture.start.author as MessageAuthor}>{authorFixture.start.request}</UserMessage>
      <StepTrace whole client={client} steps={[authorFixture.step as Step]} />
    </>);
    expect(Array.from(container.querySelectorAll('[data-message-author]'), node => node.textContent)).toEqual([
      unnamed, 'Member 3d505643', 'Member 3d505643', unnamed,
    ]);
  } finally {
    vi.unstubAllGlobals();
  }
});


it('renders a leading command beside a paste without changing the text', () => {
  const { container, rerender } = render(<UserMessage>{'/goal check \n````vis-paste\n[Pasted:bbbbbbbbbbbb: 1 line, 4B]\ntest\n````\n now'}</UserMessage>);
  expect(container.querySelector('[data-command]')?.textContent).toBe('GOAL');
  const chips = container.querySelectorAll('[data-command], [data-paste] [data-slot="inline-button"]');
  expect(chips).toHaveLength(2);
  for (const chip of chips) {
    expect(chip).toHaveClass('inline-flex', 'h-4', 'border-transparent', 'py-(--layout-pixel)', 'items-center');
    expect(chip).not.toHaveClass('mx-(--layout-hairline)');
    expect(chip.querySelector('svg')).toHaveClass('size-(--icon-chip)');
  }
  expect(container.querySelector('[data-paste] [data-slot="inline-button"]')?.textContent).toContain('Pasted');
  rerender(<UserMessage>/goal check this</UserMessage>);
  const message = container.querySelector('[data-search-text]')!;
  expect(message.textContent).toBe('GOAL check this');
  const selection = window.getSelection()!;
  selection.selectAllChildren(message);
  const setData = vi.fn();
  fireEvent.copy(message.querySelector('[data-command]')!, { clipboardData: { setData } });
  selection.removeAllRanges();
  expect(setData).toHaveBeenCalledWith('text/plain', '/goal check this');
  expect(container.querySelector('[data-command]')).not.toBeNull();
  rerender(<UserMessage>/goal/path and /goal</UserMessage>);
  expect(container.querySelector('[data-command]')).toBeNull();
});

// User report: a sent message showed `#` and `**`, but an answer did not.
it('renders a sent message as an answer, with its chips in place', () => {
  const { container } = render(<UserMessage>{'# Plan\nRead **[Attached File: src/main.ts] now**\n- a\n- b'}</UserMessage>);
  const message = container.querySelector('[data-search-text]')!;
  expect(message.textContent).not.toMatch(/[#*]/);
  expect(message.querySelector('h1')?.textContent).toBe('Plan');
  expect(message.querySelector('strong [data-file-reference]')?.textContent).toBe('main.ts');
  expect([...message.querySelectorAll('li')].map((item) => item.textContent?.trim())).toEqual(['a', 'b']);
});

it('shows files inline beside a command and a folded paste', () => {
  const { container } = render(<UserMessage>{'/goal check [Attached File: src/main.ts] and [Attached File: docs/my file.md]\n````vis-paste\n[Pasted:bbbbbbbbbbbb: 1 line, 4B]\ntest\n````\n now'}</UserMessage>);
  expect(container.querySelector('[data-command]')).not.toBeNull();
  expect(Array.from(container.querySelectorAll('[data-file-reference]'), node => node.textContent)).toEqual(['main.ts', 'my file.md']);
  expect(container.querySelector('[data-file-reference]')).toHaveClass('h-4', 'border-transparent', 'align-top');
  expect(container.querySelector('[data-paste]')).not.toBeNull();
});

// A queued message the human sent with `→` (PLAN-queue-send-now, Task 4) lands at the
// start of a step. The trace paints it like a `You` request with `(from queue)` in its header (#330),
// on both the live bubble and the replayed transcript.
describe('a queued message delivered into the turn', () => {
  const iterations: StoryStep[] = [
    { position: 1, thinking: 'Reading the failing test.', assistant_prose: 'I read the test.' },
    {
      position: 2,
      user_input: [{ queued_turn_id: 'q-1', request: 'Also check the lint config.' }],
      thinking: 'Checking the lint config too.',
    },
  ];

  const bands = (container: HTMLElement) =>
    Array.from(container.querySelectorAll('[data-transcript-user-input]'));

  // User request: `(from queue) | 11:45` at the right end, on a light tint, with one gap to each neighbour.
  it('says (from queue) and a rule before the time that the message reached the turn', () => {
    const started_at = new Date(2026, 0, 5, 11, 45).getTime();
    const { container, rerender } = render(<StepTrace steps={storySteps([{ ...iterations[1], started_at }])} whole />);
    const stamp = () => bands(container)[0].querySelector('[data-queued-stamp]')!;
    expect(stamp()).toHaveClass('ml-auto');
    expect(stamp().textContent).toMatch(/^\(from queue\)\s*11:45/);
    expect(stamp().querySelector('[data-queue-rule]')).toBeInTheDocument();
    // The space above the header and below the text is the same.
    expect(bands(container)[0]).toHaveClass('bg-queued-surface', 'queued-gaps', 'py-(--layout-sm)');
    expect(bands(container)[0].className).not.toMatch(/(^| )(striped-ends|bg-code|m[tby]-)/);
    expect(bands(container)[0].firstElementChild).toHaveClass('transcript-row-height');
    expect(bands(container)[0]).not.toHaveTextContent(/sent now|iter/);
    // A step from an old store can lack its time.
    rerender(<StepTrace steps={storySteps([iterations[1]])} whole />);
    expect(stamp().textContent).toBe('(from queue)');
    expect(stamp().querySelector('[data-queue-rule]')).toBeNull();
  });

  // User report: only a normal message had a copy button, and its header was higher, so the text began lower.
  it('has the header of a normal message, with a copy button as large as the icons of the footer', async () => {
    const writeText = vi.fn(() => Promise.resolve());
    vi.stubGlobal('navigator', Object.assign(Object.create(navigator), { clipboard: { writeText } }));
    try {
      const { container } = render(<>
        <UserMessage>Fix the slider.</UserMessage>
        <StepTrace whole steps={storySteps([{ position: 2, user_input: [
          { queued_turn_id: 'q-1', request: 'First.' }, { queued_turn_id: 'q-2', request: 'Second.' },
        ] }])} />
      </>);
      const sent = container.querySelector('[data-transcript-message]')!.firstElementChild!;
      const queued = bands(container)[0].firstElementChild!;
      expect(queued.className).toBe(sent.className);
      expect(sent).toHaveClass('transcript-row-height', 'mb-(--layout-sm)');
      const copies = [sent, queued].map((header) => header.querySelector('[data-slot="copy-button"]')!);
      for (const copy of copies) expect(copy).toHaveClass('[&_svg]:size-(--icon-mark)');
      await act(async () => { fireEvent.click(copies[1]); });
      expect(writeText).toHaveBeenCalledExactlyOnceWith('First.\n\nSecond.');
    } finally {
      vi.unstubAllGlobals();
    }
  });

  it('paints the message above the reasoning of the step it reached', () => {
    const { container } = render(<StepTrace steps={storySteps(iterations)} whole />);

    const [band] = bands(container);
    // User report: `You` sat on its own row below `Queued`; it leads the header row.
    expect(band).toHaveClass('bg-queued-surface', 'rounded-none', 'bleed-band');
    expect(band?.firstElementChild).toHaveTextContent(/^You\(from queue\)$/);
    expect(band?.querySelectorAll('[data-message-author]')).toHaveLength(1);
    expect(band?.querySelectorAll(':scope > div')).toHaveLength(2);
    expect(band?.textContent).toContain('Also check the lint config.');
    // The reasoning sits in the digest of the step, below the message.
    expect(container.textContent?.split('Checking the lint config too.')).toHaveLength(2);
    const digests = container.querySelectorAll('[data-step-digest]');
    fireEvent.click(digests[digests.length - 1]);
    const text = container.textContent ?? '';
    expect(text.indexOf('Also check the lint config.')).toBeLessThan(text.indexOf('Checking the lint config too.'));
    expect(text.indexOf('Also check the lint config.')).toBeLessThan(text.lastIndexOf('Thinking'));
    expect(text.indexOf('I read the test.')).toBeLessThan(text.indexOf('Also check the lint'));
  });

  it('prefers the paste-collapsed text and names the images that came along', () => {
    const { container } = render(
      <StepTrace
        steps={storySteps([
          {
            position: 2,
            user_input: [
              {
                queued_turn_id: 'q1',
                request: 'Compare with this\n```\nraw paste\n```',
                display_request: 'Compare with this [paste 3 lines]',
                attachment_previews: [attachmentPreview({ filename: 'shot.png', media_type: 'image/png' })],
              },
            ],
          },
        ])}
        whole
      />,
    );

    const [band] = bands(container);
    expect(band?.textContent).toContain('Compare with this [paste 3 lines]');
    expect(band?.textContent).not.toContain('raw paste');
    expect(band?.textContent).toContain('Image');
    expect(band?.querySelector('[data-image] [data-slot="inline-button"]')).not.toHaveClass('mx-(--layout-hairline)');
    expect(band?.querySelector('[data-image] [data-slot="inline-button"]')).toHaveClass('h-4', 'border-transparent', 'align-top');
  });

  // User report: a paste sent with `→` showed its raw ````vis-paste fence in the band.
  it('folds a pasted block into a chip in the line of the request', () => {
    const paste = 'The run_tests interpreter lacks the SDK.';
    const { container } = render(
      <StepTrace
        steps={storySteps([
          {
            position: 39,
            user_input: [
              {
                queued_turn_id: 'q1',
                request: `${paste}\n PIN THE SDK!`,
                display_request: ['', '````vis-paste', '[Pasted:aaaaaaaaaaaa: 1 line, 40B]', paste, '````', ' PIN THE SDK!'].join('\n'),
              },
            ],
          },
        ])}
        whole
      />,
    );

    const [band] = bands(container);
    expect(band?.textContent).not.toContain('````');
    expect(band?.textContent).not.toContain('vis-paste');
    expect(band?.querySelector('details')).toBeNull();
    const chip = band?.querySelector('[data-paste] [data-slot="inline-button"]');
    expect(chip?.textContent).toBe('Pasted');
    expect(chip?.querySelector('button')?.getAttribute('aria-expanded')).toBe('false');
    expect(band?.querySelector('[data-paste] code')?.textContent).toBe(paste);
    expect(band?.textContent).toContain('PIN THE SDK!');
  });

  // User report: the paste was a full-width block that tore it out of the sentence.
  it('keeps the final newline for copying without adding a blank row to the paste panel', () => {
    const paste = 'Problem: crash\nActual: blank window\n';
    const { container } = render(
      <StepTrace
        steps={storySteps([
          {
            position: 4,
            user_input: [
              {
                queued_turn_id: 'q1',
                request: `See ${paste} then fix it`,
                display_request: ['See ', '````vis-paste', '[Pasted:aaaaaaaaaaaa: 2 lines, 36B]', paste, '````', ' then fix it'].join('\n'),
              },
            ],
          },
        ])}
        whole
      />,
    );

    const chip = bands(container)[0]?.querySelector('[data-paste]') as HTMLElement;
    // The chip and the words around it share one line: no row element around the chip.
    expect(chip.parentElement?.textContent).toContain('See Pasted');
    expect(chip.parentElement?.querySelectorAll('p')).toHaveLength(0);
    fireEvent.click(chip.querySelector('[data-slot="inline-button"]') as HTMLElement);
    const panel = document.body.querySelector('[data-slot="popover-content"]') as HTMLElement;
    expect(panel.getAttribute('aria-label')).toBe('Pasted');
    // No header and no copy: the chip names the paste, and close is the one control.
    expect(panel.textContent).not.toContain('Pasted');
    expect(panel.querySelector('[data-slot="copy-button"]')).toBeNull();
    expect(panel.querySelector('[data-slot="close-button"]')).toHaveClass('right-(--layout-gutter)', 'top-(--layout-gutter)');
    const lines = Array.from(panel.querySelectorAll('[data-paste-body] > :not(:has([data-slot]))'), (line) => line.textContent);
    expect(chip.querySelector('code')?.textContent).toBe(paste);
    expect(lines).toEqual(['Problem: crash', 'Actual: blank window']);
    fireEvent.keyDown(panel, { key: 'Escape' });
    expect(document.body.querySelector('[data-slot="popover-content"]')).toBeNull();
  });

  // User report: copying a sent message copied `[Pasted:aaaaaaaaaaaa: ...]`, not the pasted text.
  it('copies the pasted text in place of the chip', () => {
    const paste = 'The run_tests interpreter lacks the SDK.\nSecond line.';
    const { container } = render(
      <StepTrace
        steps={storySteps([
          {
            position: 39,
            user_input: [
              {
                queued_turn_id: 'q1',
                request: `Look:${paste} PIN THE SDK!`,
                display_request: ['Look:', '````vis-paste', '[Pasted:aaaaaaaaaaaa: 2 lines, 53B]', paste, '````', ' PIN THE SDK!'].join('\n'),
              },
            ],
          },
        ])}
        whole
      />,
    );

    const chip = bands(container)[0]?.querySelector('[data-paste]');
    const bubble = chip?.parentElement?.parentElement as HTMLElement;
    const range = document.createRange();
    range.selectNodeContents(bubble);
    window.getSelection()?.removeAllRanges();
    window.getSelection()?.addRange(range);
    const setData = vi.fn();
    fireEvent.copy(bubble.querySelector('[data-paste] [data-slot="inline-button"]') as HTMLElement, { clipboardData: { setData } });

    // The chip sits inline, so the copy keeps the paste in the sentence it was typed in.
    expect(setData).toHaveBeenCalledWith('text/plain', `Look:${paste} PIN THE SDK!`);
  });

  it('copies the whole paste from a selection of its chip', () => {
    const paste = 'first line\nsecond line';
    const { container } = render(
      <StepTrace
        steps={storySteps([
          {
            position: 3,
            user_input: [
              {
                queued_turn_id: 'q1',
                request: paste,
                display_request: ['````vis-paste', '[Pasted:aaaaaaaaaaaa: 2 lines, 22B]', paste, '````'].join('\n'),
              },
            ],
          },
        ])}
        whole
      />,
    );

    const chip = bands(container)[0]?.querySelector('[data-paste] [data-slot="inline-button"]') as HTMLElement;
    const label = Array.from(chip.childNodes).find((node) => node.nodeType === Node.TEXT_NODE)!;
    const range = document.createRange();
    range.setStart(label, 1);
    range.setEnd(label, label.textContent!.length - 1);
    window.getSelection()?.removeAllRanges();
    window.getSelection()?.addRange(range);
    const setData = vi.fn();
    fireEvent.copy(chip, { clipboardData: { setData } });
    expect(setData).toHaveBeenCalledWith('text/plain', paste);
  });

  describe('with the pictures it carried', () => {
    afterEach(() => {
      vi.useRealTimers();
    });

    const sent: StoryStep[] = [
      {
        position: 2,
        user_input: [
          {
            queued_turn_id: 'q-1',
            request: 'Compare with this.',
            attachment_previews: [attachmentPreview({ filename: 'shot.png', media_type: 'image/png' })],
          },
        ],
      },
    ];
    const shot = {
      id: 'a-1',
      code: 'user',
      filename: 'shot.png',
      media_type: 'image/png',
      // A 390×844 PNG header: a tall phone screenshot.
      base64: 'iVBORw0KGgoAAAANSUhEUgAAAYYAAANMCAYAAAA=',
    };
    const settle = (ms: number) =>
      act(async () => {
        await vi.advanceTimersByTimeAsync(ms);
      });

    // User report: the band showed `[IMAGE:aaaaaaaaaaaa]` as text, then the chip once the bytes came.
    it('draws the marker as its chip before the bytes come', async () => {
      const fetchTurnAttachments = vi.fn(() => new Promise<never>(() => {}));
      const client = { fetchTurnAttachments } as unknown as GatewayClient;
      const marked: StoryStep[] = [
        {
          position: 2,
          user_input: [
            {
              queued_turn_id: 'q-2',
              request: '[IMAGE:aaaaaaaaaaaa] look',
              attachment_previews: [attachmentPreview({ filename: 'shot.png', media_type: 'image/png', reference: '[IMAGE:aaaaaaaaaaaa]' })],
            },
          ],
        },
      ];
      const { container } = render(<StepTrace steps={storySteps(marked)} client={client} sid="s-1" whole />);
      const [band] = bands(container);
      expect(band?.textContent).not.toContain('[IMAGE:aaaaaaaaaaaa]');
      expect(band?.querySelectorAll('[data-image]')).toHaveLength(1);
      expect(band?.querySelector('[data-image]')?.textContent).toBe('Image');
    });

    it('paints the stored pictures and asks again while the step stores them', async () => {
      vi.useFakeTimers();
      const fetchTurnAttachments = vi.fn().mockResolvedValueOnce([]).mockResolvedValue([shot]);
      const client = { fetchTurnAttachments } as unknown as GatewayClient;
      const { container } = render(<StepTrace steps={storySteps(sent)} client={client} sid="s-1" whole />);

      await settle(0);
      const [band] = bands(container);
      expect(band?.querySelector('[data-image]')?.textContent).toBe('Image');
      expect(band?.querySelector('img')).toBeNull();

      await settle(1000);
      expect(fetchTurnAttachments).toHaveBeenCalledTimes(2);
      expect(fetchTurnAttachments).toHaveBeenCalledWith('s-1', 'q-1', expect.any(AbortSignal));
      // User request: the human saw the picture they sent. It stays a chip in the line,
      // and the chip opens the stored picture.
      expect(band?.querySelector('img')).toBeNull();
      const chip = band?.querySelector('[data-image] [data-slot="inline-button"]') as HTMLElement;
      fireEvent.pointerEnter(chip, { pointerType: 'mouse' });
      await settle(300);
      expect(document.body.querySelector('[data-image-body] img')).not.toBeNull();
      expect(document.body.querySelector('[aria-modal="true"]')).toBeNull();
      fireEvent.click(chip);
      const panel = document.body.querySelector('dialog[open][aria-modal="true"]') as HTMLElement;
      expect(document.body.querySelector('[data-image-body]')).toBeNull();
      expect(panel.querySelector('img')?.getAttribute('src')).toBe('data:image/png;base64,iVBORw0KGgoAAAANSUhEUgAAAYYAAANMCAYAAAA=');
      fireEvent.keyDown(panel, { key: 'Escape' });
    });

    it('keeps the chips when the gateway has no pictures', async () => {
      vi.useFakeTimers();
      const fetchTurnAttachments = vi.fn().mockResolvedValue([]);
      const client = { fetchTurnAttachments } as unknown as GatewayClient;
      const { container } = render(<StepTrace steps={storySteps(sent)} client={client} sid="s-1" whole />);

      await settle(10_000);
      expect(fetchTurnAttachments).toHaveBeenCalledTimes(4);
      expect(bands(container)[0]?.querySelector('[data-image]')?.textContent).toBe('Image');
    });
  });
});
