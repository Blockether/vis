// @vitest-environment jsdom
import { act, fireEvent, render, waitFor, within } from '@testing-library/react';
import { renderToStaticMarkup } from 'react-dom/server';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import {
  AssistantMessage,
  ContentBlockView,
  ErrorBlockCard,
  AttachmentRail,
  StepTrace,
  SpeechBlock,
  UserMessage,
} from './ChatContent';
import { Markdown } from '@/components/Markdown/Markdown';
import { ProviderSettingsContext } from './chat-content';
import { openStepsMarkup, renderOpenSteps } from './trace-harness';
import { ArtifactLinkContext } from '@/lib/artifact-links';
import type { GatewayClient } from '@/lib/gateway';
import { speechOutput } from '@/lib/speech';
import type { ActivityProjection, ActivityRow, IterationAttachment, StepBlock } from '@/lib/wire.generated';
import type { HeldTurn } from '@/lib/types';
import { storySteps, storyTrace } from '@/test-data/steps';
import { iterationAttachment } from '@/test-wire';

/**
 * Visible text of a rendered chunk: tags out, entities back. A tag ends outside its
 * quoted attributes, because DOM markup keeps the `>` of a class such as `[&>*]:mt-0`.
 */
const text = (html: string) =>
  html
    .replace(/<(?:[^>"']|"[^"]*"|'[^']*')*>/g, '')
    .replace(/&quot;/g, '"')
    .replace(/&#x27;/g, "'")
    .replace(/&gt;/g, '>')
    .replace(/&lt;/g, '<')
    .replace(/&amp;/g, '&');

/** One entry per PAINTED code row — the code block gives every line its own div. */
const codeRows = (html: string) =>
  (html.match(/<div class="flex whitespace-pre-wrap[^"]*">.*?<\/div>/g) ?? []).map(text);

/**
 * What a step's row says to a screen reader and not to the eye: the ring on the
 * thread carries the state visually, so the word for it lives here alone.
 */
const announcedStates = (root: HTMLElement) =>
  [...root.querySelectorAll('.sr-only')].map((node) =>
    (node.textContent ?? '').replace(/:\s*$/, ''),
  );
const count = (html: string, pattern: RegExp) => (html.match(pattern) ?? []).length;

// User report: a progress note showed a colon before its first word.
it.each([':', '&'])('removes a leading %s from progress notes', (prefix) => {
  const note = "I'll check R&D at 10:30.";
  const view = render(<StepTrace steps={storySteps([{ assistant_prose: prefix + note }])} />);
  expect(view.container.textContent).toContain(note);
  expect(view.container.textContent).not.toContain(prefix + note);
});

// Regression, user screenshot: code blocks used a wide Copy label instead of an icon.
describe('authentication error recovery', () => {
  it('opens the failed provider from Sign in and leaves server errors without a login action', () => {
    const manage = vi.fn();
    const block = { id: 'auth-failure', type: 'error' as const, code: 'provider_auth', kind: 'auth', provider: 'anthropic-coding-plan', message: 'Token revoked' };
    const view = render(
      <ProviderSettingsContext.Provider value={manage}>
        <ErrorBlockCard block={block} />
      </ProviderSettingsContext.Provider>,
    );
    // User choice: a red band to the column edges, like the band of a request. It has no strips.
    const card = view.getByRole('alert');
    expect(card).toHaveClass('bleed-band', 'bg-err-surface', 'type-answer');
    expect(card.className).not.toMatch(/\bborder|warn/);
    expect(card.querySelector('.border-t')).toBeNull();
    // User request: no Diagnostics toggle. The provider and the code show at once on one quiet line.
    expect(view.queryByRole('button', { name: 'Diagnostics' })).toBeNull();
    expect(view.getByText('anthropic-coding-plan · provider_auth')).toHaveClass('text-dialog-hint');
    expect(card).toHaveClass('mt-(--layout-sm)');
    // User request: no warning icon.
    expect(card.querySelector('svg')).toBeNull();
    fireEvent.click(view.getByRole('button', { name: 'Sign in' }));
    expect(manage).toHaveBeenCalledExactlyOnceWith('anthropic-coding-plan');
    view.rerender(
      <ProviderSettingsContext.Provider value={manage}>
        <ErrorBlockCard block={{ ...block, kind: 'gateway-unavailable' }} />
      </ProviderSettingsContext.Provider>,
    );
    expect(view.queryByRole('button', { name: 'Sign in' })).toBeNull();
  });

  // User request: the title only translates the error code, so the code alone names the failure.
  it('shows the explanation without the title and falls back to the title', () => {
    const block = {
      id: 'f', type: 'error' as const, code: 'provider_rate_limited', title: 'Provider rate limited',
      message: 'Raw message', provider: 'anthropic', status: 429, request_id: 'req_1',
    };
    const view = render(<ErrorBlockCard block={{ ...block, explanation: 'Try again later.' }} />);
    expect(view.getByText('Try again later.')).toBeVisible();
    expect(view.queryByText('Provider rate limited')).toBeNull();
    expect(view.queryByRole('heading')).toBeNull();
    // A screen reader still hears what the red says.
    expect(view.getByRole('alert')).toHaveAccessibleName('Provider rate limited');
    expect(view.getByText('anthropic · HTTP 429 · Request req_1 · provider_rate_limited')).toBeVisible();
    view.rerender(<ErrorBlockCard block={block} />);
    expect(view.getByText('Provider rate limited')).toBeVisible();
  });

  it.each([
    ["The 'gpt-6.3-astra' model is not supported when using Codex with a ChatGPT account.", "GPT-6.3 Astra isn't available in Codex with your ChatGPT account."],
    ['This model is not available on your ChatGPT Plus plan.', "GPT-6.3 Astra isn't available on your ChatGPT Plus plan."],
    ['Model unavailable. Check your plan.', 'GPT-6.3 Astra is unavailable through OpenAI Codex.'],
  ])('only names account restrictions confirmed by %s', (explanation, expected) => {
    const route = { provider: 'openai-codex', model: 'gpt-6.3-astra' };
    const block = { id: 'f', type: 'error' as const, code: 'provider_model_unavailable', message: 'Failed', explanation };
    const view = render(<ErrorBlockCard block={block} route={route} />);
    expect(view.getByRole('alert').textContent).toBe(expected);
  });

  it('explains an unavailable model without exposing its code or a redundant hint', () => {
    const block = { id: 'f', type: 'error' as const, title: 'Failed', message: 'Failed', next_step: 'Try this.' };
    const view = render(<ErrorBlockCard block={{ ...block, code: 'provider_model_unavailable' }} />);
    expect(view.getByRole('alert')).toHaveTextContent(/^This model is unavailable for the selected provider\.$/);
    view.rerender(<ErrorBlockCard block={{ ...block, code: 'provider_auth' }} />);
    expect(view.getByText('Try this.')).toBeVisible();
  });
});

it('copies a sent message with both closed pastes in reading order without a selection', async () => {
  const writeText = vi.fn().mockResolvedValue(undefined);
  vi.stubGlobal('navigator', { ...navigator, clipboard: { writeText } });
  const message = [
    '````vis-paste', '[Pasted:bbbbbbbbbbbb: 1 line, 5B]', 'start', '````',
    ' keep going ',
    '````vis-paste', '[Pasted:aaaaaaaaaaaa: 2 lines, 7B]', 'the\nend', '````',
  ].join('\n');
  const view = render(<UserMessage>{message}</UserMessage>);
  try {
    fireEvent.click(view.getByRole('button', { name: 'Copy message' }));
    await waitFor(() => expect(writeText).toHaveBeenCalledExactlyOnceWith('start keep going the\nend'));
  } finally {
    view.unmount();
    vi.unstubAllGlobals();
  }
});

// User request 2026-12-18: copy and fork crowded the header in bold capitals. They are icons under the answer.
// User report 2026-12-18: a lone copy row under a short request was mostly margin. It sits in the request header.
// User report 2026-12-18: copy by the time stamp sat far from the message. It stands right after `You`.
it('puts copy in the request header and copy and fork icons under the answer', async () => {
  const writeText = vi.fn().mockResolvedValue(undefined);
  vi.stubGlobal('navigator', { ...navigator, clipboard: { writeText } });
  const view = render(<>
    <UserMessage position={28}>Question</UserMessage>
    <AssistantMessage turn={{ turn_id: 't28', ...storyTrace(), position: 28, content: [
      { id: 'a', type: 'prose', markdown: '**Answer**' },
      { id: 'b', type: 'conversation', phase: 'answer', text: 'Done.' },
    ] }} onFork={vi.fn()} />
  </>);
  try {
    const [request, answer] = view.container.querySelectorAll('article[data-transcript-message]');
    const requestHeader = request.firstElementChild as HTMLElement;
    expect(request.querySelectorAll('[data-message-actions]')).toHaveLength(1);
    expect(requestHeader).toHaveTextContent(/^YouT28/);
    expect(answer.firstElementChild).toHaveTextContent(/^VisT28/);
    // User report: the band indented its text. It bleeds to the column edge, so its text keeps the line of the answer.
    expect(request).toHaveClass('bg-you-message', 'rounded-none', 'bleed-band');
    expect(request).not.toHaveClass('border');
    // The answer can skip its paint, which clips at its box: that box reaches the same edge.
    expect(answer).toHaveClass('bleed');
    expect(answer).not.toHaveClass('w-full');
    expect(request.querySelector('[data-search-text]')!.className).not.toMatch(/ml-auto|rounded-2xl|max-w-\[85%/);
    expect(answer.firstElementChild).toHaveClass('justify-start');
    expect(answer.firstElementChild!.querySelector('.ml-auto')).toHaveTextContent('T28');
    const requestActions = requestHeader.querySelector('[data-message-actions]') as HTMLElement;
    expect(requestHeader).toHaveClass('justify-start');
    expect(requestActions.previousElementSibling).toHaveTextContent('You');
    expect(requestActions.nextElementSibling).toHaveClass('ml-auto');
    expect(requestActions.nextElementSibling).toHaveTextContent('T28');
    expect(request.lastElementChild!.querySelector('[data-message-actions]')).toBeNull();
    fireEvent.click(within(requestHeader).getByRole('button', { name: 'Copy message' }));

    // User report 2026-12-18: `You` and `Vis` were a size off the footer. Both headers take its size and line height.
    const footer = answer.querySelector('footer');
    for (const header of [requestHeader, answer.firstElementChild as HTMLElement]) {
      expect(header).toHaveClass('face-app', 'type-turn-meta');
      if (footer) expect(footer).toHaveClass('face-app', 'type-turn-meta');
    }
    expect(requestActions).toHaveClass('icon-row');

    const answerHeader = answer.firstElementChild as HTMLElement;
    expect(within(answerHeader).queryAllByRole('button', { name: /Copy message|Fork from this turn/ })).toEqual([]);
    const actions = answer.querySelector('[data-message-actions]') as HTMLElement;
    expect(actions).toHaveTextContent(/^$/);
    // User request 2026-12-18 (variant E): the footer hugs its answer and the next request stands apart.
    expect(actions.parentElement).toHaveClass('mt-(--layout-sm)');
    // User report: on a phone the headers, their gaps and the text were too big.
    // User request: the gap above a request equals the smaller gap above its reply.
    expect(request).toHaveClass('mt-(--layout-lg)');
    expect(request).not.toHaveClass('mouse:mt-(--layout-double-line)');
    // User request: text, thinking and an error card start at the same distance from the header, 8px.
    expect(requestHeader).toHaveClass('transcript-row-height', 'mb-(--layout-sm)');
    expect(answerHeader).toHaveClass('transcript-row-height', 'mb-(--layout-sm)');
    expect(actions.parentElement).toHaveClass('transcript-row-height');
    expect(requestHeader).not.toHaveClass('mouse:min-h-7');
    expect(request.querySelector('[data-search-text]')).toHaveClass('type-request');
    expect(answer.querySelector('.bg-answer')).toHaveClass('type-answer');
    fireEvent.click(within(actions).getByRole('button', { name: 'Copy message' }));
    await waitFor(() => expect(writeText.mock.calls).toEqual([['Question'], ['**Answer**\n\nDone.']]));
  } finally {
    view.unmount();
    vi.unstubAllGlobals();
  }
});

describe('thinking band', () => {
  const band = (text: string) => <ContentBlockView block={{ id: 'thought', type: 'reasoning', text }} />;

  // User report (screenshot): THINKING had a blank line between every sentence and a loud label.
  it('keeps paragraphs tight under a quiet label', () => {
    const view = render(band('First thought.\n\nSecond thought.'));
    expect(view.getByText('First thought.').closest('.slant-aside')).toHaveClass('[&>div>p]:my-(--layout-xs)');
    expect(view.getByText('THINKING')).toHaveClass('text-dialog-hint');
  });

  // Regression, live reasoning scroll jump: only the session screen owner corrects the scroll.
  it('leaves the scroll position alone while it grows', () => {
    const view = render(<div data-testid="scroller">{band('one')}</div>);
    const scroller = view.getByTestId('scroller');
    scroller.scrollTop = 120;
    view.rerender(<div data-testid="scroller">{band('one\ntwo\nthree\nfour\nfive\nsix\nseven')}</div>);
    expect(scroller.scrollTop).toBe(120);
  });
});

// User report (screenshot): a result inside a step painted a darker slab under RESULT.
it('draws no ground of its own for code inside a card', () => {
  const view = render(<Markdown compact nested>{'```\nline\n```'}</Markdown>);
  expect(view.container.querySelector('pre')!.parentElement).not.toHaveClass('bg-code');
});

describe('code block copy controls', () => {
  it.each([
    ['bash', 'vis-agent python uv sync --project ./einmal --locked'],
    ['diff', '--- a/config.txt\n+++ b/config.txt\n@@ -1 +1 @@\n-before\n+after'],
  ])('copies a %s block with an icon and accessible feedback', async (language, source) => {
    const writeText = vi.fn().mockResolvedValue(undefined);
    vi.stubGlobal('navigator', { ...navigator, clipboard: { writeText } });
    const view = render(<Markdown>{`\`\`\`${language}\n${source}\n\`\`\``}</Markdown>);
    try {
      const button = view.getByRole('button', { name: 'Copy code' });
      fireEvent.click(button);
      await waitFor(() => expect(writeText).toHaveBeenCalledWith(source));
      await waitFor(() => expect(button.getAttribute('aria-label')).toBe('Copied'));
      expect(button.querySelector('svg.lucide-check')).toBeInTheDocument();
    } finally {
      view.unmount();
      vi.unstubAllGlobals();
    }
  });
});

describe('spoken transcript', () => {
  it('restarts speech at the position pressed on the wave', async () => {
    const calls: string[] = [];
    let finish: () => void = () => undefined;
    const pending = new Promise<void>((resolve) => {
      finish = resolve;
    });
    const speak = vi.spyOn(speechOutput, 'speak').mockImplementation((value) => {
      calls.push(value);
      return pending;
    });
    const stop = vi.spyOn(speechOutput, 'stop').mockImplementation(() => undefined);
    const view = render(<SpeechBlock text="one two three four five six" />);

    try {
      fireEvent.click(view.getByRole('button', { name: 'Play' }));
      expect(calls).toEqual(['one two three four five six']);

      const wave = view.getByRole('slider', { name: 'Speech position' });
      wave.getBoundingClientRect = () => ({ left: 0, width: 100 }) as unknown as DOMRect;
      fireEvent.pointerDown(wave, { clientX: 50 });

      await waitFor(() => expect(calls.at(-1)).toBe('four five six'));
      expect(stop).toHaveBeenCalled();
    } finally {
      finish();
      view.unmount();
      speak.mockRestore();
      stop.mockRestore();
    }
  });

  // Regression, user report: the live speech block unmounted during the transcript
  // handoff and its cleanup cancelled the separate voice-mode reading.
  it('does not stop voice-mode speech when a transcript block unmounts', () => {
    let voiceModeStopped = false;
    const stop = vi.spyOn(speechOutput, 'stop').mockImplementation((owner?: object) => {
      if (owner === undefined) voiceModeStopped = true;
    });
    const view = render(<SpeechBlock text="The same answer appears in the transcript." />);

    view.unmount();

    expect(stop).toHaveBeenCalledWith(expect.any(Object));
    expect(voiceModeStopped).toBe(false);
    stop.mockRestore();
  });
});

describe('Markdown thinking breaks', () => {
  // The reasoning view preserves each authored newline.
  it('keeps every authored newline as its own line', () => {
    const html = renderToStaticMarkup(
      <Markdown compact hardBreaks>
        {'**Plan**\nfirst line\nsecond line\n\nnext para'}
      </Markdown>,
    );
    expect(count(html, /<br\s*\/?>/g)).toBe(2);
    // Still real paragraphs — a blank line is a break BETWEEN blocks, not a third `<br>`.
    expect(count(html, /<p class=/g)).toBe(2);
    expect(text(html)).toContain('Plan\nfirst line\nsecond line');
    expect(text(html)).not.toContain('Planfirst');
  });
});

// User report (screenshot): a failed reload named two `~/` paths, and the text between
// them showed struck through.
describe('Markdown home paths', () => {
  it('keeps a single tilde as text and strikes only a double tilde', () => {
    const html = renderToStaticMarkup(
      <Markdown>{'Load ~/a/ext.py failed (~/b/ext.py). ~~old~~'}</Markdown>,
    );
    expect(count(html, /<del/g)).toBe(1);
    expect(text(html)).toContain('Load ~/a/ext.py failed (~/b/ext.py). old');
  });
});

// User report (screenshot): a numbered list in an answer started further left than the
// bulleted list right above it. Native markers are sized by the engine, so both lists now
// draw their own marker in a fixed column instead of leaning on `list-style`.
describe('Markdown list columns', () => {
  // Each list sizes its own column: a nested list starts its own numbering and must not
  // inherit the width of the list it sits in.
  it('sizes a nested list on its own numbers', () => {
    const view = render(<Markdown>{'10. outer\n\n    1. inner\n    2. inner'}</Markdown>);
    const outer = view.container.querySelector('ol');
    expect(outer?.style.getPropertyValue('--marker-column')).toBe('4ch');
    expect(outer?.querySelector('ol')?.style.getPropertyValue('--marker-column')).toBe('3ch');
  });

  it('counts from the number the list starts on', () => {
    const view = render(<Markdown>{'8. eight\n9. nine\n10. ten'}</Markdown>);
    const ordered = view.container.querySelector('ol');
    expect(ordered).toHaveAttribute('start', '8');
    expect(ordered?.style.getPropertyValue('--marker-column')).toBe('4ch');
  });

  // User report (screenshot): numbered steps split by fenced code blocks restarted at 1 each
  // time, because every fence closes one list and the next step opens another.
  it('keeps counting through steps split by a code fence', () => {
    const content = '1. First.\n\n```\none\n```\n\n2. Second.\n\n```\ntwo\n```\n\n3. Third.';
    const view = render(<Markdown>{content}</Markdown>);
    const starts = Array.from(view.container.querySelectorAll('ol'), (list) =>
      list.getAttribute('start'),
    );
    expect(starts).toEqual([null, '2', '3']);
  });
});

// User report: a Markdown attachment preview looked like a link but tapping it
// invoked the unsupported `attachment:` browser scheme and opened nothing.
describe('Markdown attachment links', () => {
  it('hands a safe attachment link to the artifact opener', () => {
    const opened = vi.fn();
    const view = render(
      <AssistantMessage
        turn={{
          turn_id: 't1', ...storyTrace(),
          status: 'completed',
          content: [
            {
              id: 'answer',
              type: 'prose',
              markdown:
                '[Open preview](attachment://8e3a587d-232c-497d-a290-7d16cfcf0e02) and [open docs](https://example.com/docs).',
            },
          ],
        }}
        onOpenAttachment={opened}
      />,
    );

    // A BUTTON: as an anchor, the desktop window's click capture took the click first.
    const preview = view.getByRole('button', { name: 'Open preview' });
    expect(view.queryByRole('link', { name: 'Open preview' })).toBeNull();
    fireEvent.click(preview);
    expect(opened).toHaveBeenCalledOnce();
    expect(opened).toHaveBeenCalledWith('8e3a587d-232c-497d-a290-7d16cfcf0e02');

    const external = view.getByRole('link', { name: 'open docs' });
    expect(external.getAttribute('target')).toBe('_blank');
  });

  it('does not turn an unsafe attachment target into an internal action', () => {
    const opened = vi.fn();
    const view = render(
      <Markdown onOpenAttachment={opened}>
        {'[Not an artifact](attachment://../../settings)'}
      </Markdown>,
    );

    expect(view.queryByRole('link', { name: 'Not an artifact' })).toBeNull();
    expect(opened).not.toHaveBeenCalled();
  });

  // User report (screenshot): an answer showed `![…](/tmp/zip-results-2.png)` as a broken
  // image. That path is on the gateway host, never a URL this app can load.
  it('opens an image the session attached instead of loading its host path', () => {
    const open = vi.fn();
    const id = '8e3a587d-232c-497d-a290-7d16cfcf0e02';
    const view = render(
      <ArtifactLinkContext.Provider value={{ byName: new Map([['zip-results-2.png', id]]), open }}>
        <Markdown>{'![ZIP archive in Companion](/tmp/zip-results-2.png)'}</Markdown>
      </ArtifactLinkContext.Provider>,
    );

    expect(view.container.querySelector('img')).toBeNull();
    fireEvent.click(view.getByRole('button', { name: 'ZIP archive in Companion' }));
    expect(open).toHaveBeenCalledExactlyOnceWith(id);
  });

  // User report (screenshots): a picture fence stood against the prose, and the app
  // painted its host path and metadata as a code block.
  it('shows a picture fence as its own block, apart from the prose', () => {
    const open = vi.fn();
    const id = '0b1c2d3e-4f50-4617-8899-aabbccddeeff';
    const fence = [
      '````vis-image',
      '[Image: tui-card.png 1100×400, 27.9 KB]',
      '/Users/me/.vis/cache/display/att-5c8e9329e774d421.png',
      'image/png',
      '1100x400',
      '27.9 KB',
      '````',
    ].join('\n');
    const view = render(
      <ArtifactLinkContext.Provider value={{ byName: new Map([['tui-card.png', id]]), open }}>
        <Markdown>{`The card:\n${fence}\n\nAfter the card.`}</Markdown>
      </ArtifactLinkContext.Provider>,
    );

    const card = view.getByRole('group', { name: 'tui-card.png' });
    expect(card.previousElementSibling?.tagName).toBe('P');
    expect(card.nextElementSibling?.tagName).toBe('P');
    expect(view.container).not.toHaveTextContent('/Users/me');
    fireEvent.click(view.getByRole('button', { name: 'tui-card.png' }));
    expect(open).toHaveBeenCalledExactlyOnceWith(id);
  });

  it('names an unknown local image instead of painting a broken frame', () => {
    const view = render(
      <Markdown>{'![Chart](/tmp/missing.png) ![](./plots/loss%20curve.png) ![Logo](https://example.com/logo.png)'}</Markdown>,
    );

    expect(Array.from(view.container.querySelectorAll('img')).map((image) => image.getAttribute('src'))).toEqual([
      'https://example.com/logo.png',
    ]);
    expect(view.container.textContent).toContain('Chart');
    expect(view.container.textContent).toContain('loss curve.png');
  });

  // Regression: hotlink-protected hosts such as Fandom answer 404 when the app origin is the Referer.
  it('loads a web image without a Referer', () => {
    const view = render(<Markdown>{'![Sparkion](https://static.wikia.nocookie.net/tibia/images/4/48/Sparkion.gif)'}</Markdown>);

    expect(view.container.querySelector('img')?.getAttribute('referrerpolicy')).toBe('no-referrer');
  });
});

describe('Markdown tool card body', () => {

  it('keeps blank lines and indentation inside a COMMAND block', () => {
    const html = renderToStaticMarkup(
      <Markdown compact>
        {'**COMMAND**\n\n```bash\nset -e\n\nif [ -f x ]; then\n  npm test\nfi\n```\n'}
      </Markdown>,
    );
    expect(codeRows(html)).toEqual(['set -e', ' ', 'if [ -f x ]; then', '  npm test', 'fi']);
  });

  it('splits a quoted commit MESSAGE into subject and body', () => {
    const html = renderToStaticMarkup(
      <Markdown compact>{'**MESSAGE**\n\n> feat: thing\n>\n> body line\n'}</Markdown>,
    );
    const quote = html.slice(html.indexOf('<blockquote'), html.indexOf('</blockquote>'));
    expect(quote).not.toBe('');
    expect(count(quote, /<p class=/g)).toBe(2);
    expect(text(quote).replace(/\n+/g, '\n').trim()).toBe('feat: thing\nbody line');
  });
});

// Regression, companion transcript report: PATCH diffs used a two-column
// desktop layout, leaving each side unreadably narrow in the web and native apps.
describe('compact diff blocks', () => {
  it('renders one unified column with explicit removed and added lines', () => {
    const html = renderToStaticMarkup(
      <Markdown compact>
        {'```diff\n--- a/file.ts\n+++ b/file.ts\n@@ -1,2 +1,2 @@\n keep\n-old\n+new\n```'}
      </Markdown>,
    );

    expect(html).toContain('aria-label="Unified diff"');
    expect(html).toContain('aria-label="Removed line 2"');
    expect(html).toContain('aria-label="Added line 2"');
  });
});

it('keeps a request with an image in the same square column as a named reply', () => {
  const view = render(<>
    <UserMessage attachments={[{ filename: 'shot.png', media_type: 'image/png' }]}>Check [IMAGE:aaaaaaaaaaaa]</UserMessage>
    <AssistantMessage agentName="Ada" turn={{ turn_id: 'reply', ...storyTrace() }} />
  </>);
  const [request, reply] = view.container.querySelectorAll('article[data-transcript-message]');
  expect(request).toHaveClass('bg-you-message', 'rounded-none');
  expect(request.firstElementChild).toHaveTextContent('You');
  expect(request.querySelector('[data-search-text] .ml-auto, .rounded-2xl')).toBeNull();
  expect(request.querySelector('[data-image] [data-slot="inline-button"]')).toHaveClass('bg-accent-surface');
  expect(reply.firstElementChild).toHaveTextContent('Ada');
});

describe('turn header identity', () => {
  const createdAt = new Date(2026, 8, 16, 14, 35, 27).getTime();

  it.each([
    [{ position: 42 }, /^VisT42$/],
    [{ created_at: createdAt }, /^Vis14:35:27$/],
    [{ position: 0, created_at: NaN }, /^Vis$/],
  ])('keeps the agent name without separators for absent fields: %j', (metadata, expected) => {
    const view = render(
      <AssistantMessage turn={{ turn_id: 'persisted-id', ...storyTrace(), ...metadata }} onFork={vi.fn()} />,
    );
    expect(view.container.querySelector('article')!.firstElementChild).toHaveTextContent(expected);
  });
});

describe('request speaker labels', () => {

  // User request 2026-12-12: a Council message has no row of its own. The sender chip
  // on the reply opens the whole message, with no clamp.
  it('opens the whole Council message from the sender chip', () => {
    const request = 'Actual request\nLine two\nLine three\nLine four\nLast line';
    const view = render(
      <AssistantMessage
        turn={{ turn_id: 't', ...storyTrace(), request_kind: 'council', council: { source: 'council', entry_id: 1, thread_id: 6, content: request, author_session_id: 'abcdef1234', author_title: 'Analiza padających workerów sesji' } }}
      />,
    );
    fireEvent.click(view.getByRole('button', { name: /Analiza padających…/ }));
    const panel = view.getByRole('dialog');
    expect(within(panel).queryByText(/Thread #/)).toBeNull();
    expect([...panel.querySelectorAll('[data-council-body] p')].map((line) => line.textContent)).toEqual(request.split('\n'));
    expect(view.queryByRole('button', { name: 'Show full message' })).toBeNull();
  });

  it('names the sender by its short session id without a title', () => {
    const view = render(
      <AssistantMessage
        turn={{ turn_id: 't', ...storyTrace(), request_kind: 'council', council: { source: 'council', entry_id: 1, thread_id: 6, content: 'Hi', author_session_id: '51872f3f-aaaa' } }}
      />,
    );
    expect(view.getByRole('button', { name: /51872f3f/ })).toBeInTheDocument();
  });

  it('says which Council message a reply answers', () => {
    const view = render(
      <AssistantMessage
        turn={{ turn_id: 't', ...storyTrace(), request_kind: 'council', council: { source: 'council', entry_id: 1, thread_id: 6, content: 'Hi', author_session_id: 's', author_title: 'Analiza padających workerów sesji' } }}
      />,
    );
    const header = view.container.querySelector('article')!.firstElementChild!;
    expect(header).toHaveTextContent(/^Vis in reply to Analiza padających…/);
  });

  // User report 2026-10-31, Council thread #8805: the request showed raw backticks and
  // ran a plain line after a list into the last list item.
  it('renders Council Markdown and keeps each authored line as its own block', () => {
    const content = 'Context: run `npm test`.\nGoals:\n1. First goal\n2. Second goal\nDone: tests pass.';
    const view = render(
      <AssistantMessage
        turn={{ turn_id: 't', ...storyTrace(), request_kind: 'council', council: { source: 'council', entry_id: 1, thread_id: 6, content, author_session_id: 's', author_title: 'peer' } }}
      />,
    );
    fireEvent.click(view.getByRole('button', { name: /peer/ }));
    const article = view.getByRole('dialog').querySelector('[data-council-body]')!;
    expect(article.querySelector('code')).toHaveTextContent('npm test');
    expect([...article.querySelectorAll('li')].map((item) => item.textContent)).toEqual([
      'First goal',
      'Second goal',
    ]);
    expect([...article.querySelectorAll(':scope p')].map((line) => line.textContent)).toContain(
      'Done: tests pass.',
    );
  });
});

// Regression, iOS scroll jump: a pasted picture used to be laid out at whatever
// its own decoded pixels measured (`max-h-[min(28rem,60dvh)] w-auto`), so the
// bubble reserved NOTHING for it until the decode landed — which, with
// `loading="lazy"` on iOS, happens as the bubble nears the viewport, i.e. while
// the reader is scrolling. Everything below it then jumped down by the height
// of the picture, and this scroller (`overflow-anchor:none`, no WebKit
// anchoring, corrector standing down mid-gesture) never put it back.
describe('user bubble pictures', () => {
  const html = () =>
    renderToStaticMarkup(
      <UserMessage
        attachments={[
          {
            filename: 'shot.png',
            media_type: 'image/png',
            base64: 'iVBORw0KGgo=',
            size: 8,
          },
        ]}
      >
        {'look at this'}
      </UserMessage>,
    );

  // User request: the human already saw the picture they sent. It is a chip in the
  // line, like a paste, so the bubble reserves no picture box at all.
  it('shows a sent picture as a chip in the line, not a plate', () => {
    const markup = html();
    expect(markup).toContain('data-image');
    expect(markup).toContain('Image');
    expect(markup).not.toContain('<img');
    expect(markup).not.toContain('aspect-ratio');
  });
});

// A voice memo the human sent used to reach this bubble and paint NOTHING: the
// rail admitted `image/*` and `video/*` only, so the recording the gateway had
// stored was invisible in the very message that carried it.
describe('user bubble recordings', () => {
  it('keeps the same player when gateway metadata catches up', () => {
    const bytes = 'AAAAIGZ0eXBNNEEg';
    const { container, rerender } = render(
      <UserMessage attachments={[{ filename: 'memo.m4a', media_type: 'audio/mp4', base64: bytes }]}>
        listen
      </UserMessage>,
    );
    const player = container.querySelector('audio');
    expect(player).toBeInTheDocument();
    if (player) player.currentTime = 7;

    rerender(
      <UserMessage
        attachments={[
          {
            id: 'stored-audio',
            filename: 'memo.m4a',
            media_type: 'audio/mp4',
            base64: bytes,
            transcription: 'ready words',
          },
        ]}
      >
        listen
      </UserMessage>,
    );

    expect(container.querySelector('audio')).toBe(player);
    expect(container.querySelector('audio')?.currentTime).toBe(7);
  });
});

// Regression, TestFlight crash feedback: build 2875 rendered every collapsed tool result body,
// so a large transcript left WebKit with hundreds of thousands of DOM nodes until iOS killed it
// at the 2 GiB per-process limit.
describe('collapsed tool results', () => {
  it('does not mount result bodies before a card is opened', () => {
    const bodySentinel = 'UNMOUNTED_TOOL_RESULT_BODY';
    const turn: HeldTurn = {
      turn_id: 'large-trace',
      status: 'completed',
      ...storyTrace([
        {
          id: 'iteration-1',
          blocks: Array.from({ length: 400 }, (_, index) => ({
            stdout: `${bodySentinel} ${index}\n`,
          })),
        },
      ]),
    };

    const html = openStepsMarkup(<AssistantMessage turn={turn} />);

    expect(count(html, /<details/g)).toBe(400);
    expect(count(html, /RESULT/g)).toBe(400);
    expect(html).not.toContain(bodySentinel);
  });
});

// Regression, reported white artefacts while scrolling a long session upward:
// measured in headless WebKit on this very transcript (77 000 px, 401 code
// blocks), a fling up left as much as 376 px of the 900 px viewport painting as
// bare paper, card frames already there and their bodies still empty. That was
// `contain:layout style` on every turn — a paint island WebKit rasterizes only
// when it enters the viewport, which a fast scroll always outruns.
//
// A finished turn IS skipped again (`useMeasuredPaintSkip`), and this is the
// difference that made it safe: the skip is armed by a MEASUREMENT and never
// declared in the markup, so no turn can be skipped at a height nobody measured
// — the guessed size is what used to correct itself above the reader.
// `ChatContent.paintSkip.test.tsx` pins the armed half.
describe('a turn declares no size it has not measured', () => {

  it('marks each trace step and the answer as parts the jump chip counts', () => {
    const bash = { stdout: 'ok\n' };
    const view = render(
      <AssistantMessage
        turn={{
          turn_id: 'parts',
          status: 'completed',
          content: [{ id: 'answer', type: 'prose', markdown: 'Done.' }],
          ...storyTrace([
            { id: 'iteration-1', run: { head: 1, kind: 'steps' }, assistant_prose: 'Look first.', blocks: [bash] },
            { id: 'iteration-2', run: { head: 1, kind: 'steps' }, blocks: [bash] },
            { id: 'iteration-3', run: { head: 3, kind: 'steps' }, assistant_prose: 'Then check.', blocks: [bash] },
          ]),
        }}
        whole
      />,
    );

    const parts = view.container.querySelectorAll('[data-transcript-message] [data-transcript-part]');
    expect(Array.from(parts, (part) => part.textContent)).toEqual([
      expect.stringContaining('Look first.'),
      expect.stringContaining('Then check.'),
      'Done.',
    ]);
  });
});

it('shows the text of a failed step only while the steps are open', () => {
  const view = render(
    <AssistantMessage
      turn={{
        turn_id: 'failed-tool',
        status: 'completed',
        ...storyTrace([
          {
            id: 'iteration-1',
            blocks: [
              { status: 'failed' as const, error: 'Permission denied' },
            ],
          },
        ]),
      }}
    />,
  );
  fireEvent.click(view.getByRole('button', { name: 'Expand steps: Execution failed: 1 failed' }));
  expect(view.getByText('Permission denied')).toBeVisible();
  fireEvent.click(view.getByRole('button', { name: /Collapse steps/ }));
  expect(view.queryByText('Permission denied')).toBeNull();
});

// A slash envelope is hidden behind its answer; a bang turn has no duplicate answer,
// so its persisted `user-bash` form is the one visible owner of command output.
describe('command turns expose one canonical result', () => {
  const trace = (form: Record<string, unknown>, answer = 'Reloaded — configuration') =>
    renderToStaticMarkup(
      <AssistantMessage
        turn={{
          turn_id: 'command',
          status: 'completed',
          request: '/reload',
          ...storyTrace([{ id: 'iteration-1', blocks: [form] }]),
          content: answer ? [{ id: 'block-1', type: 'prose', markdown: answer }] : [],
        }}
      />,
    );

  it('hides the slash envelope a slash turn persists', () => {
    const html = trace({
      scope: 't1/i1/f1',
      tag: 'user-slash',
      src: '/reload',
    });

    expect(html).not.toContain('PYTHON');
    expect(text(html)).not.toContain('/reload');
    expect(text(html)).not.toContain('slash/status');
    expect(text(html)).toContain('Reloaded — configuration');
  });

  it('shows a bang result from its one stdout fact', () => {
    const painted = renderOpenSteps(
      <AssistantMessage
        turn={{
          turn_id: 'bang',
          status: 'completed',
          request: '!ls',
          ...storyTrace([
            {
              id: 'iteration-1',
              blocks: [
                {
                  scope: 't1/i1/f1',
                  tag: 'user-bash',
                  code: '!ls',
                  stdout: 'README.md\nexit 0',
                },
              ],
            },
          ]),
          content: [],
        }}
      />,
    );

    expect(painted.container.textContent).not.toContain('PYTHON');
    expect(painted.container.textContent).toContain('!ls');
    expect(painted.getByRole('tab', { name: 'Code' })).not.toHaveTextContent(/\d/);
    expect(painted.container.textContent).toContain('exit 0');
    expect(painted.container.textContent).toContain('README.md');
    expect(painted.container.textContent).not.toContain('Reloaded — configuration');
  });
});

// Regression, issue td-546817: Python evaluations without detected Activity
// retained the old always-expanded frame instead of the canonical execution receipt.
describe('a Python evaluation without detected Activity', () => {
  const turnWith = (form: Record<string, unknown>, status = 'completed') =>
    ({
      id: 'python-only',
      status,
      ...storyTrace([{ id: 'iteration-1', position: 41, blocks: [form] }]),
      content: [],
    }) as unknown as HeldTurn;

  // Regression, user screenshot: an open digest showed Failed without the CODE that failed.
  it('opens the code with its diagnostic', () => {
    const painted = renderOpenSteps(
      <AssistantMessage
        turn={turnWith({ status: 'failed' as const,
          code: 'raise Error()',
          error: 'failed',
          duration_ms: 29,
        })}
      />,
    );

    // Regression, T153: the row shouted FAILED beside a ring that already drew the cross.
    expect(painted.container.textContent).not.toContain('FAILED · PYTHON');
    expect(announcedStates(painted.container)).toContain('Failed');
    expect(painted.queryByRole('button', { name: 'Expand execution trace' })).toBeNull();
    expect(painted.getByRole('tab', { name: 'Code', selected: true })).toBeVisible();
    expect(painted.getByRole('tabpanel')).not.toHaveTextContent('29ms');
    expect(painted.getByText('failed', { selector: 'pre' })).toBeVisible();
    expect(painted.container.textContent).toContain('raise Error()');
  });

  // Regression, user screenshot: a stopped execution showed a second Interrupted band
  // instead of a quiet state beside CODE in the same header.
  it('places an interrupted Python execution beside CODE without a result band', () => {
    const painted = renderOpenSteps(
      <AssistantMessage
        turn={turnWith({ status: 'interrupted' as const, started_at: 1_000,
          code: 'walk_the_tree()',
          error: 'interrupted',
          duration_ms: 29,
        })}
      />,
    );

    expect(painted.container.textContent).toContain('29ms');
    expect(announcedStates(painted.container)).toContain('Interrupted');
    expect(painted.container.textContent).not.toContain('FutureTask/awaitDone');
    expect(painted.container.querySelector('[data-execution-code]')).toHaveTextContent('(interrupted)');
    expect(painted.getByText('walk_the_tree()')).toBeVisible();
    expect(painted.container.querySelector('[data-code-result]')).toBeNull();
  });

  it.each(['cancelled', 'interrupted'] as const)('shows a %s call without a start as not run', (status) => {
    const painted = renderOpenSteps(<AssistantMessage turn={turnWith({ status, code: 'never_ran()' })} />);
    expect(announcedStates(painted.container)).toContain('Not run');
    expect(painted.container.querySelector('[data-execution-code]')).toHaveTextContent('(not run)');
    const digest = painted.container.querySelector('[data-step-digest]')!;
    expect(digest).toHaveAccessibleName(/Code not run: 1 not run/);
    expect(digest.className).not.toContain('text-err-ink');
    expect(painted.container.querySelector('[data-digest-row] time')).toBeNull();
    expect(painted.container.querySelector('svg.animate-spin')).toBeNull();
  });

  // Regression, user report: a stop is a failure too. The row of a stopped step counts its
  // call and turns red, but the Interrupted card stays inside the steps.
  it.each(['failed', 'cancelled'] as const)(
    'counts a step stopped in a %s call as a failure, inside its closed digest',
    (state) => {
      const painted = render(
        <AssistantMessage
          turn={turnWith({ status: 'interrupted' as const, started_at: 1_000,
            code: 'run_suite()',
            error: 'Python execution was interrupted',
            duration_ms: 1237,
            activity: {
              state,
              counts: {
                running: 0,
                succeeded: 0,
                failed: state === 'failed' ? 1 : 0,
                cancelled: state === 'cancelled' ? 1 : 0,
              },
              rows: [
                {
                  id: 'bash-1',
                  sequence: 1,
                  operation: 'bash',
                  state,
                  summary: 'python3 suite.py',
                  resources: [],
                  evidence: [],
                },
              ],
            },
          })}
        />,
      );
      const digest = painted.container.querySelector<HTMLElement>('[data-step-digest]')!;
      // The gateway stopped this block, so its cancelled call reads as interrupted.
      const word = state === 'cancelled' ? 'interrupted' : state;
      expect(digest).toHaveAttribute('aria-label', `Expand steps: Shell command: 1 ${word}`);
      expect(digest.querySelector('.text-err-ink')).toHaveTextContent(`1 ${word}`);
      expect(digest.className).not.toContain('text-err-ink');
      expect(digest.parentElement).toHaveTextContent('1.2s');
      expect(painted.container.textContent).not.toContain('Interrupted');
      fireEvent.click(digest);
      expect(announcedStates(painted.container)).toContain('Interrupted');
    },
  );

  // Regression, session 9824ba74: js.run_tests ended 31 failed, but the call itself succeeded.
  // The closed digest said nothing, so the outcome was gone once the turn ended.
  it('counts a check whose verdict failed as a failure in the closed digest', () => {
    const painted = render(
      <AssistantMessage
        turn={turnWith({
          code: 'await js.run_tests()',
          duration_ms: 4100,
          activity: {
            state: 'succeeded',
            counts: { running: 0, succeeded: 1, failed: 0, cancelled: 0 },
            rows: [
              {
                id: 'tests-1',
                sequence: 1,
                operation: 'js.run_tests',
                presenter: 'tests',
                state: 'succeeded',
                summary: '',
                resources: [],
                evidence: [],
                presentation: {
                  headline: 'js.run_tests',
                  summary: '31 failed, 23 passed',
                  verdict: 'failed',
                  content: [],
                },
              },
            ],
          },
        })}
      />,
    );
    const digest = painted.container.querySelector<HTMLElement>('[data-step-digest]')!;
    expect(digest).toHaveAttribute('aria-label', 'Expand steps: Testing JavaScript: 1 failed');
    expect(digest.firstElementChild).toHaveTextContent(/^Testing JavaScript$/);
    expect(digest.firstElementChild).toHaveClass('slant-aside');
    expect(digest.querySelector('.text-err-ink')).toHaveTextContent('1 failed');
    expect(digest.className).not.toContain('text-err-ink');
  });

  it('enhances the same receipt when semantic activity arrives', () => {
    const runningTurn = turnWith({ status: 'running' as const, code: 'answer = search()' }, 'running');
    const painted = renderOpenSteps(<AssistantMessage turn={runningTurn} streaming />);
    const receipt = painted.container.querySelector('[aria-label="Execution trace"]')!;
    expect(receipt.getAttribute('role')).toBe('status');

    // The snapshot is a field of the block.
    painted.rerender(
      <AssistantMessage
        turn={turnWith(
          {
            code: 'answer = search()',
            activity: {
              state: 'running',
              counts: { running: 1, succeeded: 0, failed: 0, cancelled: 0 },
              rows: [
                {
                  id: 'grep-1',
                  sequence: 1,
                  operation: 'grep',
                  state: 'running',
                  summary: 'searching',
                  resources: [],
                  evidence: [],
                },
              ],
            },
          },
          'running',
        )}
        streaming
      />,
    );

    expect(painted.container.querySelector('[aria-label="Execution trace"]')).toBe(receipt);
    expect(receipt.textContent).toContain('searching');
    expect(receipt.querySelectorAll('[data-activity-row]')).toHaveLength(1);
  });

  it('does not invent Activity when an empty projection settles', () => {
    const painted = renderOpenSteps(
      <AssistantMessage
        turn={turnWith({
          code: 'print(42)',
          stdout: '42\n',
          duration_ms: 29,
          activity: {
            state: 'succeeded',
            counts: { running: 0, succeeded: 0, failed: 0, cancelled: 0 },
            rows: [],
          },
        })}
      />,
    );

    expect(painted.container.textContent).toContain('29ms');
    expect(painted.container.textContent).not.toContain('0 activities');
    expect(painted.container.textContent).not.toContain('ACTIVITY');
  });
});

// Regression, issue td-cc41a1: Activity was appended after the entire assistant
// row, so a multi-form iteration could not show which complete Python form owned it.
// The step answers that structurally: the snapshot IS a field of its block, so
// there is no anchor to resolve and no way for it to land under the wrong one.
describe('Activity follows the combined Python source', () => {
  const rows: ActivityRow[] = [
    {
      id: 'call-1',
      sequence: 1,
      operation: 'grep',
      presenter: 'observation',
      signal: 'observation',
      state: 'succeeded',
      summary: '18 matches',
      resources: [],
      evidence: [],
    },
    {
      id: 'call-2',
      sequence: 2,
      operation: 'suite',
      presenter: 'tests',
      signal: 'verification',
      state: 'running',
      summary: 'companion suite',
      resources: [],
      evidence: [],
    },
  ];
  const runningActivity: ActivityProjection = {
    state: 'running',
    counts: { running: 1, succeeded: 1, failed: 0, cancelled: 0 },
    rows,
  };
  const turnOf = (forms: Partial<StepBlock>[]) => ({
    turn_id: 'activity-turn',
    status: 'completed' as const,
    ...storyTrace([{ id: 'iteration-1', position: 41, blocks: forms }]),
  });

  it('groups adjacent calls without dropping either result', () => {
    const painted = renderOpenSteps(
      <AssistantMessage
        turn={turnOf([
          { code: 'first_form()', stdout: 'first result\n' },
          { code: 'second_form()', stdout: 'second result\n' },
        ])}
      />,
    );
    expect(painted.container.querySelector('[data-execution-code]')).not.toHaveTextContent('(interrupted)');
    expect(painted.container.textContent).toContain('second_form()');
    expect(painted.container.textContent).toContain('first result');
    expect(painted.container.textContent).toContain('second result');
    expect(painted.queryAllByRole('button', { name: 'Copy code' })).toHaveLength(0);
    // Nothing is fetched for a receipt any more, so there is no loading state.
    expect(painted.container.textContent).not.toContain('Loading Activity');
  });

  it('pairs each source with its result across the steps of a raw gateway run', () => {
    const run = { head: 1, kind: 'steps' } as const;
    const painted = renderOpenSteps(
      <StepTrace
        whole
        steps={storySteps([
          { id: 'one', position: 1, run, blocks: [{ code: 'first_form()', stdout: 'first result' }] },
          { id: 'two', position: 2, run, blocks: [{ code: 'second_form()', stdout: 'second result' }] },
        ])}
      />,
    );
    const pairs = painted.container.querySelectorAll('[data-execution-result]');
    expect(pairs).toHaveLength(2);
    expect(pairs[0]).toHaveTextContent(/first_form\(\).*first result/);
    expect(pairs[1]).toHaveTextContent(/second_form\(\).*second result/);
  });

  it('keeps grouped failures and output while placing an interruption beside CODE', () => {
    const painted = renderOpenSteps(
      <AssistantMessage
        turn={turnOf([
          { started_at: 1_000, status: 'interrupted' as const, code: 'first_form()', duration_ms: 29 },
          { code: 'second_form()', stdout: 'second result\n' },
          { status: 'failed' as const, code: 'third_form()', error: 'actual failure', duration_ms: 12 },
        ])}
      />,
    );

    expect(painted.container.querySelectorAll('pre[data-code-result]')).toHaveLength(1);
    expect(painted.getByText('actual failure')).toBeVisible();
    expect(painted.container.querySelector('[data-execution-code]')).toHaveTextContent('(interrupted)');
    expect(painted.getByText('first_form()')).toBeVisible();
    expect(painted.getByText('second result')).toBeVisible();
  });

  // Regression, issue td-65cdf6: a 1-based iteration anchor was compared with the
  // iteration's array index, so the running panel vanished — and the same anchor
  // could place a second copy. One field on one form cannot do either.
  it('paints exactly one Activity for the form that owns it', () => {
    const painted = renderOpenSteps(
      <AssistantMessage
        turn={turnOf([
          { code: 'first_form()', stdout: 'first result\n' },
          { code: 'second_form()', activity: runningActivity },
        ])}
      />,
    );
    expect(painted.getAllByRole('tab', { name: 'Code' })).toHaveLength(1);
    // Grouping neither invents nor duplicates the second form's operations.
    expect(painted.container.querySelectorAll('[data-activity-row]')).toHaveLength(2);
    expect(painted.container.querySelectorAll('[data-activity-axis]')).toHaveLength(1);
    expect(painted.container.textContent).not.toContain('Loading Activity');
  });

  // User report: an error without its code does not tell what failed.
  it('shows each failure message with its source', () => {
    const message = 'ToolError: ' + 'Diagnostic details for the agent. '.repeat(40);
    const turn = turnOf([
      { status: 'failed' as const,
        code: 'print(private_result)',
        duration_ms: 29,
        error: message,
      },
      { status: 'failed' as const,
        code: 'next_call()',
        duration_ms: 0,
        error: 'SECOND_FAILURE',
      },
    ]);
    const original = JSON.stringify(turn);
    const painted = renderOpenSteps(
      <StepTrace steps={storySteps(turn.steps)} whole />,
    );
    expect(painted.getByRole('button', { name: /Collapse steps:.*2 failed/ })).toBeVisible();
    expect(painted.container.textContent).toContain('print(private_result)');
    expect(painted.container.textContent).toContain(message);
    expect(painted.container.textContent).toContain('SECOND_FAILURE');
    expect(JSON.stringify(turn)).toBe(original);
  });

  it('shows adjacent failures together', () => {
    const painted = render(
      <AssistantMessage
        turn={turnOf([
          { status: 'failed' as const, code: 'first()', error: 'FIRST_FAILURE' },
          { status: 'failed' as const, code: 'second()', error: 'SECOND_FAILURE' },
          { status: 'failed' as const, code: 'third()', error: 'THIRD_FAILURE' },
        ])}
      />,
    );
    fireEvent.click(painted.getByRole('button', { name: 'Expand steps: Execution failed: 3 failed' }));
    expect(painted.getByText(/FIRST_FAILURE/)).toBeVisible();
    expect(painted.getByText(/SECOND_FAILURE/)).toBeVisible();
    expect(painted.getByText(/THIRD_FAILURE/)).toBeVisible();
  });

  it('shows a failure beside successful output', () => {
    const painted = renderOpenSteps(
      <AssistantMessage
        turn={turnOf([
          { status: 'failed' as const, code: 'fail()', error: 'Operation failed' },
          { code: 'print_summary()', stdout: 'Successful output' },
        ])}
      />,
    );
    expect(painted.container.textContent).toContain('fail()');
    expect(painted.queryByRole('button', { name: 'Expand result' })).toBeNull();
    expect(painted.container.textContent).toContain('print_summary()');
    expect(painted.getByText('Successful output')).toBeVisible();
    expect(painted.getByText('Operation failed')).toBeVisible();
  });

  // Regression, issue td-f9035e: Python, Result, and Activity each painted an
  // independent receipt, while the live Activity headline claimed an unknowable total.
  it('switches from Activity to source and back', () => {
    const painted = renderOpenSteps(
      <AssistantMessage
        turn={turnOf([
          {
            code: 'line_1()\nline_2()\nline_3()\nline_4()\nline_5()\nline_6()',
            stdout: 'result body\n',
            activity: runningActivity,
          },
        ])}
      />,
    );
    expect(painted.queryByRole('button', { name: 'Expand execution trace' })).toBeNull();
    expect(painted.getByRole('tab', { name: 'Activity', selected: true })).toBeVisible();
    expect(painted.container.textContent).not.toContain('line_2()');
    expect(painted.container.textContent).not.toContain('RESULT');
    expect(painted.container.textContent).toContain('18 matches');
    fireEvent.click(painted.getByRole('tab', { name: 'Code' }));
    const result = painted.container.querySelector('[data-code-result]');
    expect(result).toHaveClass('my-(--layout-sm)');
    expect(painted.container.textContent).toContain('result body');
    for (const band of painted.container.querySelectorAll(
      '[data-code-result], [data-execution-activity]',
    )) {
      // Only the code has a fill.
      expect(band.className).not.toMatch(/\bbg-(?:trace|code|result|thinking-surface)\b/);
    }
    expect(painted.container.textContent).toContain('line_6()');
    expect(painted.queryAllByRole('button', { name: 'Copy code' })).toHaveLength(0);
    expect(painted.getByText('18 matches')).not.toBeVisible();
    fireEvent.click(painted.getByRole('tab', { name: 'Activity' }));
    expect(painted.getByText('18 matches')).toBeVisible();
  });

  // Regression, issue td-5b6b08: the filed Companion receipt omitted its primary
  // operation and elapsed time. The elapsed time is the FORM's duration now — the
  // very number the terminal frame measured.
  it('keeps settled Activity and elapsed time at the transcript boundary', () => {
    const rendered = text(
      openStepsMarkup(
        <AssistantMessage
          turn={turnOf([
            {
              code: 'work()',
              stdout: 'done\n',
              duration_ms: 12_600,
              activity: {
                ...runningActivity,
                state: 'succeeded',
                counts: { running: 0, succeeded: 2, failed: 0, cancelled: 0 },
                rows: rows.map((row) => ({ ...row, state: 'succeeded' as const })),
              },
            },
          ])}
        />,
      ),
    );

    expect(rendered).toContain('12.6s');
    expect(rendered).toContain('18 matches');
    expect(rendered).toContain('companion suite');
    expect(rendered).not.toContain('1 read');
    expect(rendered).not.toContain('finished 2/2');
  });

  // Regression, T137: one duration must not appear on two nested bands.
  it('prints elapsed once on the result rather than a redundant execution band', () => {
    const painted = renderOpenSteps(
      <AssistantMessage
        turn={turnOf([
          {
            code: 'work()',
            stdout: 'done\n',
            duration_ms: 12_600,
            activity: {
              ...runningActivity,
              state: 'succeeded',
              counts: { running: 0, succeeded: 2, failed: 0, cancelled: 0 },
              rows: rows.map((row) => ({ ...row, state: 'succeeded' as const })),
            },
          },
        ])}
      />,
    );
    // The digest row totals its steps; within the execution, one band prints the time.
    const digest = painted.container.querySelector('[data-step-digest]')!.parentElement!;
    const elapsed = () => (painted.container.textContent?.match(/12\.6s/g) ?? []).length;

    expect(digest).toHaveTextContent('12.6s');
    expect(elapsed()).toBe(1);
    fireEvent.click(painted.getByRole('tab', { name: 'Code' }));
    expect(painted.container.querySelector('[data-code-result]')).toBeVisible();
    expect(elapsed()).toBe(1);
  });
  it('does not attach Activity to a print-only form', () => {
    const rendered = text(
      renderToStaticMarkup(
        <AssistantMessage turn={turnOf([{ stdout: 'printed\n', activity: runningActivity }])} />,
      ),
    );
    expect(rendered).not.toContain('ACTIVITY');
  });
});
// Every tile in this rail fetches its own bytes on first paint, so an iteration
// that produced forty artifacts fired forty requests in one tick — on whatever
// connection the phone had. A page at a time now, by count AND by weight.
describe('the attachment rail', () => {
  // These media tests have no layout. The history suite controls viewport entry.
  beforeEach(() => vi.stubGlobal('IntersectionObserver', undefined));
  afterEach(() => vi.unstubAllGlobals());
  const client = {
    attachmentUrl: async () => 'blob:none',
    attachmentBlob: async () => new Blob(),
    retainAttachment: () => () => {},
  } as unknown as GatewayClient;

  it.each([true, false])('draws a produced WAV before play (metadata: %s)', async (known) => {
    // Two mono samples: silence then full scale.
    const bytes = Uint8Array.from(atob('UklGRigAAABXQVZFZm10IBAAAAABAAEAQB8AAIA+AAACABAAZGF0YQQAAAAAAP9/'), (c) => c.charCodeAt(0));
    const attachmentBlob = vi.fn(async () => ({ arrayBuffer: async () => bytes.buffer }));
    const view = render(
      <AttachmentRail
        client={{ ...client, attachmentBlob } as unknown as GatewayClient}
        sid="s1"
        attachments={[iterationAttachment({
          filename: 'bop.wav', media_type: 'audio/wav', size: bytes.length, iteration_id: 'i1', index: 0,
          ...(known ? { duration_ms: 2000, peaks: [0, 100] } : {}),
        })]}
      />,
    );
    const slider = await view.findByRole('slider', { name: 'Seek' });
    await waitFor(() => expect(slider.querySelector('rect:last-child')?.getAttribute('height')).not.toBe(
      slider.querySelector('rect:first-child')?.getAttribute('height'),
    ));
    expect(attachmentBlob).toHaveBeenCalledTimes(known ? 0 : 1);
    if (known) expect(view.getByText('0:00 / 0:02')).toBeVisible();
    else expect(view.container.querySelector('audio')?.preload).toBe('metadata');
    view.unmount();
  });

  // User report: a produced MP3 showed a flat line instead of its amplitude.
  it('draws the amplitude of a produced MP3 and separates its share control', async () => {
    const decode = vi.fn(async () => ({
      length: 4, numberOfChannels: 1, getChannelData: () => new Float32Array([0, 0, 1, -1]),
    }));
    vi.stubGlobal('OfflineAudioContext', class { decodeAudioData = decode; });
    const attachmentBlob = vi.fn(async () => ({ arrayBuffer: async () => new ArrayBuffer(64) }));
    const view = render(
      <AttachmentRail
        client={{ ...client, attachmentBlob } as unknown as GatewayClient}
        sid="s1"
        attachments={[iterationAttachment({
          filename: 'talk.mp3', media_type: 'audio/mpeg', size: 64, iteration_id: 'i1', index: 0,
        })]}
      />,
    );
    const slider = await view.findByRole('slider', { name: 'Seek' });
    await waitFor(() => expect(slider.querySelector('rect:last-child')?.getAttribute('height')).toBe('40'));
    expect(slider.querySelector('rect:first-child')?.getAttribute('height')).not.toBe('40');
    expect(view.container.querySelector('figcaption [data-caption-rule]')).not.toBeNull();
    view.unmount();
  });

  const rail = (count: number, size: number, name = 'talk', ending = 'mp3', type = 'audio/mpeg') =>
    renderToStaticMarkup(
      <AttachmentRail
        client={client}
        sid="s1"
        attachments={Array.from({ length: count }, (_, at) => (iterationAttachment({
          filename: `${name}-${at}.${ending}`,
          media_type: type,
          size,
          iteration_id: 'i1',
          index: at,
        })))}
      />,
    );

  it('loads live image thumbnails by the step id of each attachment', async () => {
    const attachmentUrl = vi.fn(async (_sid: string, _step: string, index: number) => `blob:picture-${index}`);
    const images = ['list.png', 'logs.png'].map((filename, index) => iterationAttachment({
      filename, index, media_type: 'image/png', iteration_id: 'step-19',
    }));
    const view = render(<StepTrace whole live sid="s1"
      client={{ ...client, attachmentUrl } as unknown as GatewayClient}
      steps={storySteps([{ id: 'step-19', attachments: images }])} />);
    await waitFor(() => expect(view.container.querySelectorAll('img')).toHaveLength(2));
    expect(attachmentUrl.mock.calls).toEqual([['s1', 'step-19', 0, false], ['s1', 'step-19', 1, false]]);
  });

  it.each([
    ['count', 20, 64 * 1024, 'talk-5.mp3', 'talk-6.mp3', 'Load 14 more'],
    ['weight', 6, 3 * 1024 * 1024, 'talk-1.mp3', 'talk-2.mp3', '4 more'],
  ])('pages artifacts by %s', (_limit, count, size, last, next, remaining) => {
    const html = rail(count, size);
    expect(html).toContain(last);
    expect(html).not.toContain(next);
    expect(text(html)).toContain(remaining);
  });

  it('names every document at once, because a link reads no bytes', () => {
    const html = rail(20, 3 * 1024 * 1024, 'report', 'pdf', 'application/pdf');
    expect(html.split('aria-label="report-').length - 1).toBe(20);
    expect(text(html)).not.toContain('more');
  });

  // Regression, issue vis_session_id#83d1d828-d2a1-45b2-bbdc-4a5fea1ec354: iOS left a
  // produced clip grey until playback began, and its plate had no way to share it.
  it('opens a produced clip on its first frame and shares its original bytes', async () => {
    const blob = new Blob(['clip'], { type: 'video/mp4' });
    const attachmentBlob = vi.fn(async () => blob);
    const share = vi.fn(async (_data: ShareData) => undefined);
    Object.defineProperty(navigator, 'share', { value: share, configurable: true });
    const view = render(
      <AttachmentRail
        client={{ ...client, attachmentBlob } as unknown as GatewayClient}
        sid="s1"
        attachments={[
          iterationAttachment({
            filename: 'brag.mp4',
            media_type: 'video/mp4',
            size: 8_600_000,
            iteration_id: 'i1',
            index: 0,
          }),
        ]}
      />,
    );

    try {
      await waitFor(() =>
        expect(view.container.querySelector('video')).toHaveAttribute('src', 'blob:none#t=0.001'),
      );
      fireEvent.click(view.getByRole('button', { name: 'Share brag.mp4' }));
      expect(await view.findByText('Video shared.')).toBeVisible();
      expect(attachmentBlob).toHaveBeenCalledWith('s1', 'i1', 0);
      expect(share.mock.calls[0]?.[0].files?.[0]).toMatchObject({
        name: 'brag.mp4',
        type: 'video/mp4',
      });
    } finally {
      view.unmount();
      Reflect.deleteProperty(navigator, 'share');
    }
  });
  it('plays MP4 files saved as generic binary attachments in the transcript', async () => {
    const view = render(
      <AttachmentRail
        client={client}
        sid="s1"
        attachments={['Mag-po-godzinach.mp4', 'clip.MP4', 'notes.bin'].map((filename, index) => (iterationAttachment({
          filename, index, kind: 'file', iteration_id: 'i1', media_type: 'application/octet-stream',
        })))}
      />,
    );
    await waitFor(() => expect(view.container.querySelectorAll('video[controls]')).toHaveLength(2));
    view.unmount();
  });
  it('plays WAV files saved as generic binary attachments in the transcript', async () => {
    const view = render(
      <AttachmentRail
        client={client}
        sid="s1"
        attachments={['live-supertonic.wav', 'pokka.WAV', 'notes.bin'].map((filename, index) => (iterationAttachment({
          filename, index, iteration_id: 'i1', media_type: 'application/octet-stream',
        })))}
      />,
    );
    await waitFor(() => expect(view.container.querySelectorAll('audio')).toHaveLength(2));
    view.unmount();
  });
  // Shares a recording and saves a recorded archive from the session, not only from Artifacts.
  it('shares a produced recording and downloads a recorded archive from the session', async () => {
    const attachmentBlob = vi.fn(async () => new Blob(['bytes']));
    const attachmentUrl = vi.fn(async () => 'blob:bundle');
    const share = vi.fn(async (_data: ShareData) => undefined);
    Object.defineProperty(navigator, 'share', { value: share, configurable: true });
    const createUrl = vi.spyOn(URL, 'createObjectURL').mockReturnValue('blob:bundle');
    const click = vi.spyOn(HTMLAnchorElement.prototype, 'click').mockImplementation(() => {});
    vi.stubGlobal('fetch', vi.fn(async () => ({ ok: true, blob: async () => new Blob(['bytes'], { type: 'application/zip' }) })));
    const view = render(
      <AttachmentRail
        client={{ ...client, attachmentBlob, attachmentUrl, retainAttachment: () => () => {} } as unknown as GatewayClient}
        sid="s1"
        attachments={[
          iterationAttachment({ filename: 'memo.m4a', media_type: 'audio/mp4', size: 4_000, iteration_id: 'i1', index: 0 }),
          iterationAttachment({ filename: 'bundle.zip', media_type: 'application/zip', size: 9_000, iteration_id: 'i1', index: 1 }),
        ]}
      />,
    );

    try {
      fireEvent.click(view.getByRole('button', { name: 'Share memo.m4a' }));
      expect(await view.findByText('Recording shared.')).toBeVisible();
      expect(attachmentBlob).toHaveBeenCalledWith('s1', 'i1', 0);
      fireEvent.click(view.getByRole('button', { name: 'bundle.zip' }));
      const dialog = within(await view.findByRole('dialog', { name: 'bundle.zip' }));
      fireEvent.click(await dialog.findByRole('button', { name: 'Download' }));
      expect(await dialog.findByText('Artifact downloaded.')).toBeInTheDocument();
      expect(attachmentUrl).toHaveBeenCalledWith('s1', 'i1', 1);
      expect((click.mock.instances[0] as HTMLAnchorElement).download).toBe('bundle.zip');
      expect(share.mock.calls.map((call) => call[0].files?.[0]?.name)).toEqual(['memo.m4a']);
    } finally {
      view.unmount();
      createUrl.mockRestore();
      click.mockRestore();
      vi.unstubAllGlobals();
      Reflect.deleteProperty(navigator, 'share');
    }
  });

  it('links a recorded ZIP archive and keeps a file without a reader as a row', () => {
    const view = render(
      <AttachmentRail
        client={client as unknown as GatewayClient}
        sid="s1"
        attachments={[
          iterationAttachment({
            filename: 'bundle.zip',
            media_type: 'application/zip',
            size: 9_000,
            iteration_id: 'i1',
            index: 0,
            attachment_id: 'att-zip',
          }),
          iterationAttachment({ filename: 'notes.bin', media_type: 'application/octet-stream', iteration_id: 'i1', index: 1, attachment_id: 'att-bin' }),
        ]}
      />,
    );

    try {
      expect(view.getByRole('button', { name: 'bundle.zip' }).closest('[data-files-line]')).toHaveTextContent('Attached: bundle.zip');
      fireEvent.click(view.getByText('notes.bin'));
      expect(view.getByRole('button', { name: 'Save notes.bin' })).toBeInTheDocument();
      expect(view.queryByRole('button', { name: 'Open notes.bin' })).toBeNull();
    } finally {
      view.unmount();
    }
  });
  it("saves an HTML page's note for the model on the cut that is on screen", async () => {
    const setPageAgentNote = vi.fn(async () => undefined);
    const pageClient = {
      attachmentUrl: async (_sid: string, iid: string, index: number) => `blob:${iid}/${index}`,
      retainAttachment: () => () => {},
      setPageAgentNote,
    } as unknown as GatewayClient;
    vi.stubGlobal(
      'fetch',
      vi.fn(async () => ({ ok: true, blob: async () => new Blob(['<head></head>'], { type: 'text/html' }) })),
    );
    const create = URL.createObjectURL;
    const revoke = URL.revokeObjectURL;
    URL.createObjectURL = () => 'blob:bridged';
    URL.revokeObjectURL = () => {};
    const page = (index: number, version: number) => iterationAttachment({
      filename: 'board.html',
      media_type: 'text/html',
      iteration_id: 'i1',
      index,
      version,
    });
    const view = render(<AttachmentRail client={pageClient} sid="s1" attachments={[page(0, 1), page(1, 2)]} />);
    try {
      fireEvent.click(view.getByRole('button', { name: 'board.html' }));
      const frame = await waitFor(() => {
        const shown = document.querySelector<HTMLIFrameElement>('iframe[title="board.html"]');
        expect(shown?.getAttribute('src')).toBe('blob:bridged');
        return shown as HTMLIFrameElement;
      });
      act(() => {
        window.dispatchEvent(
          new MessageEvent('message', {
            data: { type: 'vis-doc-agent-note', text: 'Card 3 is done' },
            source: frame.contentWindow,
          }),
        );
      });
      await waitFor(() => expect(setPageAgentNote).toHaveBeenCalledExactlyOnceWith('s1', 'i1', 1, 'Card 3 is done'));
    } finally {
      view.unmount();
      URL.createObjectURL = create;
      URL.revokeObjectURL = revoke;
    }
  });
  // Regression, user report: "the model attached a document, I commented on it and
  // saved, and now instead of one there are two". Saving files the same filename
  // as the NEXT VERSION of the same artifact; this rail painted a row per
  // descriptor, so the revision arrived as a second row under the same name and
  // the stack grew a header summing both cuts.
  const note = (size: number, index: number, version: number) => iterationAttachment({
    filename: 'README.md',
    media_type: 'text/markdown',
    size,
    iteration_id: 'i1',
    index,
    version,
  });
  const revised = (extra: IterationAttachment[] = []) =>
    renderToStaticMarkup(
      <AttachmentRail
        client={client}
        sid="s1"
        attachments={[note(13_000, 0, 1), note(12_700, 1, 2), ...extra]}
      />,
    );

  it('keeps one link for a revised artifact', () => {
    const html = revised();
    expect(html.split('aria-label="README.md"').length - 1).toBe(1);
    expect(text(html)).toContain('Attached: README.md');
  });

  it('names each artifact of a group once, not each cut', () => {
    const html = revised([
      iterationAttachment({
        filename: 'NOTES.md',
        media_type: 'text/markdown',
        size: 1_000,
        iteration_id: 'i1',
        index: 2,
        version: 1,
      }),
    ]);
    expect(text(html)).toContain('Attached: README.md, NOTES.md');
  });

  // Regression, user report with a screenshot: a `gh` watch that had FINISHED
  // read as "1 file · release.live.ndjson" — a nameless line under the recorded
  // files disclosure, while the record behind it holds the picture the run
  // ended on and its whole log. A settled run is an artifact this app opens,
  // so it stands in the step as one.
  it('collapses repeated cuts of one settled run into one row', () => {
    const run = {
      filename: 'release.live.ndjson',
      media_type: 'application/vnd.vis.live+ndjson',
      iteration_id: 'i1',
    };
    const html = renderToStaticMarkup(
      <AttachmentRail
        client={client}
        sid="s1"
        attachments={Array.from({ length: 11 }, (_, index) => (iterationAttachment({
          ...run,
          index,
          version: index + 1,
          size: 40_000 + index,
        })))}
      />,
    );

    // Regression, session a64d44c2-8228-455f-926e-b3381f19a93b: every saved cut of
    // one CI run rendered as another identical RUN row in the same tool result.
    expect(html.match(/aria-label="Open run release"/g)).toHaveLength(1);
    expect(text(html).match(/RUN/g)).toHaveLength(1);
    expect(text(html)).not.toContain('release.live.ndjson');
  });
});

// Regression: a document artifact was on screen twice — the `vis-doc` fence
// painted its own card in the tool result while the attachment rail below it
// painted the openable tile for the very same file.
describe('a vis-doc fence', () => {
  const fence = [
    '````vis-doc',
    '[Document: report.pdf PDF, 1.2 MB]',
    '/tmp/vis-python/doc-1/report.pdf',
    'application/pdf',
    'report.pdf',
    '1.2 MB',
    '````',
  ].join('\n');

  it("paints nothing: the attachment tile is the document's one appearance", () => {
    const markup = renderToStaticMarkup(<Markdown compact>{fence}</Markdown>);
    expect(text(markup)).not.toContain('report.pdf');
    expect(text(markup)).not.toContain('/tmp/vis-python/doc-1/report.pdf');
    expect(markup).not.toContain('<iframe');
  });
});

// Regression, session 0ec1e9f3-23d5-4070-a17e-46f8e7f514e8: the moment a long
// streamed answer became the finished one, the transcript flickered — it jumped
// up, went blank, and dropped back to the bottom a few frames later. The live
// bubble's trace was unmounted and the persisted row mounted a BRAND NEW trace,
// which started the opening ramp over: only the last `SEGMENT_FIRST_PAINT`
// segments painted, and the rest came back a chunk per frame. Measured on the
// handover of a short turn, the scroller lost 102 nodes and 378 px and got them
// back 8 ms later; on a long answer that is most of the transcript.
describe('the trace a settled row inherits from the running-turn bubble', () => {
  const finished: HeldTurn = {
    turn_id: 't1',
    request: 'do the long thing',
    status: 'completed',
    ...storyTrace(Array.from({ length: 20 }, (_, index) => ({
      id: `i${index}`,
      assistant_prose: `step ${index}`,
    }))),
    content: [],
  };

  it('mounts every segment in the first paint', () => {
    const html = renderToStaticMarkup(<AssistantMessage turn={finished} whole />);

    for (let step = 0; step < 20; step += 1) expect(text(html)).toContain(`step ${step}`);
  });

  it('still ramps a trace nobody has seen yet', () => {
    const html = renderToStaticMarkup(<AssistantMessage turn={finished} />);

    // The tail is what the reader can see when a session OPENS pinned to the
    // bottom, and mounting only that is what keeps the opening frame short.
    expect(text(html)).toContain('step 19');
    expect(text(html)).not.toContain('step 0');
  });

  // Regression, the same flicker one tick later: the row can MOUNT before the
  // bubble is retired. Its settled transcript row lands while the registry still
  // reports the turn as running, so the handover verdict only comes on the NEXT
  // reconcile tick — and `whole`, read once as the ramp's initial state, arrived
  // after that mount and changed nothing. The transcript collapsed to
  // `SEGMENT_FIRST_PAINT` exactly as before for every handover that took more
  // than one tick.
  it('takes the whole trace even when it mounted before the handover', () => {
    const { container, rerender } = render(<AssistantMessage turn={finished} />);

    // Mounted cold: the ramp is holding everything but the tail.
    expect(container.textContent).not.toContain('step 0');

    rerender(<AssistantMessage turn={finished} whole />);

    for (let step = 0; step < 20; step += 1)
      expect(container.textContent).toContain(`step ${step}`);
  });

  // Regression, the same collapse deferred by one turn: `handedOverRowId` holds
  // ONE row, so the next turn's handover takes the flag away from this one. A
  // trace that showed everything only while the flag was up dropped back to the
  // tail the moment it moved on.
  it("keeps the whole trace after the flag moves to the next turn's row", () => {
    const { container, rerender } = render(<AssistantMessage turn={finished} />);
    rerender(<AssistantMessage turn={finished} whole />);
    rerender(<AssistantMessage turn={finished} />);

    expect(container.textContent).toContain('step 0');
    expect(container.textContent).toContain('step 19');
  });
});

describe('compact execution groups', () => {

  // Regression #216: the engine's empty-response explanation must survive trace filtering.
  it('shows an empty-response diagnosis without inventing a tool execution', () => {
    const diagnosis = 'Provider returned no executable tool call or answer text; nothing was executed.';
    const painted = render(
      <StepTrace
        whole
        steps={storySteps([{ position: 1, assistant_prose: diagnosis, blocks: [] }])}
      />,
    );
    expect(painted.getByText(diagnosis)).toBeVisible();
    expect(painted.container.querySelector('[data-execution-code]')).toBeNull();
    expect(painted.container.querySelector('[data-execution-activity]')).toBeNull();
  });

  it('keeps adjacent calls without stdout in one Code panel', () => {
    const painted = renderOpenSteps(
      <StepTrace
        whole
        steps={storySteps([
          {
            id: 'batch-1',
            position: 1,
            blocks: [
              { code: 'first_call()\nfirst_detail()', duration_ms: 10 },
              { code: 'second_call()', duration_ms: 20 },
            ],
          },
        ])}
      />,
    );
    expect(painted.container.querySelectorAll('[aria-label="Execution trace"]')).toHaveLength(1);
    expect(painted.queryAllByRole('button', { name: 'Copy code' })).toHaveLength(0);
    expect(painted.container.textContent).not.toContain('PYTHON');
    expect(painted.getByRole('tab', { name: 'Code', selected: true })).toBeVisible();
    // The digest row totals the time; CODE prints none.
    expect(painted.container.querySelector('[data-execution-code]')?.textContent).not.toContain('30ms');
    expect(painted.container.textContent).toContain('first_detail()');
    expect(painted.container.textContent).toContain('second_call()');
  });
});

// Progress notes are the only visible separators of a turn's work: the steps between two
// notes fold into one digest row, live and after the turn finishes. Opening the row shows
// their one reasoning band, their code and their Activity.
describe('steps between progress notes', () => {
  const note = 'Sources read; now the last batch.';
  const iterations = [
    {
      id: 'step-1',
      position: 1,
      run: { head: 1, kind: 'steps' as const },
      thinking: 'Read the sources first.',
      blocks: [{ code: 'read_first()', duration_ms: 10 }],
    },
    {
      id: 'step-2',
      position: 2,
      run: { head: 1, kind: 'steps' as const },
      thinking: 'One more source.',
      blocks: [{ code: 'read_second()', duration_ms: 10 }],
    },
    {
      id: 'step-3',
      position: 3,
      run: { head: 3, kind: 'steps' as const },
      assistant_prose: note,
      blocks: [
        { code: 'check()', duration_ms: 10 },
        { code: 'report()', duration_ms: 10 },
      ],
    },
  ];
  const traces = (root: HTMLElement) => [
    ...root.querySelectorAll('[aria-label="Execution trace"]'),
  ];
  // Each reasoning band, read as its paragraphs.
  const bands = (root: HTMLElement) =>
    [...root.querySelectorAll('[data-search-side="thinking"]')].map((band) =>
      [...band.querySelectorAll('p')].map((paragraph) => paragraph.textContent),
    );
  const follows = (before: Node, after: Node) =>
    Boolean(before.compareDocumentPosition(after) & Node.DOCUMENT_POSITION_FOLLOWING);
  const digests = (root: HTMLElement) => [
    ...root.querySelectorAll<HTMLButtonElement>('button[data-step-digest]'),
  ];
  const client = {
    attachmentUrl: async () => 'blob:none',
    retainAttachment: () => () => {},
  } as unknown as GatewayClient;
  const report: IterationAttachment = iterationAttachment({
    index: 0,
    iteration_id: 'step-2',
    filename: 'report.pdf',
    media_type: 'application/pdf',
    size: 2048,
  });
  const release: IterationAttachment = iterationAttachment({
    index: 1,
    iteration_id: 'step-2',
    filename: 'Release.live.ndjson',
    media_type: 'application/vnd.vis.live+ndjson',
    size: 2048,
  });
  // One settled read: its open steps show it as Activity, and the digest row does not count it.
  const read: ActivityProjection = {
    state: 'succeeded',
    counts: { running: 0, succeeded: 1, failed: 0, cancelled: 0 },
    rows: [
      {
        id: 'read-call',
        sequence: 1,
        operation: 'cat',
        presenter: 'observation',
        signal: 'observation',
        state: 'succeeded',
        summary: 'Read sources.md',
        duration_ms: 12,
        resources: [],
        evidence: [],
      },
    ],
  };

  it('joins code, output and Activity across steps, including output before a failure', () => {
    const steps = iterations.slice(0, 2).map((iteration, index) => ({
      ...iteration,
      blocks: [{ status: index === 1 ? 'failed' as const : 'done' as const,
        block_kind: 'code' as const,
        display_language: 'python',
        code: `run_${index + 1}()`,
        stdout: `output ${index + 1}\n`,
        error: index === 1 ? 'second call failed' : undefined,
        activity: structuredClone(read),
      }],
    }));
    const original = structuredClone(steps);
    const painted = renderOpenSteps(<StepTrace whole steps={storySteps(steps)} />);
    expect(painted.getAllByRole('tab', { name: 'Activity' })).toHaveLength(1);
    fireEvent.click(painted.getByRole('tab', { name: 'Code' }));
    const pairs = painted.container.querySelectorAll('[data-execution-result]');
    expect(pairs[0]).toHaveTextContent(/run_1\(\).*output 1/);
    expect(pairs[1]).toHaveTextContent(/run_2\(\).*output 2/);
    expect(painted.getByText('second call failed')).toBeVisible();
    expect(steps).toEqual(original);
  });

  it('combines the steps between notes into one Activity and one reasoning band', () => {
    const painted = renderOpenSteps(<StepTrace whole steps={storySteps(iterations)} />);
    const [first, second] = traces(painted.container);
    const noted = painted.getByText(note);
    expect(traces(painted.container)).toHaveLength(2);
    expect(bands(painted.container)).toEqual([['Read the sources first.', 'One more source.']]);
    expect(painted.container.textContent).toContain('One more source.');
    expect(follows(first, noted)).toBe(true);
    expect(follows(noted, second)).toBe(true);
  });

  // Regression: a step that produced an artifact opened a second Activity between the
  // same two notes, so one run of work read as two.
  it('keeps an artifact inside the Activity of its notes', () => {
    const produced = iterations.map((step) =>
      step.id === 'step-2' ? { ...step, attachments: [report] } : step,
    );
    const painted = renderOpenSteps(<StepTrace whole steps={storySteps(produced)} client={client} sid="s1" />);
    const [first, second] = traces(painted.container);
    const artifact = painted.getByRole('button', { name: 'report.pdf' });
    const noted = painted.getByText(note);
    expect(traces(painted.container)).toHaveLength(2);
    expect(follows(first, artifact)).toBe(true);
    expect(follows(artifact, noted)).toBe(true);
    expect(follows(noted, second)).toBe(true);
  });

  it('shows each note above one closed digest of its steps', () => {
    const painted = render(<StepTrace whole steps={storySteps(iterations)} />);
    const [first, second] = digests(painted.container);
    const noted = painted.getByText(note);
    expect(digests(painted.container).map((row) => row.getAttribute('aria-label'))).toEqual([
      'Expand steps: Code execution',
      'Expand steps: Code execution',
    ]);
    // Regression, user report: the row names what the calls did, not how many steps ran.
    const counted = digests(painted.container).map((row) => row.textContent);
    expect(counted).toEqual(['Code execution', 'Code execution']);
    // The measured time of the steps stands on the right of each row.
    expect(digests(painted.container).map((row) => row.nextElementSibling?.textContent)).toEqual([
      '20ms',
      '20ms',
    ]);
    expect(follows(first, noted)).toBe(true);
    expect(follows(noted, second)).toBe(true);
    expect(traces(painted.container)).toHaveLength(0);
    expect(bands(painted.container)).toEqual([]);
    expect(painted.container.textContent).not.toContain('read_first()');
  });

  // Regression, user report: each running step flashed its code below the closed digest
  // until it folded in. The digest row alone counts the running step now.
  it('keeps the running step inside a closed live digest', () => {
    const done = { code: 'print(1)', duration_ms: 45 };
    const waiting = { status: 'running' as const, code: 'wait_for_seal()' };
    const painted = render(
      <StepTrace
        whole
        live
        steps={storySteps([{ id: 'run', status: 'running', blocks: [done, waiting] }])}
      />,
    );
    const digest = painted.getByRole('button', { name: /^Expand steps/ });
    expect(digest).toHaveAttribute('aria-expanded', 'false');
    expect(digest).toHaveAccessibleName(/running/);
    expect(painted.container.textContent).not.toContain('wait_for_seal()');
    expect(painted.queryByRole('button', { name: /code$/ })).toBeNull();
    painted.rerender(
      <StepTrace
        whole
        live
        steps={storySteps([
          { id: 'run', blocks: [done, { code: 'wait_for_seal()', duration_ms: 300_000 }] },
        ])}
      />,
    );
    expect(painted.container.textContent).not.toContain('wait_for_seal()');
  });

  it.each([
    ['Checking routes, then tests', 'Checking routes, then tests'],
    ['Checking routes, then reviewing every remaining test across all supported platforms.', 'Checking routes'],
    ['Checking 1,000 routes, then reviewing every remaining test across all supported platforms.', 'Checking 1,000 routes'],
    // User request: a thinking caption ends at its first full stop.
    ['Checking the routes. Then I read the tests.', 'Checking the routes.'],
    ['Is it v1.2 or e.g. a fork? Read the log.', 'Is it v1.2 or e.g. a fork?'],
  ])('shortens only long thinking captions at a comma: %s', (thinking, title) => {
    const view = render(<StepTrace whole steps={storySteps([{ id: 'solo', thinking, blocks: [] }])} />);
    const button = view.getByRole('button', { name: 'Expand steps: ' + title });
    fireEvent.click(button);
    expect(view.container).toHaveTextContent(thinking);
  });

  it('does not end a thinking caption at a list number', () => {
    const view = render(<StepTrace whole steps={storySteps([{ id: 'solo', thinking: '1. Check the file. 2. Run it.', blocks: [] }])} />);
    expect(view.getByRole('button', { name: 'Expand steps: 1. Check the file.' })).toBeVisible();
  });

  // User report: thinking right under `Vis` stood lower than text, by the padding of its own row.
  it('pulls a digest that opens the turn up to the line where text starts', () => {
    const step = { id: 'solo', thinking: 'Plan it.', blocks: [] };
    const view = render(<StepTrace whole steps={storySteps([step])} />);
    const section = () => view.container.querySelector('[data-digest-row]')!.closest('section')!;
    expect(section()).toHaveClass('first:-mt-(--layout-control)');
    view.rerender(<StepTrace whole steps={storySteps([{ ...step, assistant_prose: 'A note.' }])} />);
    expect(section()).not.toHaveClass('first:-mt-(--layout-control)');
  });

  it('uses the first nonblank summary line and leaves the rest folded', () => {
    const thinking = '\n  **Checking routes**\r\n\n## Later heading\nDetails here.';
    const view = render(<StepTrace whole steps={storySteps([{ id: 'solo', thinking, blocks: [] }])} />);
    const button = view.getByRole('button', { name: 'Expand steps: Checking routes' });
    expect(view.queryByText('Later heading')).toBeNull();
    fireEvent.click(button);
    expect(view.container).toHaveTextContent('Details here.');
  });

  // Regression, user report: thinking without code painted loose, then jumped into the digest
  // once code came. The digest keeps the thought folded when code arrives.
  it.each([false, true])('keeps thinking without code inside a closed digest (live: %s)', (live) => {
    const thought = 'Plan the queue change.';
    const painted = render(
      <StepTrace whole live={live} steps={storySteps([{ id: 'think', thinking: thought, blocks: [] }])} />,
    );
    expect(painted.container.querySelectorAll('[data-step-digest]')).toHaveLength(1);
    expect(painted.getByRole('button', { name: 'Expand steps: Plan the queue change.' })).toBeInTheDocument();
    expect(painted.getByText(thought)).toBeVisible();
    painted.rerender(
      <StepTrace
        whole
        live={live}
        steps={storySteps([{ id: 'think', thinking: thought, blocks: [{ code: 'print(1)', duration_ms: 12 }] }])}
      />,
    );
    const digest = painted.getByRole('button', { name: 'Expand steps: Code execution' });
    expect(painted.container.querySelectorAll('[data-step-digest]')).toHaveLength(1);
    expect(painted.container.textContent).not.toContain(thought);
    fireEvent.click(digest);
    expect(painted.getByRole('tab', { name: 'Thinking', selected: true })).toBeVisible();
    expect(painted.container.querySelector('[data-code-body]')).toBeNull();
    expect(painted.container.textContent).toContain(thought);
  });

  // Regression, user report: on a phone the 44px digest row left a wide gap around each
  // digest. The row looks as tall as with a mouse; only its hit area grows for touch.
  it('keeps digest rows as tight on touch as with a mouse', () => {
    const painted = render(
      <StepTrace
        whole
        steps={storySteps([
          { id: 'one', assistant_prose: 'First note.', blocks: [{ code: 'print(1)', duration_ms: 12 }] },
          { id: 'two', blocks: [{ code: 'print(2)', duration_ms: 12 }] },
        ])}
      />,
    );
    const rows = [...painted.container.querySelectorAll<HTMLElement>('button[data-step-digest]')];
    expect(rows.length).toBeGreaterThan(0);
    for (const row of rows) {
      expect(row).toHaveClass('min-h-6', 'rhythm-row', 'after:-inset-y-2.5', 'mouse:after:inset-y-0');
      // User screenshot: a titled digest broke its counts onto a second line on a phone.
      expect(row).not.toHaveClass('max-sm:flex-wrap');
      expect(row).not.toHaveClass('min-h-11');
      expect(row.parentElement).toHaveClass('isolate');
      const section = row.closest('section')!;
      expect(section.className).not.toMatch(/-mt-(--layout-md)\.5|pb-(--layout-md)\.5/);
    }
  });

  // Regression, user report: a provider 401 showed an empty RAW EXECUTION step above its error.
  it('paints no execution step for a failed model call', () => {
    const failed = { id: 'failed', position: 1, status: 'failed' as const, duration_ms: 0 };
    const painted = render(<StepTrace whole steps={storySteps([failed])} />);
    expect(painted.container.querySelectorAll('[data-step-digest]')).toHaveLength(0);
    painted.rerender(
      <StepTrace whole steps={storySteps([{ ...failed, thinking: 'Plan the call.' }])} />,
    );
    // Thinking alone still gets its digest; the row never says `reasoning`.
    expect(painted.getAllByRole('button', { name: 'Expand steps: Plan the call.' })).toHaveLength(1);
    expect(painted.container.textContent).not.toContain('reasoning');
  });

  it('opens a digest to show the thinking, code and Activity of its steps', () => {
    const observed = iterations.map((step) =>
      step.id === 'step-2'
        ? { ...step, blocks: [{ code: 'read_second()', duration_ms: 10, activity: read }] }
        : step,
    );
    const painted = render(<StepTrace whole steps={storySteps(observed)} />);
    const [first, second] = digests(painted.container);
    expect(first).toHaveAttribute(
      'aria-label',
      'Expand steps: Activity: 1 observation',
    );
    fireEvent.click(first);
    expect(painted.getByRole('tab', { name: 'Activity', selected: true })).toBeVisible();
    expect(painted.getByLabelText('Operation groups')).toBeVisible();
    expect(painted.queryByRole('button', { name: 'Expand Activity' })).toBeNull();
    expect(painted.container.querySelector('[data-execution-code]')).toBeNull();
    fireEvent.click(painted.getByRole('tab', { name: 'Thinking' }));
    const band = painted.container.querySelector('[data-search-side="thinking"]')!;
    expect(first).toHaveAttribute('aria-expanded', 'true');
    expect(first).toHaveAttribute(
      'aria-label',
      'Collapse steps: Activity: 1 observation',
    );
    expect(second).toHaveAttribute('aria-expanded', 'false');
    expect(bands(painted.container)).toEqual([['Read the sources first.', 'One more source.']]);
    expect(follows(first, band)).toBe(true);
    fireEvent.click(painted.getByRole('tab', { name: 'Code' }));
    expect(painted.container.querySelector('[data-code-number]')).toBeNull();
    const code = painted.getByRole('tabpanel').textContent;
    expect(code).toContain('read_first()');
    expect(code).toContain('read_second()');
    expect(painted.container.querySelector('[data-search-side="thinking"]')).toBeNull();
    fireEvent.click(painted.getByRole('tab', { name: 'Activity' }));
    expect(traces(painted.container)).toHaveLength(1);
    expect(painted.container.textContent).not.toContain('check()');
    expect(painted.getAllByText(note)).toHaveLength(1);
    fireEvent.click(first);
    expect(traces(painted.container)).toHaveLength(0);
    expect(bands(painted.container)).toEqual([]);
  });

  // Regression, user screenshot: a closed digest leaked a separate Failed card.
  it.each([false, true])('keeps failures inside the digest and files visible (live: %s)', (live) => {
    const failed = iterations.map((step) =>
      step.id === 'step-2'
        ? {
            ...step,
            attachments: [report],
            blocks: [{ status: 'failed' as const, code: 'read_second()', duration_ms: 10, error: 'missing source' }],
          }
        : step,
    );
    const painted = render(
      <StepTrace whole live={live} steps={storySteps(failed)} client={client} sid="s1" />,
    );
    const [first] = digests(painted.container);
    expect(painted.queryByText('missing source')).toBeNull();
    expect(first).toHaveAttribute('aria-label', 'Expand steps: Attached report.pdf: 1 failed');
    expect(painted.getByRole('button', { name: 'report.pdf' })).toBeVisible();
    expect(traces(painted.container)).toHaveLength(0);
    expect(painted.container.textContent).not.toContain('read_second()');
    fireEvent.click(first);
    expect(painted.getByText('missing source')).toBeVisible();
    fireEvent.click(first);
    expect(painted.queryByText('missing source')).toBeNull();
    expect(painted.getByRole('button', { name: 'report.pdf' })).toBeVisible();
  });

  it.each(
    [
      { live: false, state: 'missing' },
      { live: true, state: 'empty' },
      { live: false, state: 'succeeded' },
      { live: true, state: 'failed' },
      { live: false, state: 'cancelled' },
    ] as const,
  )('counts an execution failure once with $state Activity (live: $live)', ({ live, state }) => {
    const activity: ActivityProjection | undefined =
      state === 'missing'
        ? undefined
        : {
            state: state === 'empty' ? 'succeeded' : state,
            counts: {
              running: 0,
              succeeded: state === 'succeeded' ? 1 : 0,
              failed: state === 'failed' ? 1 : 0,
              cancelled: state === 'cancelled' ? 1 : 0,
            },
            rows: state === 'empty' ? [] : [{ ...read.rows[0], signal: 'generic', state }],
          };
    const completed: ActivityProjection = {
      ...read,
      counts: { running: 0, succeeded: 3, failed: 0, cancelled: 0 },
      rows: (['mutation', 'observation', 'observation'] as const).map((signal, index) => ({
        ...read.rows[0],
        id: `completed-${index}`,
        sequence: index + 1,
        signal,
      })),
    };
    const painted = render(
      <StepTrace
        whole
        live={live}
        steps={storySteps([
          {
            id: 'step-1',
            position: 1,
            blocks: [
              { code: 'read_sources()', duration_ms: 559, activity: completed },
              { status: 'failed' as const, code: 'check()', duration_ms: 163, error: 'check failed', activity },
            ],
          },
        ])}
      />,
    );
    const [digest] = digests(painted.container);
    const count = state === 'cancelled' ? '1 cancelled' : '1 failed';
    expect(digest).toHaveAttribute(
      'aria-label',
      `Expand steps: Execution ${state === 'cancelled' ? 'cancelled' : 'failed'}: 1 mutation · 2 observations · ${count}`,
    );
    expect(digest.querySelector('.text-err-ink')).toHaveTextContent(count);
    expect(digest.parentElement).toHaveTextContent('722ms');
    expect(digest.lastElementChild).toHaveClass('ml-auto', 'text-right');
  });

  // Regression, user report: opening the steps must keep their live control and count.
  it.each([1, 2])('keeps the control for %i recorded runs when the steps open', (count) => {
    const records = Array.from({ length: count }, (_, index) => ({
      ...release,
      index,
      filename: `Release ${index + 1}.live.ndjson`,
    }));
    const recorded = iterations.map((step) =>
      step.id === 'step-2' ? { ...step, attachments: records } : step,
    );
    const painted = render(
      <StepTrace whole steps={storySteps(recorded)} client={client} sid="s1" />,
    );
    const name = `Release ${count}`;
    const label = count > 1 ? `${count} live` : 'live';
    const control = painted.getByRole('button', { name: `Open live recording: ${name}` });
    const digest = digests(painted.container)[0];
    expect(control).toHaveTextContent(new RegExp(`^${label}$`));
    expect(digest.parentElement).toContainElement(control);
    expect(painted.queryByRole('button', { name: `Open run ${name}` })).toBeNull();
    fireEvent.click(control);
    fireEvent.click(painted.getByRole('button', { name: `Close ${name}` }));
    fireEvent.click(digest);
    expect(control).toBeVisible();
    expect(control).toHaveTextContent(new RegExp(`^${label}$`));
    expect(painted.getByRole('button', { name: `Open run ${name}` })).toBeInTheDocument();
    fireEvent.click(control);
    expect(painted.getAllByRole('button', { name: `Close ${name}` })).toHaveLength(1);
    fireEvent.click(painted.getByRole('button', { name: `Close ${name}` }));
    fireEvent.click(digest);
    expect(control).toBeVisible();
    expect(control).toHaveTextContent(new RegExp(`^${label}$`));
  });
});

// Regression: the user transcript discarded every non-media attachment.
describe('user log attachments', () => {
  it('names the author and version of a file that came from Council', () => {
    const file = { source: 'user' as const, media_type: 'text/markdown', base64: btoa('Activations'), size: 11 };
    const { container } = render(
      <UserMessage
        attachments={[
          { ...file, filename: 'result.md', origin: { author: 'Bob', delivery: 'delivery-1', version: 3 } },
          { ...file, filename: 'own.md' },
        ]}
      >{''}</UserMessage>,
    );
    expect(container.textContent?.match(/From Bob · version 3/g)).toHaveLength(1);
    expect(container.textContent).toContain('own.md');
  });

  it('shows log files without prose, and never treats them as images', () => {
    const view = render(
      <UserMessage
        attachments={[
          {
            source: 'user',
            filename: 'vis-diagnostics.jsonl.gz',
            media_type: 'application/gzip',
            base64: 'H4sIAAAAAAAA/w==',
            size: 10,
          },
          {
            source: 'user',
            filename: 'vis-diagnostics.jsonl',
            media_type: 'application/x-ndjson',
            base64: 'e30K',
            size: 3,
          },
          {
            source: 'tool',
            filename: 'not-user.gz',
            media_type: 'application/gzip',
            base64: 'H4sI',
          },
        ]}
      >
        {''}
      </UserMessage>,
    );
    expect(view.getByText('vis-diagnostics.jsonl.gz')).toBeVisible();
    expect(view.getByText('vis-diagnostics.jsonl')).toBeVisible();
    expect(view.queryByText('not-user.gz')).toBeNull();
    expect(view.container.querySelector('img, audio, video')).toBeNull();
  });
});

// Regression: hands-free records must not expose their JSON or repeat spoken text.
describe('typed hands-free content', () => {
  it('renders conversation once as plain text and keeps visuals rich', async () => {
    const spoken = 'The diagram is ready.';
    const view = render(<AssistantMessage turn={{
      turn_id: 'presentation', status: 'completed',
      content: [
        { id: 'conversation', type: 'conversation', phase: 'answer', text: spoken },
        { id: 'visual', type: 'visual', markdown: '**Details**\n\n[Guide](https://example.com)\n\n```mermaid\ngraph TD; A-->B;\n```' },
      ],
      ...storyTrace([{ position: 0, assistant_prose: spoken }]),
    }} />);
    expect(view.getAllByText(spoken)).toHaveLength(1);
    expect(view.getByText('Details').tagName).toBe('STRONG');
    expect(view.getByRole('link', { name: 'Guide' })).toHaveAttribute('href', 'https://example.com');
    expect(view.container.querySelector('[data-speech-block]')).toBeNull();
    expect(await view.findByRole('img', { name: 'Diagram' })).toBeInTheDocument();
    expect(view.container.textContent).not.toContain('"type":"conversation"');
  });

  it('does not parse conversation text as Markdown', () => {
    const view = render(<ContentBlockView block={{ id: 'plain', type: 'conversation', phase: 'answer', text: '_literal_' }} />);
    expect(view.getByText('_literal_')).toBeInTheDocument();
    expect(view.container.querySelector('em')).toBeNull();
  });

  it('hides explicit silence without falling back to the raw answer', () => {
    const html = renderToStaticMarkup(<AssistantMessage turn={{
      turn_id: 'silent', ...storyTrace(), status: 'completed', request: null,
      content: [{ id: 'silence', type: 'silence', reason: 'user_requested' }],
    }} />);
    expect(html).not.toContain('user_requested');
  });
});

// Regression: durable hands-free history must retain progress without exposing raw records.
describe('durable presentation history', () => {
  const progress = { id: 'progress', type: 'conversation' as const, phase: 'progress' as const, text: 'I am checking the result.' };
  const visual = { id: 'visual-history', type: 'visual' as const, markdown: '**Earlier diagram notes**' };
  const answer = { id: 'answer', type: 'conversation' as const, phase: 'answer' as const, text: 'The result is complete.' };

  it('restores progress and visuals and deduplicates final canonical ids', () => {
    const turn = {
      turn_id: 'history', status: 'completed' as const, content: [answer],
      ...storyTrace([
        { position: 0, presentation_content: [progress, visual], assistant_prose: 'RAW JSON MUST NOT DISPLAY' },
        { position: 1, presentation_content: [{ ...progress }, { ...answer }] },
      ]),
    };
    const view = render(<AssistantMessage turn={turn} whole />);
    expect(view.getAllByText(progress.text)).toHaveLength(1);
    expect(view.getAllByText(answer.text)).toHaveLength(1);
    expect(view.getByText('Earlier diagram notes').tagName).toBe('STRONG');
    expect(view.container.textContent).not.toContain('RAW');
  });

  it('renders recovered iteration records without a final answer block', () => {
    const view = render(<AssistantMessage turn={{
      turn_id: 'recovered', status: 'running', content: [],
      ...storyTrace([{ position: 0, presentation_content: [progress, visual] }]),
    }} whole />);
    expect(view.getByText(progress.text)).toBeInTheDocument();
    expect(view.getByText('Earlier diagram notes')).toBeInTheDocument();
    expect(view.container.textContent).not.toContain('RAW');
  });

  it('does not repeat a final block after the answer arrives', () => {
    const iteration = { position: 0, presentation_content: [answer] };
    const view = render(<AssistantMessage turn={{ turn_id: 'live-history', status: 'running', ...storyTrace([iteration]) }} whole />);
    expect(view.getAllByText(answer.text)).toHaveLength(1);
    view.rerender(<AssistantMessage turn={{ turn_id: 'live-history', status: 'completed', ...storyTrace([iteration]), content: [answer] }} whole />);
    expect(view.getAllByText(answer.text)).toHaveLength(1);
  });
});

it('makes a paragraph of the words after a blank line and omits trailing blank rows in a request', () => {
  const view = render(<UserMessage>{'One\n\nTwo\r\n  \r\n'}</UserMessage>);
  const lines = view.container.querySelectorAll('.type-request p');
  expect(Array.from(lines, line => line.textContent)).toEqual(['One', 'Two']);
});

describe('cancelled transcript', () => {
  const note = 'Checking the file links.';
  function cancelled(markdown: string) {
    return render(<AssistantMessage whole turn={{
      turn_id: 'stop', status: 'cancelled',
      ...storyTrace([
        { run: { head: 1, kind: 'steps' }, thinking: 'Earlier thought.' },
        { run: { head: 2, kind: 'steps' }, status: 'cancelled', thinking: 'Last thought.', assistant_prose: note },
      ]),
      content: [{ type: 'prose', id: 'partial', markdown }],
    }} />);
  }

  it('folds a repeated closing note into the previous digest', async () => {
    const view = cancelled(note);
    expect(view.container.textContent).not.toContain(note);
    const buttons = view.container.querySelectorAll('[data-step-digest]');
    expect(buttons).toHaveLength(1);
    fireEvent.click(buttons[0]);
    await waitFor(() => expect(view.container.textContent).toContain(note));
    expect(view.container.textContent).toContain('Last thought.');
    expect(view.container.textContent?.split(note)).toHaveLength(2);
  });

  it('keeps a distinct partial answer and uses transcript type for the stop line', () => {
    const view = cancelled('Partial result.');
    expect(view.getByText('Partial result.')).toBeVisible();
    expect(view.container.querySelector('.type-transcript [aria-hidden=true]')?.textContent).toBe('Cancelled by user.');
  });
});
