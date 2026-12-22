// @vitest-environment jsdom
import { fireEvent, render } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import type { TranscriptTurn } from '../lib/types';
import { AssistantMessage } from './ChatContent';

const goalTurn: TranscriptTurn = {
  turn_id: 'goal-usage',
  request: '/goal Verify the usage footer',
  status: 'completed',
  content: [{ id: 'goal-answer', type: 'prose', markdown: 'Goal verified.' }],
  provider: 'openai',
  model: 'gpt-test',
  input_tokens: 100,
  output_tokens: 20,
  input_cache_read_tokens: 70,
  total_cost: 0.0123,
  duration_ms: 1_200,
};

function footerWidth(width: number) {
  vi.spyOn(HTMLElement.prototype, 'clientWidth', 'get').mockReturnValue(width);
  vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (this: HTMLElement) {
    const sample = this.tagName === 'SPAN' && this.parentElement?.parentElement?.tagName === 'FOOTER';
    return new DOMRect(340, 400, sample ? 7 : 16, 16);
  });
}

describe('goal usage footer', () => {
  it.each(['openai-codex', 'anthropic-coding-plan', 'google', 'custom'])(
    'keeps the complete %s route at every width',
    (provider) => {
      footerWidth((provider.length + '/model, ~$0.0123, 1.2s'.length) * 7 + 16);
      const meta_summary = provider + '/model · 100→20 (cached 70) · 42.6 tok/s · ~$0.0123 · 1.2s';
      const view = render(<AssistantMessage turn={{ ...goalTurn, meta_summary }} />);
      const full = provider + '/model, 100→20 ↺ 70, 42.6 tok/s, ~$0.0123, 1.2s';
      expect(view.container.querySelector('footer')).toHaveTextContent(provider + '/model, ~$0.0123, 1.2s');
      const button = view.getByRole('button', { name: 'Usage details' });
      fireEvent.click(button);
      expect(view.getByRole('dialog')).toHaveTextContent(full);
    },
  );

  afterEach(() => vi.restoreAllMocks());

  // User request 2026-12-18: the details spanned the whole message and read too long.
  // The panel is as wide as its one line and ends at the icon.
  it('sizes the usage details to their line and right-aligns them to the icon', () => {
    footerWidth(200);
    vi.spyOn(HTMLElement.prototype, 'offsetWidth', 'get').mockReturnValue(200);
    const view = render(<AssistantMessage turn={goalTurn} />);
    fireEvent.click(view.getByRole('button', { name: 'Usage details' }));
    const dialog = view.getByRole('dialog');
    expect(dialog).toHaveClass('w-max');
    expect(dialog.style.getPropertyValue('--menu-width')).toBe('');
    expect(dialog.style.getPropertyValue('--menu-left')).toBe('156px');
  });

  it('includes the full route in compact details', () => {
    footerWidth(320);
    const meta_summary = 'anthropic/claude-opus-5-5  ·  414.3k→5.2k (cached 404k)  ·  89.3 tok/s  ·  ~$0.7816  ·  3m 46s';
    const view = render(<AssistantMessage turn={{ ...goalTurn, meta_summary }} />);
    fireEvent.click(view.getByRole('button', { name: 'Usage details' }));
    // User request 2026-12-18: the details read as one line, not a list.
    const rows = [...view.getByRole('dialog').children].map((row) => row.textContent);
    expect(rows).toEqual(['anthropic/claude-opus-5-5, 414.3k→5.2k ↺ 404k, 89.3 tok/s, ~$0.7816, 3m 46s']);
    expect(view.getByRole('dialog').firstElementChild).toHaveClass('wrap-anywhere');
  });

  it('drops the details icon when the phone line already shows every stat', () => {
    const view = render(<AssistantMessage turn={{ ...goalTurn, meta_summary: 'Local  ·  ~$0.01  ·  2s' }} />);
    expect(view.queryByRole('button', { name: 'Usage details' })).toBeNull();
  });

  // Regression: the gateway joins its summary with two spaces around the dot, and the phone
  // line split on one, so it showed the model alone.
  it('keeps cost and time on the phone line for a gateway summary', () => {
    footerWidth(320);
    const meta_summary = 'anthropic/claude-opus-5-5  ·  414.3k→5.2k (cached 404k)  ·  89.3 tok/s  ·  ~$0.7816  ·  3m 46s';
    const view = render(<AssistantMessage turn={{ ...goalTurn, meta_summary }} />);
    const phone = view.getByRole('button', { name: 'Usage details' }).parentElement!;
    expect(phone).toHaveTextContent('anthropic/claude-opus-5-5, ~$0.7816, 3m 46s');
  });

  it('keeps the model when only the provider and extra stats need to move into details', () => {
    footerWidth(280);
    const meta_summary = 'anthropic-coding-plan/claude-sonnet-5-5 · 100→20 · ~$0.2401 · 2m 49s';
    const view = render(<AssistantMessage turn={{ ...goalTurn, meta_summary }} />);
    expect(view.container.querySelector('footer')?.textContent).toBe('claude-sonnet-5-5, ~$0.2401, 2m 49s');
    fireEvent.click(view.getByRole('button', { name: 'Usage details' }));
    expect(view.getByRole('dialog')).toHaveTextContent('anthropic-coding-plan/claude-sonnet-5-5, 100→20, ~$0.2401, 2m 49s');
  });

  // Regression: on phones the stats wrapped onto a second line.
  it('keeps the stats on one line at every width', () => {
    const view = render(<AssistantMessage turn={goalTurn} />);
    const line = view.container.querySelector('footer > div');
    expect(line).toHaveClass('whitespace-nowrap');
    expect(line).not.toHaveClass('wrap-anywhere');
  });

  // User request 2026-12-18: copy and fork showed twice, then took a row of their own.
  // One group shares the stats line and is no taller than it; the stats truncate, not wrap.
  it('puts one copy and fork group on the stats line, as tall as that line', () => {
    const view = render(<AssistantMessage turn={goalTurn} onFork={() => {}} />);
    const groups = view.container.querySelectorAll('[data-message-actions]');
    expect(groups).toHaveLength(1);
    const footer = groups[0].nextElementSibling;
    expect(footer?.tagName).toBe('FOOTER');
    expect(footer).toHaveClass('type-turn-meta', 'min-w-0', 'ml-auto');
    expect(groups[0].parentElement).toHaveClass('flex', 'items-center');
    expect(groups[0].parentElement).not.toHaveClass('flex-col');
    // User request 2026-12-18: no box around the icons; the row gap spaces them.
    expect(groups[0]).toHaveClass('icon-row');
    for (const button of groups[0].querySelectorAll('button')) {
      expect(button).toHaveClass('size-auto', 'hover:bg-transparent', 'icon-control');
      expect(button).not.toHaveClass('size-6', 'hover:bg-hover');
    }
  });

  it('shows the measured generation rate before cost on a completed reply', () => {
    const view = render(<AssistantMessage turn={{ ...goalTurn, request: 'Hello', tokens_per_second: 42.56 }} />);
    expect(view.container.querySelector('footer')).toHaveTextContent('100→20 ↺ 70, 42.6 tok/s, ~$0.0123');
  });

  it.each([undefined, 0, -1, Infinity])('omits unavailable generation rate %s', (tokens_per_second) => {
    const view = render(<AssistantMessage turn={{ ...goalTurn, tokens_per_second }} />);
    expect(view.container.querySelector('footer')).not.toHaveTextContent('tok/s');
  });

  // Regression: /goal invokes the model loop, not a command-only response.
  it.each(['/goal Verify the usage footer', '/goal --resume', '  /goal Verify the usage footer'])(
    'shows provider, model, tokens and cost after %j completes',
    (request) => {
      const view = render(<AssistantMessage turn={{ ...goalTurn, request }} />);
      expect(view.container).toHaveTextContent('Goal verified.');
      const footer = view.container.querySelector('footer');
      expect(footer).toHaveTextContent('openai/gpt-test');
      expect(footer).toHaveTextContent('100→20 ↺ 70');
      expect(footer).toHaveTextContent('~$0.0123');
    },
  );

  it.each(['cancelled', 'error'])('keeps spent usage on a %s goal turn', (status) => {
    const view = render(<AssistantMessage turn={{ ...goalTurn, status }} />);
    expect(view.container.querySelector('footer')).toHaveTextContent('100→20 ↺ 70');
    expect(view.container.querySelector('footer')).toHaveTextContent('~$0.0123');
  });

  it('keeps the persisted summary and actual routing after restoring a goal turn', () => {
    const meta = 'openai/gpt-actual · 100→20 (cached 70) · 42.6 tok/s · ~$0.0123 · 1.2s';
    const view = render(
      <AssistantMessage
        turn={{ ...goalTurn, meta_summary: meta, llm_actual: { provider: 'openai', model: 'gpt-actual' } }}
      />,
    );
    expect(view.container.querySelector('footer')).toHaveClass('type-turn-meta');
    expect(view.container.querySelector('footer')).toHaveTextContent(
      'openai/gpt-actual, 100→20 ↺ 70, 42.6 tok/s, ~$0.0123, 1.2s',
    );
  });

  it.each([
    { input_tokens: 100, total_cost: 0 },
    { input_tokens: 0, total_cost: 0.0123 },
  ])('shows a footer when either tokens or cost records provider work: %j', (usage) => {
    const view = render(
      <AssistantMessage turn={{ ...goalTurn, output_tokens: 0, input_cache_read_tokens: 0, ...usage }} />,
    );
    expect(view.container.querySelector('footer')).toHaveTextContent('openai/gpt-test');
  });

  it.each(['/goal', '/goal --pause', '/goal --cancel', '/reload', '!printf ok'])(
    'omits model metadata for %j without provider usage',
    (request) => {
      const view = render(
        <AssistantMessage
          turn={{ ...goalTurn, request, input_tokens: 0, output_tokens: 0, total_cost: 0 }}
        />,
      );
      expect(view.container.querySelector('footer')).not.toBeInTheDocument();
    },
  );

  it.each(['running', 'streaming', 'queued', 'pending'])(
    'does not show a finished summary while a goal is %s',
    (status) => {
      const view = render(<AssistantMessage turn={{ ...goalTurn, status }} />);
      expect(view.container.querySelector('footer')).not.toBeInTheDocument();
    },
  );
});

it('measures a shared footer width once for 200 messages with different usage', () => {
  footerWidth(280);
  const read = vi.spyOn(HTMLElement.prototype, 'clientWidth', 'get');
  const view = render(<div className="transcript-column">
    {Array.from({ length: 200 }, (_, i) => (
      <AssistantMessage key={i} turn={{ ...goalTurn, turn_id: String(i), input_tokens: i + 1 }} />
    ))}
  </div>);
  expect(view.container.querySelectorAll('footer')).toHaveLength(200);
  expect(read.mock.instances.filter(node => (node as HTMLElement).closest('footer'))).toHaveLength(1);
  expect(view.container.querySelectorAll('[data-sample]')).toHaveLength(0);
  vi.restoreAllMocks();
});
