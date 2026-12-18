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

describe('goal usage footer', () => {
  it.each([undefined, 'openai/gpt-test · 42.6 tok/s'])(
    'hides only the provider prefix on phones (summary: %s)',
    (meta_summary) => {
      const view = render(<AssistantMessage turn={{ ...goalTurn, meta_summary }} />);
      const prefix = view.container.querySelector('footer span');
      expect(prefix).toHaveClass('hidden', 'sm:inline');
      expect(prefix?.textContent).toBe('openai/');
      expect(prefix?.nextSibling?.textContent).toMatch(/^gpt-test · /);
    },
  );

  // User request 2026-12-18: on a phone the line shows model and time; an icon opens every stat.
  it('shows only model and time on a phone and opens every stat from the icon', () => {
    const view = render(<AssistantMessage turn={goalTurn} />);
    const desktop = view.container.querySelector('footer > div');
    expect(desktop).toHaveClass('max-sm:hidden');
    const button = view.getByRole('button', { name: 'Usage details' });
    const phone = button.parentElement!;
    expect(phone).toHaveClass('sm:hidden');
    expect(phone).toHaveTextContent(/^gpt-test · ~\$0\.0123 · 1\.2s$/);
    fireEvent.click(button);
    const dialog = view.getByRole('dialog');
    // User request 2026-12-18: the details read at footer size, with room around their text.
    expect(dialog).toHaveClass('text-meta', 'leading-5', 'px-3', 'py-2');
    // User request 2026-12-18: the details add only what the line leaves out.
    expect(dialog).toHaveTextContent(/^100→20 ↺ 70$/);
  });

  afterEach(() => vi.restoreAllMocks());

  // User request 2026-12-18: the details hugged their text on a phone, then stopped at the
  // footer text. They span the whole message column.
  it('spans the usage details across the message column', () => {
    vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockImplementation(function (this: HTMLElement) {
      const icon = this.getAttribute('aria-label') === 'Usage details';
      const column = this.tagName === 'ARTICLE';
      const box = icon ? { left: 340, right: 356, width: 16 } : column ? { left: 14, right: 356, width: 342 } : { left: 116, right: 356, width: 240 };
      return { ...box, top: 400, bottom: 416, height: 16, x: box.left, y: 400, toJSON: () => ({}) } as DOMRect;
    });
    const view = render(<AssistantMessage turn={goalTurn} />);
    fireEvent.click(view.getByRole('button', { name: 'Usage details' }));
    const dialog = view.getByRole('dialog');
    expect(dialog.style.getPropertyValue('--menu-width')).toBe('342px');
    expect(dialog.style.getPropertyValue('--menu-left')).toBe('14px');
  });

  it('lists only the stats the phone line leaves out', () => {
    const meta_summary = 'anthropic/claude-opus-5-5  ·  414.3k→5.2k (cached 404k)  ·  89.3 tok/s  ·  ~$0.7816  ·  3m 46s';
    const view = render(<AssistantMessage turn={{ ...goalTurn, meta_summary }} />);
    fireEvent.click(view.getByRole('button', { name: 'Usage details' }));
    // User request 2026-12-18: the details read as one line, not a list.
    const rows = [...view.getByRole('dialog').children].map((row) => row.textContent);
    expect(rows).toEqual(['414.3k→5.2k ↺ 404k · 89.3 tok/s']);
    expect(view.getByRole('dialog').firstElementChild).toHaveClass('whitespace-nowrap');
  });

  it('drops the details icon when the phone line already shows every stat', () => {
    const view = render(<AssistantMessage turn={{ ...goalTurn, meta_summary: 'openai/gpt-test  ·  ~$0.01  ·  2s' }} />);
    expect(view.queryByRole('button', { name: 'Usage details' })).toBeNull();
  });

  // Regression: the gateway joins its summary with two spaces around the dot, and the phone
  // line split on one, so it showed the model alone.
  it('keeps cost and time on the phone line for a gateway summary', () => {
    const meta_summary = 'anthropic/claude-opus-5-5  ·  414.3k→5.2k (cached 404k)  ·  89.3 tok/s  ·  ~$0.7816  ·  3m 46s';
    const view = render(<AssistantMessage turn={{ ...goalTurn, meta_summary }} />);
    const phone = view.getByRole('button', { name: 'Usage details' }).parentElement!;
    expect(phone).toHaveTextContent(/^claude-opus-5-5 · ~\$0\.7816 · 3m 46s$/);
  });

  // Regression: on phones the stats wrapped onto a second line.
  it('keeps the stats on one line at every width', () => {
    const view = render(<AssistantMessage turn={goalTurn} />);
    const line = view.container.querySelector('footer > div');
    expect(line).toHaveClass('overflow-hidden', 'text-ellipsis', 'whitespace-nowrap');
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
    expect(footer).toHaveClass('leading-4', 'min-w-0', 'ml-auto');
    expect(groups[0].parentElement).toHaveClass('flex', 'items-center');
    expect(groups[0].parentElement).not.toHaveClass('flex-col');
    // User request 2026-12-18: no box around the icons; the row gap spaces them.
    expect(groups[0]).toHaveClass('gap-4');
    for (const button of groups[0].querySelectorAll('button')) {
      expect(button).toHaveClass('size-auto', 'hover:bg-transparent', 'after:-inset-x-2');
      expect(button).not.toHaveClass('size-6', 'hover:bg-hover');
    }
  });

  it('shows the measured generation rate before cost on a completed reply', () => {
    const view = render(<AssistantMessage turn={{ ...goalTurn, request: 'Hello', tokens_per_second: 42.56 }} />);
    expect(view.container.querySelector('footer')).toHaveTextContent('100→20 ↺ 70 · 42.6 tok/s · ~$0.0123');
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
    expect(view.container.querySelector('footer')).toHaveClass('text-meta', 'mouse:text-ui');
    expect(view.container.querySelector('footer')).toHaveTextContent(
      'openai/gpt-actual · 100→20 ↺ 70 · 42.6 tok/s · ~$0.0123 · 1.2s',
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
