// @vitest-environment jsdom
import { fireEvent, render } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import type { HeldTurn } from '@/lib/types';
import { AssistantMessage } from './ChatContent';
import { storyTrace } from '@/test-data/steps';

const goalTurn: HeldTurn = {
  turn_id: 'goal-usage', ...storyTrace(),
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
  it.each(['openai-codex', 'anthropic-coding-plan'])(
    'keeps the complete %s route at every width',
    (provider) => {
      const meta_summary = provider + '/model · 100→20 (cached 70) · 42.6 tok/s · ~$0.0123 · 1.2s';
      for (const width of [640, 200, 40]) {
        footerWidth(width);
        const view = render(<AssistantMessage turn={{ ...goalTurn, meta_summary }} />);
        const button = view.queryByRole('button', { name: 'Usage details' });
        if (button) fireEvent.click(button);
        const footer = view.container.querySelector('footer')!.textContent;
        const details = view.queryByRole('dialog')?.textContent ?? '';
        // The narrowest footer can move the entire route into the details.
        const route = [footer, details].join(' ');
        expect(route.split(provider)).toHaveLength(2);
        expect(route.split('model')).toHaveLength(2);
        view.unmount();
      }
    },
  );

  it.each(['openai-codex', 'anthropic-coding-plan', ])(
    'keeps the visible %s route, cost and time out of the popup',
    (provider) => {
      footerWidth((provider.length + '/model, ~$0.0123, 1.2s'.length) * 7 + 16);
      const meta_summary = provider + '/model · 100→20 (cached 70) · 42.6 tok/s · ~$0.0123 · 1.2s';
      const view = render(<AssistantMessage turn={{ ...goalTurn, meta_summary }} />);
      expect(view.container.querySelector('footer')).toHaveTextContent(provider + '/model, ~$0.0123, 1.2s');
      const button = view.getByRole('button', { name: 'Usage details' });
      // User report: the dots stopped short of the right edge of the text.
      expect(button).toHaveClass('dots-flush-end');
      fireEvent.click(button);
      expect(view.getByRole('dialog')).toHaveTextContent(/^100→20 ↺ 70, 42.6 tok\/s$/);
    },
  );

  afterEach(() => vi.restoreAllMocks());

  it('keeps details open on scroll anchoring but closes them when the button moves', () => {
    footerWidth(180);
    const view = render(<AssistantMessage turn={{ ...goalTurn, meta_summary: 'openai/gpt-test · 100→20 · ~$0.0123 · 1.2s' }} />);
    const button = view.getByRole('button', { name: 'Usage details' });
    const bounds = vi.spyOn(button, 'getBoundingClientRect').mockReturnValue(new DOMRect(160, 300, 18, 18));
    fireEvent.click(button);
    fireEvent.scroll(view.container);
    expect(view.getByRole('dialog')).toBeVisible();
    bounds.mockReturnValue(new DOMRect(160, 220, 18, 18));
    fireEvent.scroll(view.container);
    expect(view.queryByRole('dialog')).toBeNull();
  });

  // Regression: on phones the stats wrapped onto a second line.
  it('keeps the stats on one line', () => {
    const view = render(<AssistantMessage turn={goalTurn} />);
    expect(view.container.querySelector('footer > div')).toHaveClass('whitespace-nowrap');
  });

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

  it('drops the details icon when the phone line already shows every stat', () => {
    footerWidth(340);
    const view = render(<AssistantMessage turn={{ ...goalTurn, meta_summary: 'Local  ·  ~$0.01  ·  2s' }} />);
    expect(view.queryByRole('button', { name: 'Usage details' })).toBeNull();
    expect(view.container.querySelector('footer [title]')).toBeNull();
  });

  it('fits a proportional font even when the same number of digits would overflow', () => {
    const full = 'provider/mini, 100→20, ~$0.0123, 1.2s';
    footerWidth(full.length * 7 - 12);
    vi.stubGlobal('OffscreenCanvas', class {
      getContext() {
        return { measureText: (text: string) => ({ width: text.replaceAll(/[il, ]/g, '').length * 7 }) };
      }
    });
    try {
      const meta_summary = 'provider/mini · 100→20 · ~$0.0123 · 1.2s';
      const view = render(<AssistantMessage turn={{ ...goalTurn, meta_summary }} />);
      expect(view.queryByRole('button', { name: 'Usage details' })).toBeNull();
      expect(view.container.querySelector('footer')).toHaveTextContent(full);
    } finally {
      vi.unstubAllGlobals();
    }
  });

  it('shows only cache hits on hover when the token totals already fit', () => {
    const line = 'openai/gpt-test, 100→20, ~$0.0123, 1.2s';
    footerWidth(line.length * 7 + 16);
    const view = render(<AssistantMessage turn={goalTurn} />);
    expect(view.container.querySelector('footer')).toHaveTextContent(line);
    fireEvent.pointerEnter(view.getByRole('button', { name: 'Usage details' }), { pointerType: 'mouse' });
    expect(view.getByRole('dialog')).toHaveTextContent(/^↺ 70$/);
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
    expect(view.getByRole('dialog')).toHaveTextContent(/^anthropic-coding-plan, 100→20$/);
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

  it('shows the failed route without a footer until there is work to keep', () => {
    const failed: HeldTurn = {
      ...goalTurn, status: 'error',
      llm_actual: { provider: 'openai-codex', model: 'gpt-6.3-astra' },
      ...storyTrace([{ status: 'failed', error: { message: 'Model unavailable' } }]),
      content: [{ id: 'failure', type: 'error', code: 'provider_model_unavailable', provider: 'openai-codex', message: 'provider_model_unavailable' }],
    };
    const view = render(<AssistantMessage turn={failed} onFork={() => {}} />);
    expect(view.queryByRole('button', { name: 'Fork from this turn' })).toBeNull();
    expect(view.container.querySelector('[data-assistant-footer]')).toBeNull();
    expect(view.getByRole('alert')).toHaveTextContent(/^GPT-6.3 Astra is unavailable through OpenAI Codex\.$/);

    view.rerender(<AssistantMessage turn={{ ...failed, llm_actual: null }} />);
    expect(view.getByRole('alert')).toHaveTextContent(/^This model is unavailable through OpenAI Codex\.$/);

    // Work before the error is worth a fork, also when its steps are not loaded yet.
    const note = storyTrace([{ presentation_content: [{ id: 'note', type: 'prose', markdown: 'Checked the file.' }] }, { status: 'failed' }]);
    view.rerender(<AssistantMessage turn={{ ...failed, ...note }} onFork={() => {}} />);
    expect(view.getByRole('button', { name: 'Fork from this turn' })).toBeVisible();

    const worked = storyTrace([{ blocks: [{ code: 'check()' }] }, { status: 'failed' }]);
    view.rerender(<AssistantMessage turn={{ ...failed, ...worked }} onFork={() => {}} />);
    expect(view.container.querySelector('footer')).toHaveTextContent('openai-codex/gpt-6.3-astra, 100→20');
    expect(view.getByRole('button', { name: 'Fork from this turn' })).toBeVisible();
    view.rerender(<AssistantMessage turn={{ ...failed, ...worked, steps: worked.steps.slice(1) }} onFork={() => {}} />);
    expect(view.getByRole('button', { name: 'Fork from this turn' })).toBeVisible();
  });

  it('shows the measured generation rate before cost on a completed reply', () => {
    const view = render(<AssistantMessage turn={{ ...goalTurn, request: 'Hello', tokens_per_second: 42.56 }} />);
    expect(view.container.querySelector('footer')).toHaveTextContent('100→20 ↺ 70, 42.6 tok/s, ~$0.0123');
  });

  it.each([undefined, Infinity])('omits unavailable generation rate %s', (tokens_per_second) => {
    const view = render(<AssistantMessage turn={{ ...goalTurn, tokens_per_second }} />);
    expect(view.container.querySelector('footer')).not.toHaveTextContent('tok/s');
  });

  // Regression: /goal invokes the model loop, not a command-only response.
  it.each(['/goal Verify the usage footer', '/goal resume'])(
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

  it.each(['cancelled', 'error'] as const)('keeps spent usage on a %s goal turn', (status) => {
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

  it.each(['/goal', '!printf ok'])(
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

  it.each(['running', 'queued'] as const)(
    'does not show a finished summary while a goal is %s',
    (status) => {
      const view = render(<AssistantMessage turn={{ ...goalTurn, status }} />);
      expect(view.container.querySelector('footer')).not.toBeInTheDocument();
    },
  );
});

// The footer read other keys than the gateway sends, so it never named the cause.
it('says why a turn left its model', () => {
  footerWidth(900);
  const turn: HeldTurn = {
    ...goalTurn,
    is_llm_fallback: true,
    llm_selected: { provider: 'openai', model: 'gpt-first' },
    llm_actual: { provider: 'openai', model: 'gpt-test' },
    llm_routing_trace: [{
      kind: 'provider-fallback', reason: 'rate-limit-budget-exhausted', status: 429,
      from_model: 'gpt-first', to_model: 'gpt-test',
    }],
    meta_fallback_note: '↳ from openai/gpt-first',
  };
  const open = (held: HeldTurn) => {
    const view = render(<AssistantMessage turn={held} />);
    const button = view.queryByRole('button', { name: 'Usage details' });
    if (button) fireEvent.click(button);
    const text = document.body.textContent;
    view.unmount();
    return text;
  };
  expect(open(turn)).toContain('↳ from openai/gpt-first — 429, prompt cache lost');
  const [event] = turn.llm_routing_trace!;
  expect(open({ ...turn, llm_routing_trace: [{ ...event, status: null }] }))
    .toContain('↳ from openai/gpt-first — rate-limit-budget-exhausted, prompt cache lost');
  // Log maintenance deletes the trace. The turn still names the first model.
  expect(open({ ...turn, llm_routing_trace: null })).toMatch(/↳ from openai\/gpt-first(?! —)/);
  vi.restoreAllMocks();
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
