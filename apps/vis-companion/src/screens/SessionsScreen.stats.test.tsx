// @vitest-environment jsdom
import { render, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, describe, expect, it } from 'vitest';

import { GatewayClient } from '../lib/gateway';
import { SessionStatistics } from '../components/SessionStatistics';
import { listSession, renderSessionsScreen } from './sessions-screen-harness';

let restore = () => {};
afterEach(() => restore());

// Regression, user report ("remove the top errors and top tools, we don't use them
// anymore"): the expanded session card printed TOP TOOLS and TOP ERRORS pairs under
// its number grid — two rankings nobody read, one of them the only warn-coloured ink
// on the card. A gateway that still sends `top_tools`/`top_errors` must not bring
// them back.
describe('session statistics', () => {
  const usage = {
    health: {
      last_request_tokens: 32_000,
      budget_tokens: 200_000,
      reminder_tokens: 150_000,
      model_input_limit: 272_000,
      call: 5,
      // Derived budget fields come from the gateway, not client-side arithmetic.
      budget_state: 'within-budget',
      budget_used_percent: 16,
      budget_used_ratio: 0.16,
      budget_remaining_tokens: 168_000,
      breakdown: [{ label: 'Main AGENTS.md', tokens: 1_200, path: '/work/AGENTS.md' }],
      roots: [
        {
          path: '/work/linked',
          guidance: { status: 'available', path: '/work/linked/AGENTS.md', tokens: 800 },
        },
      ],
    },
    turn_count: 2,
    iteration_count: 5,
    tool_call_count: 59,
    fold_count: 0,
    input_tokens: 85_000,
    output_tokens: 2_300,
    cache_read_share_percent: 77,
    reusable_prefix_coverage_percent: 98,
    prompt_cache_reusable_tokens: 81_000,
    prompt_cache_reused_tokens: 79_400,
    prompt_cache_sample_count: 4,
    prompt_cache_estimated_sample_count: 1,
    reusable_prefix_estimated: true,
    cost_usd: 0.21,
    duration_ms: 47_000,
    provider: 'anthropic-coding-plan',
    model: 'claude-opus-5',
    top_tools: [{ name: 'py3', count: 59 }],
    error_count: 3,
    top_errors: [{ name: 'py3', count: 3 }],
  };

  const open = async (body: Record<string, unknown> = usage) => {
    const view = renderSessionsScreen({
      machines: [
        {
          sessions: [listSession({ id: 's1', title: 'Chat session' })],
          routes: { '/v1/sessions/s1/usage': { usage: body } },
        },
      ],
    });
    restore = view.restore;
    await screen.findByText('Chat session');
    render(<SessionStatistics client={new GatewayClient(view.conns[0])} />);
    await userEvent.click(screen.getByRole('button', { name: 'Session statistics' }));
    const dialog = screen.getByRole('dialog', { name: 'Session statistics' });
    await userEvent.click(await within(dialog).findByRole('button', { name: /Chat session/ }));
    return view;
  };

  it('renders the measured request from the usage endpoint, not lifetime totals', async () => {
    const view = await open();
    expect(await screen.findByRole('meter', { name: 'Context budget' })).toBeVisible();
    expect(screen.getByText('16%')).toBeVisible();
    expect(screen.getByText('32k')).toBeVisible();
    expect(screen.getByText('85k')).toBeVisible();
    await userEvent.click(screen.getByRole('button', { name: /Context breakdown/ }));
    expect(screen.getByText('/work/AGENTS.md')).toBeVisible();
    await userEvent.click(screen.getByRole('button', { name: /Linked filesystems/ }));
    expect(view.requests.filter((r) => r.path.endsWith('/usage'))).toHaveLength(1);
  });

  it('splits the cost between the session and its subagents', async () => {
    await open({
      ...usage,
      total_cost_usd: 25.46,
      subagents: {
        agent_count: 100,
        active_count: 4,
        iteration_count: 1_659,
        input_tokens: 154_000_000,
        output_tokens: 768_000,
        cost_usd: 25.25,
      },
    });
    const subagents = await screen.findByRole('region', { name: 'Subagents' });
    expect(screen.getByText('Session cost')).toBeVisible();
    expect(screen.queryByText('Cost')).toBeNull();
    for (const text of ['100 · 4 active', '1.7k', '154M', '768k', '$25.25']) {
      expect(subagents).toHaveTextContent(text);
    }
    expect(screen.getByText('Total cost').nextElementSibling).toHaveTextContent('$25.46');
  });

  it.each([false, true])('splits extension cost (with subagents: %s)', async (withSubagents) => {
    await open({
      ...usage,
      total_cost_usd: withSubagents ? 1.71 : 0.71,
      ...(withSubagents && { subagents: { agent_count: 1, cost_usd: 1 } }),
      extensions: {
        session_count: 2,
        iteration_count: 7,
        input_tokens: 4_000,
        output_tokens: 850,
        cost_usd: 0.5,
      },
    });
    const extensions = within(await screen.findByRole('region', { name: 'Extensions' }));
    for (const [label, value] of [
      ['Sessions', '2'],
      ['Calls', '7'],
      ['Total input', '4.0k'],
      ['Total output', '850'],
      ['Extension cost', '$0.50'],
    ]) {
      expect(extensions.getByText(label).nextElementSibling).toHaveTextContent(value);
    }
    expect(screen.getByText('Session cost').nextElementSibling).toHaveTextContent('$0.21');
    expect(screen.queryByText('Cost')).toBeNull();
    expect(screen.getByText('Total cost').nextElementSibling).toHaveTextContent(
      withSubagents ? '$1.71' : '$0.71',
    );
  });
});

it('counts all pages and reads costs only on request', async () => {
  const sessions = Array.from({ length: 51 }, (_, i) => listSession({ id: String(i), title: `Test ${i}`, turn_count: 2 }));
  const routes = Object.fromEntries(sessions.map(row => [`/v1/sessions/${row.id}/usage`, { usage: { cost_usd: 1, total_cost_usd: 2 } }]));
  const view = renderSessionsScreen({ machines: [{ sessions, routes }] });
  restore = view.restore;
  render(<SessionStatistics client={new GatewayClient(view.conns[0])} />);
  await userEvent.click(screen.getByRole('button', { name: 'Session statistics' }));
  const panel = within(screen.getByRole('dialog', { name: 'Session statistics' }));
  expect(await panel.findByText('102')).toBeVisible();
  expect(view.requests.some(row => row.path.endsWith('/usage'))).toBe(false);
  await userEvent.click(panel.getByText('Load token and cost totals'));
  expect(await panel.findByText('$102.00')).toBeVisible();
  await userEvent.type(panel.getByRole('searchbox'), 'Test 50');
  await userEvent.click(panel.getByText('Test 50'));
  await userEvent.click(panel.getByText('All sessions'));
  expect(panel.getByRole('searchbox')).toHaveValue('Test 50');
});
