// @vitest-environment jsdom
import { render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { describe, expect, it } from 'vitest';

import { STORY_SESSION_HEALTH, STORY_HEALTH_USAGE, STORY_SESSION_ROW } from '@/test-data/gateway-data';
import { humanizeCount } from '@/lib/usage';
import healthCases from '../../../../../contract/fixtures/session-health.json';
import type { RequestHealth } from '@/lib/wire.generated';
import { SessionStatsPanel } from '@/components/SessionStatsPanel/SessionStatsPanel';

function paint(health: RequestHealth | undefined = STORY_SESSION_HEALTH) {
  return render(
    <SessionStatsPanel
      session={STORY_SESSION_ROW}
      usage={{ ...STORY_HEALTH_USAGE, health }}
      phase="ready"
    />,
  );
}

describe('session health in metrics', () => {
  // #186: the gateway verifies these exact responses from persisted request facts.
  it.each(healthCases.cases)('renders backend metrics: $name', async ({ health, expected }) => {
    render(
      <SessionStatsPanel
        session={STORY_SESSION_ROW}
        usage={{
          ...STORY_HEALTH_USAGE,
          ...healthCases.usage,
          health: (health ?? undefined) as RequestHealth | undefined,
        }}
        phase="ready"
      />,
    );
    expect(screen.getByText(expected.pressure)).toBeInTheDocument();
    expect(screen.getByText('2.1M')).toBeInTheDocument();
    if (expected.percent !== null) {
      expect(screen.getByText(`${expected.percent}%`)).toBeInTheDocument();
      expect(screen.getByRole('meter')).toHaveAttribute('value', String(health!.budget_used_ratio));
      expect(screen.getByRole('meter')).toHaveAttribute('max', '1');
      expect(screen.getByRole('meter')).toHaveAttribute(
        'aria-valuetext',
        `${health!.last_request_tokens.toLocaleString('en-US')} of ${health!.budget_tokens!.toLocaleString('en-US')} tokens; ${expected.percent}% of working budget`,
      );
    } else {
      expect(screen.queryByRole('meter')).not.toBeInTheDocument();
    }
    if (expected.projection) {
      await userEvent.click(screen.getByRole('button', { name: /Context breakdown/ }));
      expect(screen.getByText(`${expected.projection} · split of reported input`)).toBeInTheDocument();
      expect(screen.getByText('Provider-reported input').nextElementSibling).toHaveTextContent(
        expected.reported!,
      );
      expect(screen.queryByText('Local estimate')).not.toBeInTheDocument();
      for (const part of health?.breakdown ?? []) {
        expect(screen.getByText(part.label).nextElementSibling).toHaveTextContent(
          `≈${humanizeCount(part.tokens)}`,
        );
      }
      expect(screen.getByText(new RegExp(expected.scope!))).toBeInTheDocument();
    } else {
      expect(screen.queryByRole('button', { name: /Context breakdown/ })).not.toBeInTheDocument();
    }
    const want = expected as Partial<
      Record<'projected' | 'before_fold' | 'net_tokens' | 'input_limit', number>
    >;
    if (want.input_limit) {
      expect(
        screen.getByText(
          `Input limit ${humanizeCount(want.input_limit)} · percentages use the working budget`,
        ),
      ).toBeInTheDocument();
    }
    if (want.projected) {
      expect(screen.getByText('Projected after fold').parentElement).toHaveTextContent(
        `≈${humanizeCount(want.projected)}`,
      );
    } else {
      expect(screen.queryByText('Projected after fold')).not.toBeInTheDocument();
    }
    if (want.before_fold) {
      const change = screen.getByText('Fold change').parentElement;
      expect(change).toHaveTextContent(
        `${humanizeCount(want.before_fold)} → ${humanizeCount(health!.last_request_tokens)}`,
      );
      if (want.net_tokens) expect(change).toHaveTextContent(`net -${humanizeCount(want.net_tokens)}`);
    } else {
      expect(screen.queryByText('Fold change')).not.toBeInTheDocument();
    }
    if (health?.stale) {
      expect(screen.getByText(/Earlier measurement/)).toBeInTheDocument();
      expect(screen.getByText(/awaiting the next measurement/)).toBeInTheDocument();
    } else {
      expect(screen.queryByText(/Earlier measurement/)).not.toBeInTheDocument();
      expect(screen.queryByText(/awaiting the next measurement/)).not.toBeInTheDocument();
    }
  });

  it('renders supplied metrics rather than reconstructing them in the client', async () => {
    // #186: deliberately different rows/raw thresholds detect any client recalculation.
    paint({
      ...STORY_SESSION_HEALTH,
      last_request_tokens: 300000,
      breakdown: [{ label: 'Partial row', tokens: 1 }],
      budget_state: 'within-budget',
      budget_used_percent: 17,
      budget_used_ratio: 0.17,
      budget_remaining_tokens: 123,
      root_count: 7,
      estimated_root_count: 6,
    });
    expect(screen.getByText('Within budget')).toBeInTheDocument();
    expect(screen.getByText('17%')).toBeInTheDocument();
    expect(screen.getByRole('meter')).toHaveAttribute('value', '0.17');
    expect(screen.getByText('123 budget left')).toBeInTheDocument();
    expect(screen.getByText('7 available · 6 with guidance estimates')).toBeInTheDocument();
    await userEvent.click(screen.getByRole('button', { name: /Context breakdown/ }));
    expect(screen.getByText('300,000 tokens')).toBeInTheDocument();
    expect(screen.getByText('≈1')).toBeInTheDocument();
  });

  it('does not reconstruct missing derived metrics from raw fields', () => {
    paint({
      last_request_tokens: 100,
      budget_tokens: 200,
      call: 1,
    } as RequestHealth);
    expect(screen.queryByRole('meter')).not.toBeInTheDocument();
    expect(screen.queryByRole('button', { name: /Context breakdown/ })).not.toBeInTheDocument();
    expect(screen.getByText('Budget not reported')).toBeInTheDocument();
  });

  it('opens recorded prompt parts and distinguishes filesystem access from loaded guidance', async () => {
    paint();
    expect(screen.getByText('69%')).toBeInTheDocument();
    expect(screen.queryByText(/Last measured call/)).not.toBeInTheDocument();
    await userEvent.click(screen.getByRole('button', { name: /Context breakdown/ }));
    expect(screen.getByText('Main AGENTS.md')).toBeInTheDocument();
    expect(screen.getByText('≈3.1k')).toBeInTheDocument();
    expect(screen.getByText('~/vis/AGENTS.md')).toBeInTheDocument();
    await userEvent.click(screen.getByRole('button', { name: /Linked filesystems/ }));
    expect(screen.getByText('~/library')).toBeInTheDocument();
    expect(screen.getByText('AGENTS.md · ≈1.2k tokens on disk')).toBeInTheDocument();
    expect(screen.getByText('No AGENTS.md or CLAUDE.md')).toBeInTheDocument();
    expect(screen.getByText(/Could not read guidance/)).toBeInTheDocument();
    expect(screen.getByRole('meter')).toHaveAttribute('value', '0.6901');
    expect(screen.getByText('Sizes on disk, not context usage.')).toBeInTheDocument();
    await userEvent.click(screen.getByRole('button', { name: /Context breakdown/ }));
    expect(screen.queryByText('Main AGENTS.md')).not.toBeInTheDocument();
  });

  it('names a stale measurement and keeps its projection apart from the meter', () => {
    paint({
      ...STORY_SESSION_HEALTH,
      call: 34,
      stale: true,
      projected_input_tokens: 121_000,
    });
    expect(
      screen.getByText('Earlier measurement · #34 · awaiting the next measurement'),
    ).toBeInTheDocument();
    expect(screen.getByText('Projected after fold').parentElement).toHaveTextContent('≈121k');
    // The meter stays the measured ratio: a projection is not a measurement.
    expect(screen.getByRole('meter')).toHaveAttribute('value', '0.6901');
    expect(screen.queryByText('Fold change')).not.toBeInTheDocument();
  });

  it('shows zero rather than a signed saving when input stays level', () => {
    paint({ ...STORY_SESSION_HEALTH, before_fold_input_tokens: STORY_SESSION_HEALTH.last_request_tokens });
    expect(screen.getByText('Fold change').parentElement).toHaveTextContent('net 0');
  });

  it('labels the working budget apart from the model input limit', () => {
    paint();
    expect(screen.getByText('Context / working budget')).toBeInTheDocument();
    expect(
      screen.getByText('Input limit 272k · percentages use the working budget'),
    ).toBeInTheDocument();
  });

  it('does not turn an unrecorded guidance read into a negative claim', async () => {
    paint({
      ...STORY_SESSION_HEALTH,
      roots: [{ path: '/linked' }],
      root_count: 1,
      estimated_root_count: 0,
    });
    await userEvent.click(screen.getByRole('button', { name: /Linked filesystems/ }));
    expect(screen.getByText('Guidance estimate unavailable')).toBeInTheDocument();
    expect(screen.queryByText('Instructions not loaded')).not.toBeInTheDocument();
  });
});
