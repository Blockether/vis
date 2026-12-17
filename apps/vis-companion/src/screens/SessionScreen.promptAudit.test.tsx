// @vitest-environment jsdom
import { fireEvent, screen, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import type { PromptAuditState } from '../lib/prompt-audit';
import { renderSessionScreen } from './session-screen-harness';

/** A trackpad's pointer, so Return in the composer sends. */
function pointer(kind: 'fine' | 'coarse') {
  window.matchMedia = ((query: string) => ({
    matches: query.includes('pointer: fine') ? kind === 'fine' : false,
    media: query,
    onchange: null,
    addListener: () => {},
    removeListener: () => {},
    addEventListener: () => {},
    removeEventListener: () => {},
    dispatchEvent: () => false,
  })) as never;
}

function audit(overrides: Partial<PromptAuditState> = {}): PromptAuditState {
  return {
    root: '/project',
    verdicts: ['keep', 'rewrite', 'move', 'question'],
    variants: [
      {
        variant: 'orca/leader/interactive',
        runtime: 'orca',
        audience: 'leader',
        interactive: true,
        tokens: 120,
        chars: 500,
        digest: 'v1',
        token_source: 'estimate',
        baseline_at: 1_700_000_000_000,
        by_owner: [
          { owner: 'vis', tokens: 100 },
          { owner: 'runtime:orca', tokens: 20 },
        ],
        parts: [
          {
            key: 'vis | Rules',
            message: 'system',
            owner: 'vis',
            label: 'Rules',
            tokens: 100,
            chars: 400,
            digest: 'd1',
            content: 'Be brief.',
            status: 'changed',
          },
          {
            key: 'runtime:orca | Tools',
            message: 'system',
            owner: 'runtime:orca',
            label: 'Tools',
            tokens: 20,
            chars: 100,
            digest: 'd2',
            content: 'Use await.',
            status: 'same',
          },
        ],
        removed: [],
      },
    ],
    decisions: [
      {
        id: 'd-1',
        at: 1_700_000_000,
        by: 'human',
        key: 'vis | Rules',
        variant: 'orca/leader/interactive',
        digest: 'd0',
        verdict: 'rewrite',
        note: 'shorter',
        resolved: null,
        stale: true,
      },
    ],
    open: 1,
    auditor: null,
    ...overrides,
  };
}

/** A gateway built without a release tag. */
const devHealth = async () => ({ status: 'ok', protocol: { protocol: 25, dev: true } });

/** Open Prompt audit from the session actions. */
async function chooseAudit() {
  fireEvent.click(await screen.findByRole('button', { name: /^Session actions/ }));
  fireEvent.click(await screen.findByRole('button', { name: 'Prompt audit' }));
}

/** The popup, once the screen opened it. */
async function openAudit(client: Record<string, unknown>) {
  pointer('fine');
  const submitTurn = vi.fn(() => Promise.resolve(null));
  renderSessionScreen({ client: { health: devHealth, ...client, submitTurn } });
  await chooseAudit();
  const dialog = await screen.findByRole('dialog', { name: /prompt audit/i });
  return { dialog, submitTurn };
}

afterEach(() => {
  vi.restoreAllMocks();
});

describe('Prompt audit', () => {
  it('offers Prompt audit in every session of a developer gateway, with no command', async () => {
    pointer('fine');
    const slashes = vi.fn(async () => []);
    const promptAudit = vi.fn(async () => audit());
    renderSessionScreen({ client: { health: devHealth, slashes, promptAudit } });
    await chooseAudit();
    expect(await screen.findByText('Rules')).toBeVisible();
    expect(promptAudit).toHaveBeenCalledWith('s1');
  });

  it('hides Prompt audit on a release gateway', async () => {
    pointer('fine');
    const health = async () => ({ status: 'ok', protocol: { protocol: 25, dev: false } });
    renderSessionScreen({ client: { health, promptAudit: async () => audit() } });
    fireEvent.click(await screen.findByRole('button', { name: /^Session actions/ }));
    await screen.findByRole('button', { name: 'Settings' });
    expect(screen.queryByRole('button', { name: 'Prompt audit' })).toBeNull();
  });

  it('opens the popup and sends no turn', async () => {
    const promptAudit = vi.fn(async () => audit());
    const { dialog, submitTurn } = await openAudit({ promptAudit });

    expect(dialog).toBeVisible();
    const bar = dialog.querySelector('[data-slot="floating-window-bar"]');
    expect(bar).toHaveClass('bg-panel-2', 'text-dialog-foreground');
    expect(bar?.firstElementChild).toHaveClass('text-inherit');
    expect(promptAudit).toHaveBeenCalledWith('s1');
    expect(submitTurn).not.toHaveBeenCalled();
    // Every part of the audited prompt is listed with its tokens.
    expect(await screen.findByText('Rules')).toBeVisible();
    expect(screen.getByText('120')).toBeVisible();
    expect(screen.getByText('changed')).toBeVisible();
    expect(screen.getByText('1 open · all open')).toBeVisible();
    // How the gateway counted the tokens is part of the price that the person reads.
    expect(screen.getByText(/estimate count/)).toBeVisible();
  });

  it('stands above the session footer, so its own footer can be clicked', async () => {
    const { dialog } = await openAudit({ promptAudit: async () => audit() });

    // The composer sits at z-10 and its jump button at z-20: a layer below them swallows
    // the clicks of the popup's own Accept and Send marks.
    const layer = dialog.parentElement;
    expect(layer?.className).toContain('z-30');
    expect(layer?.className).toContain('inset-0');
  });

  it('keeps its footer outside the scrolling body', async () => {
    const { dialog } = await openAudit({ promptAudit: async () => audit() });

    const accept = await screen.findByRole('button', { name: 'Accept baseline' });
    // A footer inside the scroll area scrolls out of the window on a long list.
    const body = dialog.querySelector('[role="region"][aria-label="Prompt parts"]');
    expect(body).not.toBeNull();
    expect(body?.contains(accept)).toBe(false);
    expect(accept.closest('.shrink-0')).not.toBeNull();
  });

  it('puts the popup away on Escape', async () => {
    const { dialog } = await openAudit({ promptAudit: async () => audit() });
    fireEvent.keyDown(document, { key: 'Escape' });
    await waitFor(() => expect(dialog).not.toBeInTheDocument());
  });

  it('records a verdict about a part with its note', async () => {
    const promptAuditDecision = vi.fn(async () => ({
      id: 'd-2',
      at: 1,
      by: 'human',
      key: 'vis | Rules',
      variant: 'orca/leader/interactive',
      digest: 'd1',
      verdict: 'move',
      note: 'put it under the project rules',
      resolved: null,
      stale: false,
    }));
    await openAudit({ promptAudit: async () => audit(), promptAuditDecision });

    fireEvent.click(await screen.findByText('Rules'));
    fireEvent.change(screen.getByLabelText('Note about Rules'), {
      target: { value: 'put it under the project rules' },
    });
    fireEvent.click(screen.getByLabelText('Move Rules'));

    await waitFor(() =>
      expect(promptAuditDecision).toHaveBeenCalledWith('s1', {
        variant: 'orca/leader/interactive',
        key: 'vis | Rules',
        verdict: 'move',
        note: 'put it under the project rules',
      }),
    );
  });

  it('sends the open changes to the session', async () => {
    const promptAuditSend = vi.fn(async () => ({ turn_id: 't-1' }));
    await openAudit({ promptAudit: async () => audit(), promptAuditSend });

    fireEvent.click(await screen.findByRole('button', { name: 'Send to session (1)' }));

    await waitFor(() => expect(promptAuditSend).toHaveBeenCalledWith('s1', { ids: ['d-1'] }));
    expect(await screen.findByText('Sent 1 change to the session.')).toBeVisible();
  });

  it('closes a decision with its note', async () => {
    const promptAuditResolve = vi.fn(async () => ({
      id: 'd-1',
      at: 1_700_000_000,
      by: 'human',
      key: 'vis | Rules',
      variant: 'orca/leader/interactive',
      digest: 'd0',
      verdict: 'rewrite',
      note: 'shorter',
      resolved: 'done in abc1234',
      stale: false,
    }));
    await openAudit({ promptAudit: async () => audit(), promptAuditResolve });

    fireEvent.click(await screen.findByRole('tab', { name: 'Ledger (1)' }));
    fireEvent.change(await screen.findByLabelText('Close the decision about vis | Rules'), {
      target: { value: 'done in abc1234' },
    });
    fireEvent.click(screen.getByRole('button', { name: 'Close' }));

    await waitFor(() =>
      expect(promptAuditResolve).toHaveBeenCalledWith('s1', 'd-1', 'done in abc1234'),
    );
  });

  it('keeps the decision text wide enough for the note field', async () => {
    await openAudit({ promptAudit: async () => audit() });
    fireEvent.click(await screen.findByRole('tab', { name: 'Ledger (1)' }));

    // A row checkbox fills the flex row that it sits in. Beside a decision it must keep its
    // own width, or the text column collapses and the note field is a sliver off the edge.
    const mark = await screen.findByRole('checkbox', { name: 'Send the decision about vis | Rules' });
    expect(mark.className).toContain('w-8');
    expect(mark.className).toContain('shrink-0');
    const column = mark.parentElement?.children[1];
    expect(column?.className).toContain('min-w-0');
    expect(column?.className).toContain('flex-1');
  });

  it('keeps the note field clear of the close mark', async () => {
    await openAudit({ promptAudit: async () => audit() });
    fireEvent.click(await screen.findByRole('tab', { name: 'Ledger (1)' }));

    const note = await screen.findByLabelText('Close the decision about vis | Rules');
    const mark = screen.getByRole('button', { name: 'Close' });
    // The touch hit area of a small button reaches 7px beyond it; on a column that area
    // covers the row's gap, not the field.
    expect(note.parentElement?.parentElement?.className).toContain('flex-col');
    expect(mark.className).toContain('after:content-none');
  });

  it('reveals the expanded part inside the list without scrolling on collapse', async () => {
    await openAudit({ promptAudit: async () => audit() });
    const list = await screen.findByRole('region', { name: 'Prompt parts' });
    const title = await screen.findByText('Rules');
    const row = title.closest('button')!.parentElement!;
    vi.spyOn(list, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 100, 400, 300));
    vi.spyOn(row, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 350, 400, 500));
    fireEvent.click(title);
    expect(list.scrollTop).toBe(250);
    fireEvent.click(title);
    expect(list.scrollTop).toBe(250);
  });

  it('keeps prompt review in the session without an auditor chat', async () => {
    await openAudit({ promptAudit: async () => audit() });
    fireEvent.click(await screen.findByText('Rules'));
    expect(screen.queryByRole('tab', { name: 'Auditor' })).toBeNull();
    expect(screen.queryByRole('button', { name: 'Ask the auditor' })).toBeNull();
  });
});
