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
        baseline_at: 1_700_000_000,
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

/** Type a slash command and send it from the composer. */
async function runCommand(command: string) {
  const composer = await screen.findByLabelText('Message Vis');
  fireEvent.change(composer, { target: { value: command } });
  fireEvent.keyDown(composer, { key: 'Enter' });
}

/** The popup, once the screen opened it. */
async function openAudit(client: Record<string, unknown>) {
  pointer('fine');
  const submitTurn = vi.fn(() => Promise.resolve(null));
  renderSessionScreen({ client: { ...client, submitTurn } });
  await runCommand('/prompt-audit');
  const dialog = await screen.findByRole('dialog', { name: /prompt audit/i });
  return { dialog, submitTurn };
}

afterEach(() => {
  vi.restoreAllMocks();
});

describe('/prompt-audit', () => {
  it('opens the popup and sends no turn', async () => {
    const promptAudit = vi.fn(async () => audit());
    const { dialog, submitTurn } = await openAudit({ promptAudit });

    expect(dialog).toBeVisible();
    expect(promptAudit).toHaveBeenCalledWith('s1');
    expect(submitTurn).not.toHaveBeenCalled();
    // Every part of the audited prompt is listed with its tokens.
    expect(await screen.findByText('Rules')).toBeVisible();
    expect(screen.getByText('120')).toBeVisible();
    expect(screen.getByText('changed')).toBeVisible();
    expect(screen.getByText('1 open · all open')).toBeVisible();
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

  it('makes the auditor session once for the whole popup', async () => {
    const promptAuditAuditor = vi.fn(async () => ({ session_id: 'auditor-1' }));
    await openAudit({ promptAudit: async () => audit(), promptAuditAuditor });

    fireEvent.click(await screen.findByRole('tab', { name: 'Auditor' }));
    expect(await screen.findByLabelText('Message the auditor')).toBeVisible();

    fireEvent.click(screen.getByRole('tab', { name: 'Prompt' }));
    fireEvent.click(screen.getByRole('tab', { name: 'Auditor' }));
    await screen.findByLabelText('Message the auditor');

    expect(promptAuditAuditor).toHaveBeenCalledTimes(1);
  });
});
