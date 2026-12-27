// @vitest-environment jsdom
import { cleanup, fireEvent, screen, waitFor } from '@testing-library/react';
import { renderOpenBands } from '../../test-settings';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { GatewayClient } from '../../lib/gateway';
import { DEFAULT_SPEECH_PREFS } from '../../lib/storage';
import { MachineSettings } from './MachineSettings';

const gateway = { id: 'display-name-settings', url: 'http://127.0.0.1:7890', token: 'test' };
const setting = {
  id: 'display_name',
  label: 'Display name',
  type: 'string' as const,
  value: 'Ada',
  max_length: 80,
};
const agentName = { ...setting, id: 'agent_name', label: 'Agent name' };
beforeEach(() => {
  vi.spyOn(GatewayClient.prototype, 'cachedSettings').mockReturnValue(null);
  vi.spyOn(GatewayClient.prototype, 'settings').mockResolvedValue({
    revision: 'display-name-1', scope: 'global', target_id: null,
    groups: [{ id: 'general', title: 'General', toggles: [setting, agentName] }],
  });
  vi.stubGlobal(
    'fetch',
    vi.fn(
      async () =>
        new Response('{}', {
          headers: { 'Content-Type': 'application/json' },
        }),
    ),
  );
});
afterEach(() => {
  cleanup();
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
});
async function open() {
  renderOpenBands(
    <MachineSettings
      gateway={gateway}
      speechPrefs={DEFAULT_SPEECH_PREFS}
      onSpeechChange={async () => DEFAULT_SPEECH_PREFS}
    />,
  );
  return screen.findByRole<HTMLInputElement>('textbox', { name: 'Display name' });
}
it('hides the gateway agent name but keeps other text settings', async () => {
  await open();
  expect(screen.queryByText('Agent name')).not.toBeInTheDocument();
});
it('keeps a changed name local until leave and skips a reverted draft', async () => {
  const save = vi.spyOn(GatewayClient.prototype, 'setSetting');
  const field = await open();
  expect(screen.queryByRole('button', { name: 'Save' })).not.toBeInTheDocument();
  expect(screen.queryByRole('button', { name: 'Cancel' })).not.toBeInTheDocument();
  field.focus();
  expect(screen.queryByRole('button', { name: 'Save' })).not.toBeInTheDocument();

  fireEvent.change(field, { target: { value: 'Grace' } });
  expect(screen.queryByRole('button', { name: 'Save' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Cancel' })).toBeNull();

  fireEvent.change(field, { target: { value: 'Ada' } });
  fireEvent.blur(field);
  expect(save).not.toHaveBeenCalled();
  expect(screen.queryByRole('button', { name: 'Save' })).not.toBeInTheDocument();
  expect(screen.queryByRole('button', { name: 'Cancel' })).not.toBeInTheDocument();
});

it('saves on blur to this gateway and adopts its normalized response', async () => {
  let finish!: (value: typeof setting) => void;
  const save = vi.spyOn(GatewayClient.prototype, 'setSetting').mockImplementation(function (
    this: GatewayClient,
  ) {
    expect(this.base).toBe(gateway.url);
    return new Promise((resolve) => {
      finish = resolve;
    });
  });
  const field = await open();
  expect(field).toHaveValue('Ada');
  expect(field).toHaveAttribute('maxlength', '80');
  fireEvent.change(field, { target: { value: '  Grace  ' } });
  expect(save).not.toHaveBeenCalled();
  expect(screen.getByLabelText('Display name: Unsaved')).toBeVisible();
  fireEvent.blur(field);
  expect(save).toHaveBeenCalledExactlyOnceWith('display_name', 'value', '  Grace  ');
  expect(field).toBeDisabled();
  expect(screen.getByLabelText('Display name: Saving…')).toBeVisible();
  expect(screen.queryByLabelText('Display name: Saved')).toBeNull();
  expect(field.closest('form')).toHaveAttribute('aria-busy', 'true');
  finish({ ...setting, value: 'Grace' });
  expect(await screen.findByLabelText('Display name: Saved')).toBeVisible();
  await waitFor(() =>
    expect(screen.getByRole('textbox', { name: 'Display name' })).toHaveValue('Grace'),
  );
  expect(screen.queryByRole('button', { name: 'Save' })).not.toBeInTheDocument();
});
it('cancels a draft, rejects a blank name locally and retries a failed write', async () => {
  const save = vi
    .spyOn(GatewayClient.prototype, 'setSetting')
    .mockRejectedValueOnce(new Error('Gateway could not save the name; retry.'))
    .mockResolvedValueOnce({ ...setting, value: 'Grace' });
  const field = await open();
  fireEvent.change(field, { target: { value: 'Other' } });
  fireEvent.keyDown(field, { key: 'Escape' });
  expect(field).toHaveValue('Ada');
  expect(screen.queryByRole('button', { name: 'Save' })).not.toBeInTheDocument();
  expect(save).not.toHaveBeenCalled();
  fireEvent.change(field, { target: { value: '   ' } });
  fireEvent.blur(field);
  expect(save).not.toHaveBeenCalled();
  fireEvent.change(field, { target: { value: 'Grace' } });
  fireEvent.blur(field);
  await screen.findByText('Gateway could not save the name; retry.');
  expect(field).toHaveValue('Grace');
  expect(field).not.toBeDisabled();
  expect(screen.getByLabelText('Display name: Not saved')).toBeVisible();
  fireEvent.pointerDown(document.body);
  expect(save).toHaveBeenCalledTimes(1);
  fireEvent.submit(field.closest('form')!);
  await waitFor(() =>
    expect(screen.queryByText('Gateway could not save the name; retry.')).toBeNull(),
  );
  expect(save).toHaveBeenCalledTimes(2);
});
it('shows a locked name read-only, with the reason of the gateway', async () => {
  const reason = 'The operator of this gateway locked the display name. You cannot change it here.';
  vi.spyOn(GatewayClient.prototype, 'settings').mockResolvedValue({
    revision: 'display-name-2', scope: 'global', target_id: null,
    groups: [{ id: 'agent', title: 'Agent', toggles: [{ ...setting, value: 'Acme', lock_reason: reason }] }],
  });
  const field = await open();
  expect(field).toHaveValue('Acme');
  expect(field).toBeDisabled();
  expect(screen.getByText('(locked)')).toHaveAttribute('title', reason);
});
