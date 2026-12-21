// @vitest-environment jsdom
import { act, cleanup, fireEvent, screen, waitFor, within } from '@testing-library/react';
import { renderOpenBands } from '../../test-settings';
import userEvent, { PointerEventsCheckLevel } from '@testing-library/user-event';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { GatewayClient } from '../../lib/gateway';
import { DEFAULT_SPEECH_PREFS } from '../../lib/storage';
import type { Toggle } from '../../lib/types';
import { MachineSettings } from './MachineSettings';

const backend: Toggle = {
  id: 'sample_mode',
  label: 'Sample mode',
  type: 'enum',
  description: 'Choose how the sample works.',
  choices: ['auto', 'fast', 'safe', 'off'],
  value: 'auto',
};
const gateway = { id: 'enum-dropdown-test', url: 'http://127.0.0.1:7890', token: 'test' };

beforeEach(() => {
  vi.spyOn(GatewayClient.prototype, 'cachedSettings').mockReturnValue(null);
  vi.spyOn(GatewayClient.prototype, 'settings').mockResolvedValue({
    revision: 'toggles-1',
    groups: [
      {
        id: 'sandbox',
        title: 'Sandbox',
        toggles: [backend, { id: 'alerts', label: 'Alerts', type: 'boolean', enabled: true }],
      },
    ],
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

async function openSettings() {
  renderOpenBands(
    <MachineSettings
      gateway={gateway}
      speechPrefs={DEFAULT_SPEECH_PREFS}
      onSpeechChange={async () => DEFAULT_SPEECH_PREFS}
    />,
  );
  return await screen.findByRole('combobox', { name: 'Sample mode' });
}

it('shows skill tabs by installation and extension, not by name prefix', async () => {
  vi.mocked(GatewayClient.prototype.settings).mockResolvedValue({
    revision: 'skills',
    groups: [
      { id: 'sandbox', title: 'Sandbox', toggles: [backend] },
      { id: 'extension:demo', title: 'demo', extension: { name: 'demo', origin: 'global', status: 'loaded' }, toggles: [
        { id: 'skills_demo', label: 'demo/browser', type: 'boolean', enabled: true },
      ] },
      { id: 'skills:bailian', title: 'bailian', toggles: [
        { id: 'skills_a', label: 'bailian-cli', type: 'boolean', enabled: true },
        { id: 'skills_b', label: 'web-search', type: 'boolean', enabled: true },
      ] },
      { id: 'skills:cua-driver', title: 'cua-driver', toggles: [
        { id: 'skills_c', label: 'cua-driver', type: 'boolean', enabled: true },
      ] },
    ],
  });
  await openSettings();
  expect(screen.queryByText('Tools')).toBeNull();
  expect(screen.getByRole('heading', { name: 'Skills' })).toBeVisible();
  expect(screen.getByRole('tab', { name: 'bailian (2)', selected: true })).toBeVisible();
  expect(screen.queryByText('browser')).toBeNull();
  await userEvent.click(screen.getByRole('tab', { name: 'cua-driver (1)' }));
  expect(screen.queryByText('web-search')).toBeNull();
  expect(screen.getByRole('switch', { name: 'cua-driver: on' })).toBeVisible();
  await userEvent.click(screen.getByRole('tab', { name: 'demo (1)' }));
  expect(screen.getByRole('switch', { name: 'browser: on' })).toBeVisible();
  await userEvent.click(screen.getByRole('tab', { name: 'bailian (2)' }));
  expect(screen.getByText('web-search')).toBeVisible();
});

it.each([
  ['session_snapshot_limit', 'Session snapshot limit', ['256_mib', '512_mib', '1_gib'], ['256 MiB', '512 MiB', '1 GiB']],
  ['session_order', 'Session order', ['created', 'name', 'recent'], ['Created', 'Name', 'Recent']],
] as const)('shows readable %s choices but saves the original ID', async (id, label, choices, labels) => {
  const setting: Toggle = { id, label, type: 'enum', choices: [...choices], value: choices[2] };
  vi.mocked(GatewayClient.prototype.settings).mockResolvedValue({
    revision: 'display', groups: [{ id: 'general', title: 'General', toggles: [backend, setting] }],
  });
  const save = vi.spyOn(GatewayClient.prototype, 'setSetting').mockResolvedValue({ ...setting, value: choices[0] });
  await openSettings();
  const picker = screen.getByRole('combobox', { name: label });
  expect(picker).toHaveTextContent(labels[2]);
  await userEvent.click(picker);
  expect(screen.getAllByRole('option').map((option) => option.textContent)).toEqual(labels);
  await userEvent.click(screen.getByRole('option', { name: labels[0] }));
  expect(save).toHaveBeenCalledWith(id, 'value', choices[0]);
});

it('reserves the same space for short and long enum values on phone and desktop', async () => {
  const trigger = await openSettings();
  expect(trigger).toHaveClass('w-28', 'sm:w-40');
});

it('uses the shared touch picker for enum settings without saving a dismissed choice', async () => {
  const user = userEvent.setup({ pointerEventsCheck: PointerEventsCheckLevel.Never });
  const save = vi.spyOn(GatewayClient.prototype, 'setSetting');
  const trigger = await openSettings();
  await user.pointer({ keys: '[TouchA]', target: trigger });
  expect(screen.getByRole('listbox', { name: 'Sample mode' })).toBeVisible();

  await user.pointer({ keys: '[TouchA]', target: trigger });
  expect(screen.queryByRole('listbox')).not.toBeInTheDocument();
  expect(trigger).toHaveTextContent('auto');
  expect(save).not.toHaveBeenCalled();
  await waitFor(() => expect(trigger).toHaveFocus());

  await user.pointer({ keys: '[TouchA]', target: trigger });
  expect(screen.getByRole('listbox', { name: 'Sample mode' })).toBeVisible();
});
describe('settings the open session decides elsewhere', () => {
  // A project `vis.yml` with `bash: false` turns off Bash for its sessions, so the
  // global row stays locked while such a session is open: flipping it changes nothing.
  it('locks those rows and says where to change them', async () => {
    const settings = vi.spyOn(GatewayClient.prototype, 'settings').mockResolvedValue({
      revision: 'toggles-1',
      groups: [{
        id: 'sandbox', title: 'Sandbox', toggles: [
          { ...backend, overridden_by: { scope: 'group', value: 'off' } },
          {
            id: 'bash', label: 'Bash commands', type: 'boolean', enabled: true,
            source: 'global', is_override: true, overridden_by: { scope: 'project', enabled: false },
          },
          { id: 'alerts', label: 'Alerts', type: 'boolean', enabled: true },
        ],
      }],
    });
    const save = vi.spyOn(GatewayClient.prototype, 'setSetting');
    renderOpenBands(
      <MachineSettings
        gateway={gateway}
        speechPrefs={DEFAULT_SPEECH_PREFS}
        onSpeechChange={async () => DEFAULT_SPEECH_PREFS}
        contextSessionId="s1"
      />,
    );
    const bash = await screen.findByRole('switch', { name: 'Bash commands: on' });
    expect(settings).toHaveBeenCalledWith(undefined, undefined, 's1');
    expect(bash).toBeDisabled();
    expect(screen.getByRole('combobox', { name: 'Sample mode' })).toBeDisabled();
    // One word beside each locked label; the reason is its tooltip.
    expect(screen.getAllByText('(locked)').map((mark) => mark.title)).toEqual([
      'Private Space settings set this to off for this session. Change it in Private Space settings.',
      'Project settings turn this off for this session. Change it in Project settings.',
    ]);
    expect(screen.getByRole('switch', { name: 'Alerts: on' })).toBeEnabled();
    await userEvent.click(bash);
    expect(save).not.toHaveBeenCalled();
  });
});

describe('rows under a boolean parent', () => {
  // A row under a boolean parent that is off cannot act, so it shows only while the parent is on.
  it('hides the rows under a parent that is off until the parent is on', async () => {
    const badges: Toggle = { id: 'badges', label: 'Badges', type: 'boolean', enabled: true };
    const alerts: Toggle = { id: 'alerts', label: 'Alerts', type: 'boolean', enabled: false, children: [badges] };
    vi.spyOn(GatewayClient.prototype, 'settings').mockResolvedValue({
      revision: 'toggles-1',
      groups: [{ id: 'general', title: 'General', toggles: [alerts] }],
    });
    const save = vi.spyOn(GatewayClient.prototype, 'setSetting').mockResolvedValue({ ...alerts, enabled: true });
    renderOpenBands(
      <MachineSettings
        gateway={gateway}
        speechPrefs={DEFAULT_SPEECH_PREFS}
        onSpeechChange={async () => DEFAULT_SPEECH_PREFS}
      />,
    );
    const parent = await screen.findByRole('switch', { name: 'Alerts: off' });
    expect(screen.queryByRole('switch', { name: /Badges/ })).toBeNull();
    expect(screen.queryByText(/to change this/)).toBeNull();
    await userEvent.click(parent);
    expect(save).toHaveBeenCalledExactlyOnceWith('alerts', 'toggle');
    expect(await screen.findByRole('switch', { name: 'Badges: on' })).toBeEnabled();
  });
});

it('keeps each machine row independent, and ignores a catalog older than a saved choice', async () => {
  const alerts: Toggle = { id: 'alerts', label: 'Alerts', type: 'boolean', enabled: true };
  const catalog = {
    revision: 'toggles-1',
    groups: [{ id: 'sandbox', title: 'Sandbox', toggles: [backend, alerts] }],
  };
  vi.mocked(GatewayClient.prototype.cachedSettings).mockReturnValue(catalog);
  let finishRead!: (value: typeof catalog) => void;
  vi.mocked(GatewayClient.prototype.settings).mockImplementation(() => new Promise((resolve) => { finishRead = resolve; }));
  let refuse!: (error: Error) => void;
  vi.spyOn(GatewayClient.prototype, 'setSetting')
    .mockImplementationOnce(() => new Promise((_resolve, reject) => { refuse = reject; }))
    .mockResolvedValueOnce({ ...backend, value: 'fast' });

  const select = await openSettings();
  const control = screen.getByRole('switch', { name: 'Alerts: on' });
  await userEvent.click(control);
  expect(control).not.toBeChecked();
  expect(control).toBeDisabled();
  await userEvent.click(select);
  await userEvent.click(screen.getByRole('option', { name: 'fast' }));
  await waitFor(() => expect(select).toBeEnabled());
  expect(control).toBeDisabled();
  expect(screen.getByLabelText('Alerts: Saving…')).toBeVisible();
  expect(screen.getByLabelText('Sample mode: Saved')).toBeVisible();
  await act(async () => finishRead(catalog));
  expect(select).toHaveTextContent('fast');
  refuse(new Error('Switch refused'));
  await screen.findByText('Switch refused');
  expect(screen.getByLabelText('Alerts: Not saved')).toBeVisible();
  expect(control).toBeEnabled();
  expect(control).toBeChecked();
});

describe('enum setting dropdown', () => {
  // #242 and #243: opening Settings must not save a value that the user did not choose.
  it('shows off without saving and lets the user turn the setting on and off', async () => {
    vi.spyOn(GatewayClient.prototype, 'settings').mockResolvedValue({
      revision: 'toggles-1',
      groups: [{ id: 'sandbox', title: 'Sandbox', toggles: [{ ...backend, value: 'off' }] }],
    });
    const save = vi.spyOn(GatewayClient.prototype, 'setSetting').mockImplementation(
      async (_id, _action, value) => ({ ...backend, value: typeof value === 'string' ? value : undefined }),
    );
    const select = await openSettings();
    expect(select).toHaveTextContent('off');
    expect(select).toBeEnabled();
    expect(save).not.toHaveBeenCalled();
    for (const value of ['auto', 'off']) {
      await userEvent.click(select);
      await userEvent.click(screen.getByRole('option', { name: value }));
      await waitFor(() => expect(select).toHaveTextContent(value));
      expect(save).toHaveBeenLastCalledWith('sample_mode', 'value', value);
    }
  });

  it('lists the configured choices and saves the chosen value, not a cycle', async () => {
    const save = vi
      .spyOn(GatewayClient.prototype, 'setSetting')
      .mockResolvedValue({ ...backend, value: 'safe' });
    const select = await openSettings();
    expect(select).toHaveTextContent('auto');
    await userEvent.click(select);
    expect(screen.getAllByRole('option').map((option) => option.textContent)).toEqual(
      backend.choices,
    );
    await userEvent.click(screen.getByRole('option', { name: 'safe' }));
    await waitFor(() => expect(select).toHaveTextContent('safe'));
    expect(save).toHaveBeenCalledExactlyOnceWith('sample_mode', 'value', 'safe');
    expect(select).toBeEnabled();
  });

  it("blocks another choice while saving, then adopts the gateway's response", async () => {
    let finish!: (toggle: Toggle) => void;
    const save = vi.spyOn(GatewayClient.prototype, 'setSetting').mockReturnValue(
      new Promise((resolve) => {
        finish = resolve;
      }),
    );
    const select = await openSettings();
    await userEvent.click(select);
    await userEvent.click(screen.getByRole('option', { name: 'fast' }));
    expect(select).toBeDisabled();
    expect(select).toHaveTextContent('fast');
    expect(screen.getByLabelText('Sample mode: Saving…')).toBeVisible();
    expect(save).toHaveBeenCalledTimes(1);
    finish({ ...backend, value: 'safe' });
    expect(await screen.findByLabelText('Sample mode: Saved')).toBeVisible();
    await waitFor(() => expect(select).toHaveTextContent('safe'));
    expect(select).toBeEnabled();
  });

  it('keeps the saved value after a refusal and allows retry', async () => {
    let refuse!: (error: Error) => void;
    const save = vi
      .spyOn(GatewayClient.prototype, 'setSetting')
      .mockImplementationOnce(() => new Promise((_resolve, reject) => { refuse = reject; }))
      .mockResolvedValueOnce({ ...backend, value: 'off' });
    const select = await openSettings();
    await userEvent.click(select);
    await userEvent.click(screen.getByRole('option', { name: 'off' }));
    expect(select).toHaveTextContent('off');
    refuse(new Error('Setting could not be saved'));
    await screen.findByText('Setting could not be saved');
    expect(select).toHaveTextContent('auto');
    expect(select).toBeEnabled();
    await userEvent.click(select);
    await userEvent.click(screen.getByRole('option', { name: 'off' }));
    await waitFor(() => expect(select).toHaveTextContent('off'));
    expect(save).toHaveBeenCalledTimes(2);
    expect(screen.queryByText('Setting could not be saved')).toBeNull();
  });
});

describe('experimental feature flags', () => {
  it('renders badges from metadata and refreshes dependent rows after a flip', async () => {
    const feature: Toggle = {
      id: 'badges',
      label: 'Badges',
      type: 'boolean',
      enabled: false,
      is_experimental: true,
    };
    const mode: Toggle = {
      id: 'badges_mode',
      label: 'Badges mode',
      type: 'enum',
      value: 'managed',
      choices: ['managed', 'manual'],
      is_experimental: true,
    };
    let enabled = false;
    const settings = vi.mocked(GatewayClient.prototype.settings).mockImplementation(async () => ({
      revision: 'toggles-1',
      groups: [{
        id: 'experimental',
        title: 'Experimental',
        toggles: [{ ...feature, enabled }, ...(enabled ? [mode] : [])],
      }],
    }));
    vi.spyOn(GatewayClient.prototype, 'setSetting').mockImplementation(async () => {
      enabled = !enabled;
      return { ...feature, enabled };
    });
    renderOpenBands(
      <MachineSettings
        gateway={gateway}
        speechPrefs={DEFAULT_SPEECH_PREFS}
        onSpeechChange={async () => DEFAULT_SPEECH_PREFS}
      />,
    );
    const toggle = await screen.findByRole('switch', { name: /^Badges:/ });
    expect(toggle).not.toBeChecked();
    expect(screen.getAllByText('Experimental')).toHaveLength(2);
    expect(screen.queryByRole('combobox', { name: 'Badges mode' })).toBeNull();
    await userEvent.click(toggle);
    await screen.findByRole('combobox', { name: 'Badges mode' });
    expect(toggle).toBeChecked();
    expect(screen.getAllByText('Experimental')).toHaveLength(3);
    await userEvent.click(toggle);
    await waitFor(() => expect(screen.queryByRole('combobox', { name: 'Badges mode' })).toBeNull());
    expect(settings).toHaveBeenCalledTimes(3);
  });
});

describe('typed settings', () => {
  const turns: Toggle = { id: 'max_turns', label: 'Maximum turns', type: 'number', value: 30 };
  const filesystem: Toggle = {
    id: 'jail_filesystem',
    label: 'Filesystem access',
    type: 'object',
    editor: 'filesystem',
    value: { allow: ['~/docs'], deny_read: ['~/private'] },
  };
  const renderTyped = async (name: string, role: 'spinbutton' | 'textbox') => {
    vi.mocked(GatewayClient.prototype.settings).mockResolvedValue({
      revision: 'typed-1',
      groups: [{ id: 'limits', title: 'Limits', toggles: [turns, filesystem] }],
    });
    renderOpenBands(
      <MachineSettings
        gateway={gateway}
        speechPrefs={DEFAULT_SPEECH_PREFS}
        onSpeechChange={async () => DEFAULT_SPEECH_PREFS}
      />,
    );
    const field = await screen.findByRole(role, { name });
    return { field, form: within(field.closest('form')!) };
  };

  it('sends a number on leave and keeps text that is not a number in the form', async () => {
    const save = vi
      .spyOn(GatewayClient.prototype, 'setSetting')
      .mockResolvedValue({ ...turns, value: 45 });
    const { field, form } = await renderTyped('Maximum turns', 'spinbutton');
    expect(form.queryByRole('button', { name: 'Save' })).toBeNull();

    await userEvent.clear(field);
    expect(form.getByRole('alert')).toHaveTextContent('Enter a number.');
    fireEvent.blur(field);
    expect(save).not.toHaveBeenCalled();

    await userEvent.type(field, '45');
    expect(form.queryByRole('alert')).toBeNull();
    expect(form.getByLabelText('Maximum turns: Unsaved')).toBeVisible();
    expect(save).not.toHaveBeenCalled();
    fireEvent.blur(field);
    expect(save).toHaveBeenCalledWith('max_turns', 'value', 45);
    await waitFor(() => expect(screen.getByRole('spinbutton', { name: 'Maximum turns' })).toHaveValue(45));
    expect(screen.queryByRole('button', { name: 'Save' })).toBeNull();
  });

  it('shows the gateway number refusal inside its field form', async () => {
    const gatewayMessage = 'Invalid setting action or value';
    const fetchGateway = vi.fn(async (url: string, _init?: RequestInit) => url.endsWith('/v1/settings')
      ? Response.json({ error: { type: 'invalid-setting', message: gatewayMessage, id: 'max_turns' } }, { status: 400 })
      : Response.json({}));
    vi.stubGlobal('fetch', fetchGateway);
    const { field, form } = await renderTyped('Maximum turns', 'spinbutton');
    await userEvent.clear(field);
    await userEvent.type(field, '0');
    expect(form.queryByRole('alert')).toBeNull();
    fireEvent.blur(field);
    const saves = fetchGateway.mock.calls.filter(([url]) => url.endsWith('/v1/settings'));
    expect(saves).toHaveLength(1);
    expect(JSON.parse(String(saves[0]?.[1]?.body))).toMatchObject({ id: 'max_turns', action: 'value', value: 0 });
    expect(await screen.findAllByText(gatewayMessage)).toHaveLength(1);
    expect(form.getByRole('alert')).toHaveTextContent(gatewayMessage);
    fireEvent.keyDown(field, { key: 'Escape' });
    expect(form.queryByRole('alert')).toBeNull();
  });

  it('saves guided edits on Tab and Escape restores the latest saved paths', async () => {
    const value = { allow: ['~/project'], deny_read: ['~/private'] };
    const save = vi.spyOn(GatewayClient.prototype, 'setSetting').mockResolvedValue({ ...filesystem, value });
    const { field, form } = await renderTyped('Allowed paths 1', 'textbox');
    expect(screen.queryByText('Advanced JSON')).toBeNull();

    await userEvent.clear(field);
    await userEvent.type(field, '~/project');
    expect(field).toHaveValue('~/project');
    expect(form.getByRole('status', { name: 'Allowed paths: Unsaved' })).toBeVisible();
    expect(form.queryByRole('status', { name: 'Blocked read paths: Unsaved' })).toBeNull();
    const second = form.getByRole('textbox', { name: 'Blocked read paths 1' });
    await userEvent.tab();
    await waitFor(() => expect(save).toHaveBeenCalledWith('jail_filesystem', 'value', value));
    expect(second).toHaveFocus();
    await userEvent.type(second, 'extra');
    fireEvent.keyDown(second, { key: 'Escape' });
    expect(field).toHaveValue('~/project');
    expect(second).toHaveValue('~/private');
    expect(form.queryByRole('alert')).toBeNull();
    expect(save).toHaveBeenCalledTimes(1);
  });

  it('saves a guided object edit as a typed value and keeps the other paths', async () => {
    const value = { allow: ['~/project'], deny_read: ['~/private'] };
    const save = vi
      .spyOn(GatewayClient.prototype, 'setSetting')
      .mockResolvedValue({ ...filesystem, value });
    const { field, form } = await renderTyped('Allowed paths 1', 'textbox');

    await userEvent.clear(field);
    await userEvent.type(field, '~/project');
    expect(save).not.toHaveBeenCalled();
    fireEvent.blur(field);
    expect(save).toHaveBeenCalledWith('jail_filesystem', 'value', value);
    await waitFor(() => expect(field).toHaveValue('~/project'));
    expect(form.queryByRole('button', { name: 'Save' })).toBeNull();
  });
});
