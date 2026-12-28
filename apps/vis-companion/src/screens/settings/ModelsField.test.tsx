// @vitest-environment jsdom
import { modelName } from '../../components/model-name';
import { cleanup, render, screen, waitFor, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it, vi } from 'vitest';
import { renderOpenBands } from '../../test-settings';
import { GatewayClient } from '../../lib/gateway';
import { routerProvider } from '../../test-wire';
import type { Setting, SettingValue, Settings, SettingsTarget } from '../../lib/wire.generated';
import { DEFAULT_SPEECH_PREFS } from '../../lib/storage';
import { MachineSettings } from './MachineSettings';
import { searchMachine } from './machine-settings-model';
import { ScopedSettingsDialog } from './ScopedSettingsDialog';
import fixture from '../../../../../contract/fixtures/setting-models.json';

afterEach(() => { cleanup(); vi.restoreAllMocks(); });

const target: SettingsTarget = { scope: 'project', target_id: 'p' };
const chosen = fixture.row.value.custom;
const added = fixture.write.value.custom[2];
const fleet = [
  routerProvider({
    id: chosen[0].provider,
    label: 'Anthropic',
    models: [chosen[0].model, added.model],
    is_default: true,
    status: { is_authenticated: true, auth_state: 'verified' },
    accounts: [{ account: 'acct-home', label: 'Home', provider_account: null, is_primary: true,
      status: { is_authenticated: true, auth_state: 'verified' } }],
  }),
  routerProvider({
    id: chosen[1].provider,
    label: 'OpenAI',
    models: [chosen[1].model],
    status: { is_authenticated: true, auth_state: 'verified' },
  }),
];

it('shows subagent models separately even when the parent switches are off', () => {
  const models = fixture.row as unknown as Setting;
  const groups = [{ id: 'general', title: 'General', toggles: [{
    id: 'council', label: 'Council', type: 'boolean' as const, enabled: false,
    children: [{ id: 'subagents', label: 'Subagents', type: 'boolean' as const, enabled: false, children: [models] }],
  }] }];
  expect(searchMachine(groups, '').generalRows).toEqual([]);
  const result = searchMachine(groups, 'Subagent models');
  expect(result.modelRows).toEqual([models]);
  expect(searchMachine(groups, 'Routing').modelRows).toEqual([models]);
  expect(searchMachine(groups, 'Subagents').modelRows).toEqual([models]);
  expect(result.isProvidersShown).toBe(true);
  expect(searchMachine(groups, 'Models').modelRows).toEqual([models]);
  expect(result.isEmpty).toBe(false);
});

it('separates provider accounts, routing and behavior in Models', async () => {
  const user = userEvent.setup();
  const routing = { ...fixture.row, id: 'model_routing', label: 'Model routing' } as unknown as Setting;
  vi.spyOn(GatewayClient.prototype, 'cachedSettings').mockReturnValue(null);
  vi.spyOn(GatewayClient.prototype, 'settings').mockResolvedValue({
    revision: 'models-1', scope: 'global', target_id: null, groups: [{ id: 'providers', title: 'Providers', toggles: [routing, fixture.row as unknown as Setting,
      { id: 'provider_fallback', type: 'boolean', label: 'Automatic provider fallback', enabled: true }] }],
  });
  vi.spyOn(GatewayClient.prototype, 'router').mockResolvedValue(fleet);
  vi.spyOn(GatewayClient.prototype, 'mcpServers').mockResolvedValue([]);
  render(<MachineSettings gateway={{ id: 'routing', url: 'http://127.0.0.1:7890', token: 'test' }}
    speechPrefs={DEFAULT_SPEECH_PREFS} onSpeechChange={async () => DEFAULT_SPEECH_PREFS} />);
  const providers = await screen.findByRole('button', { name: 'Show Models' });
  expect(screen.queryByText('Routing')).toBeNull();
  await user.click(providers);
  for (const name of ['Providers', 'Routing', 'Behavior']) {
    expect(screen.getByRole('heading', { name })).toBeVisible();
  }
  expect(screen.queryByRole('tablist', { name: 'Models' })).toBeNull();
  expect(screen.getByText('Provider fallback')).toBeVisible();
  await user.click(screen.getByRole('button', { name: /^Agents / }));
  expect(screen.queryByText(/^Your main agent/)).toBeNull();
  await user.click(screen.getByRole('button', { name: 'About Agents' }));
  expect(screen.getByText(/^Your main agent/)).toBeVisible();
  await user.keyboard('{Escape}');
  await user.click(screen.getByRole('button', { name: /^Subagents / }));
  expect(screen.queryByText(/^Your main agent/)).toBeNull();
  expect(screen.getByRole('tablist', { name: 'Subagents' })).toBeVisible();
  expect(screen.queryByText(/^Subagents handle tasks/)).toBeNull();
  await user.click(screen.getByRole('button', { name: 'About Subagents' }));
  expect(screen.getByText(/^Subagents handle tasks/)).toBeVisible();
  await user.keyboard('{Escape}');
  expect(screen.queryByText('Vis tries the first model with quota left.')).toBeNull();
  expect(screen.queryByText(fixture.row.description)).toBeNull();
  expect(providers).toHaveAttribute('aria-expanded', 'true');
});

function open(withRouting = false, value: Setting['value'] = fixture.row.value, rows = fleet) {
  const client = new GatewayClient({ url: 'http://127.0.0.1:7890' });
  let row = { ...fixture.row, value } as unknown as Setting;
  const response = (): Settings => ({
    revision: 'models-1', scope: 'project', target_id: 'p',
    groups: [{ id: 'providers', title: 'Providers', toggles: withRouting ? [
      { ...row, id: 'model_routing', label: 'Model routing', value: { mode: 'recommended', preset: 'balanced', custom: null } },
      row,
    ] : [row] }],
  });
  vi.spyOn(client, 'cachedSettings').mockReturnValue(null);
  vi.spyOn(client, 'settings').mockImplementation(async () => response());
  vi.spyOn(client, 'cachedMcpServers').mockReturnValue([]);
  vi.spyOn(client, 'mcpServers').mockResolvedValue([]);
  vi.spyOn(client, 'cachedRouter').mockReturnValue(null);
  vi.spyOn(client, 'router').mockResolvedValue(rows);
  const write = vi.spyOn(client, 'setSetting').mockImplementation(async (_id, _action, value) => {
    row = { ...row, value: value as SettingValue };
    return row;
  });
  renderOpenBands(<ScopedSettingsDialog client={client} target={target} onClose={() => {}} />);
  return write;
}
it('shows both routing choices before opening either editor', async () => {
  const user = userEvent.setup();
  open(true);
  const routing = await screen.findByRole('button', { name: /Model routing.*Balanced/ });
  const agents = screen.getByRole('button', { name: /Subagent models.*Custom/ });
  expect(screen.queryByRole('tablist')).toBeNull();
  await user.click(agents);
  expect(agents).toHaveAttribute('aria-expanded', 'true');
  expect(routing).toHaveAttribute('aria-expanded', 'false');
  expect(screen.getByRole('tablist', { name: 'Subagent models' })).toBeVisible();
});

const asWrite = (call: unknown[]) => ({ id: call[0], action: call[1], value: call[2], scope: (call[3] as SettingsTarget).scope });
const name = (entry: { provider: string; model: string }) => `${entry.provider}/${entry.model}`;
const priority = (custom: { provider: string; model: string }[], mode: 'custom' | 'recommended' = 'custom') =>
  ({ mode, preset: 'balanced', custom }) as SettingValue;

it('lists the chosen models in order, adds one from the session picker, moves them and empties the list', async () => {
  const user = userEvent.setup();
  const write = open();
  await user.click(await screen.findByRole('button', { name: /Subagent models/ }));
  const rows = await screen.findAllByRole('listitem');
  expect(rows[0]).toHaveTextContent(chosen[0].model);
  expect(rows[1]).toHaveTextContent(chosen[1].model);
  expect(screen.getByRole('button', { name: `Move ${name(chosen[0])} up` })).toBeDisabled();

  await user.click(screen.getByRole('button', { name: 'Add model' }));
  const picker = screen.getByRole('dialog', { name: 'Model' });
  await user.click(await within(picker).findByRole('button', { name: /Anthropic/ }));
  await user.click(within(picker).getByRole('button', { name: new RegExp(`^${modelName(added.model)}`) }));
  expect(asWrite(write.mock.calls[0])).toEqual(fixture.write);
  expect(screen.queryByRole('dialog', { name: 'Model' })).toBeNull();

  expect(screen.getByRole('button', { name: `Move ${name(added)} down` })).toBeDisabled();
  await user.click(await screen.findByRole('button', { name: `Move ${name(added)} up` }));
  expect(write.mock.calls[1][2]).toEqual(priority([chosen[0], added, chosen[1]]));
  await user.click(await screen.findByRole('button', { name: `Move ${name(chosen[0])} down` }));
  expect(write.mock.calls[2][2]).toEqual(priority([added, chosen[0], chosen[1]]));

  for (const entry of [added, chosen[0], chosen[1]])
    await user.click(await screen.findByRole('button', { name: `Remove ${name(entry)}` }));
  expect(write.mock.calls[5][2]).toEqual(priority([]));
  await waitFor(() => expect(screen.queryAllByRole('listitem')).toHaveLength(0));
});

it('runs a preset and keeps the edited list for Custom', async () => {
  const user = userEvent.setup();
  const write = open();
  await user.click(await screen.findByRole('button', { name: /Subagent models/ }));
  await screen.findByLabelText('Model priority');

  await user.click(screen.getByRole('tab', { name: 'Recommended' }));
  expect(write.mock.calls[0][2]).toEqual(priority(chosen, 'recommended'));
  expect(screen.queryByLabelText('Model priority')).toBeNull();

  await user.click(screen.getByText('Cost effective'));
  expect(write.mock.calls[1][2]).toEqual({ mode: 'recommended', preset: 'cost', custom: chosen });

  await user.click(screen.getByRole('tab', { name: 'Custom' }));
  expect(write.mock.calls[2][2]).toEqual({ mode: 'custom', preset: 'cost', custom: chosen });
  expect((await screen.findAllByRole('listitem'))[0]).toHaveTextContent(chosen[0].model);
});

// An edit saved only the shown models, so a sign-out took the models of that provider out of the list.
it('keeps the models of a signed-out provider when it moves, removes and adds others', async () => {
  const user = userEvent.setup();
  const [first, signedOut] = chosen;
  const rows = [fleet[0], routerProvider({ id: signedOut.provider, label: 'OpenAI', models: [signedOut.model] })];
  const write = open(false, priority([first, signedOut, added]), rows);
  await user.click(await screen.findByRole('button', { name: /Subagent models/ }));
  expect(await screen.findAllByRole('listitem')).toHaveLength(2);
  expect(screen.queryByText(signedOut.model)).toBeNull();

  await user.click(screen.getByRole('button', { name: `Move ${name(added)} up` }));
  expect(write.mock.calls[0][2]).toEqual(priority([added, signedOut, first]));
  await user.click(await screen.findByRole('button', { name: `Remove ${name(first)}` }));
  expect(write.mock.calls[1][2]).toEqual(priority([added, signedOut]));

  await user.click(screen.getByRole('button', { name: 'Add model' }));
  const picker = screen.getByRole('dialog', { name: 'Model' });
  await user.click(await within(picker).findByRole('button', { name: /Anthropic/ }));
  await user.click(within(picker).getByRole('button', { name: new RegExp(`^${modelName(first.model)}`) }));
  expect(write.mock.calls[2][2]).toEqual(priority([added, signedOut, first]));
});

it('keeps the account of each route when it reads, moves and saves the list', async () => {
  const user = userEvent.setup();
  const [first, second] = chosen;
  const work = { ...first, account: 'acct-work' };
  const home = { ...first, account: 'acct-home' };
  const write = open(false, { mode: 'custom', preset: 'balanced', custom: [work, second, home] });
  await user.click(await screen.findByRole('button', { name: /Subagent models.*Custom · 3/ }));

  const rows = await screen.findAllByRole('listitem');
  expect(rows.map((row) => row.textContent)).toEqual([
    `1${first.model}Anthropic · acct-work`, `2${second.model}OpenAI`, `3${first.model}Anthropic · Home`,
  ]);
  await user.click(screen.getByRole('button', { name: `Move ${name(second)} up` }));
  expect(write.mock.calls[0][2]).toEqual(priority([second, work, home]));
  await user.click(await screen.findByRole('button', { name: `Remove ${first.provider}@Home/${first.model}` }));
  expect(write.mock.calls[1][2]).toEqual(priority([second, work]));

  await user.click(screen.getByRole('tab', { name: 'Recommended' }));
  expect(write.mock.calls[2][2]).toEqual(priority([second, work], 'recommended'));
});
