// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import userEvent from '@testing-library/user-event';
import { GatewayClient } from '../../lib/gateway';
import { DEFAULT_SPEECH_PREFS } from '../../lib/storage';
import { renderOpenBands } from '../../test-settings';
import type { DecisionModel, Toggle, ToggleGroup } from '../../lib/types';
import { DecisionModelsPanel } from './DecisionModelsPanel';
import { MachineSettings, searchMachine } from './MachineSettings';
import { SettingsSection } from './SettingsLayout';

const cold: DecisionModel = {
  model_ref: 'd3-edge', revision: 'abc', installed: false, residency: 'cold',
  variants: { int8: { installed: false, residency: 'cold' } },
};
const ready: DecisionModel = {
  ...cold, installed: true, residency: 'ready', variants: { int8: { installed: true, residency: 'ready' } },
};

function open(client: Pick<GatewayClient, 'decisionModels' | 'loadDecisionModel' | 'testDecisionModel'>, search = '') {
  render(<SettingsSection title="Engines" defaultOpen>
    <DecisionModelsPanel defaultOpen client={client} search={search} />
  </SettingsSection>);
}

afterEach(() => { cleanup(); vi.useRealTimers(); vi.restoreAllMocks(); });

it('expands just the model row whose actions were requested', async () => {
  const loadDecisionModel = vi.fn();
  open({
    decisionModels: async () => ({ models: [cold, { ...ready, model_ref: 'other' }] }),
    loadDecisionModel,
    testDecisionModel: vi.fn(),
  });

  expect(screen.queryByRole('button', { name: /d3-edge Not installed/ })).toBeNull();
  const first = await screen.findByRole('button', { name: /d3-edge Not installed/ });
  const second = screen.getByRole('button', { name: /other Loaded/ });
  expect(first).toHaveAttribute('aria-expanded', 'false');
  expect(screen.queryByRole('button', { name: 'Download and load d3-edge' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Test other' })).toBeNull();

  fireEvent.click(first);
  expect(first).toHaveAttribute('aria-expanded', 'true');
  expect(screen.getByRole('button', { name: 'Download and load d3-edge' })).toBeVisible();
  expect(second).toHaveAttribute('aria-expanded', 'false');
  expect(loadDecisionModel).not.toHaveBeenCalled();

  fireEvent.click(second);
  expect(screen.getByRole('button', { name: 'Test other' })).toBeVisible();
  fireEvent.click(first);
  expect(screen.queryByRole('button', { name: 'Download and load d3-edge' })).toBeNull();
  expect(screen.getByRole('button', { name: 'Test other' })).toBeVisible();
});

it('downloads a catalog model, retries a failed load and runs an inference against that model', async () => {
  let finish!: (value: DecisionModel) => void;
  const loadDecisionModel = vi.fn()
    .mockRejectedValueOnce(new Error('Disk is full'))
    .mockReturnValueOnce(new Promise<DecisionModel>((resolve) => { finish = resolve; }));
  const testDecisionModel = vi.fn().mockResolvedValue({ answers: { intent: { choice: 'question' } } });
  open({ decisionModels: async () => ({ models: [cold] }), loadDecisionModel, testDecisionModel });

  fireEvent.click(await screen.findByRole('button', { name: /d3-edge Not installed/ }));
  fireEvent.click(screen.getByRole('button', { name: 'Download and load d3-edge' }));
  expect(await screen.findByRole('alert')).toHaveTextContent('Disk is full');
  fireEvent.click(screen.getByRole('button', { name: 'Download and load d3-edge' }));
  expect(screen.getByText('Downloading and loading…')).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Test d3-edge' })).toBeNull();
  await act(async () => finish(ready));
  expect(screen.getByText('Loaded')).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'Test d3-edge' }));
  expect(await screen.findByText('Test result: question')).toBeVisible();
  expect(loadDecisionModel).toHaveBeenLastCalledWith('d3-edge');
  expect(testDecisionModel).toHaveBeenCalledWith('d3-edge');
});

it('asks for consent separately before downloading each Liquid model', async () => {
  const notice = 'Commercial use is subject to the licence terms.';
  const liquid = (model_ref: string): DecisionModel => ({
    ...cold, model_ref, license: 'LFM Open License',
    license_url: `https://huggingface.co/LiquidAI/${model_ref}-GGUF/blob/main/LICENSE`,
    notice,
  });
  const omni = liquid('d1-omni-600M');
  const three = liquid('d1-3B');
  const loadDecisionModel = vi.fn(async (modelRef: string) => ({
    ...(modelRef === omni.model_ref ? omni : three), ...ready, model_ref: modelRef,
  }));
  open({ decisionModels: async () => ({ models: [cold, omni, three] }), loadDecisionModel, testDecisionModel: vi.fn() });
  const user = userEvent.setup();
  expect(await screen.findByRole('button', { name: /d3-edge Not installed/ })).toBeVisible();

  await user.click(screen.getByRole('button', { name: /d1-omni-600M Not installed/ }));
  expect(screen.getByRole('link', { name: 'LFM Open License' })).toHaveAttribute('href', omni.license_url);
  expect(screen.getByText(notice)).toBeVisible();
  const downloadOmni = () => user.click(screen.getByRole('button', { name: 'Download and load d1-omni-600M' }));
  await downloadOmni();
  expect(screen.getByRole('group', { name: /Accept LFM Open License.*d1-omni-600M/ })).toBeVisible();
  expect(loadDecisionModel).not.toHaveBeenCalled();
  expect(screen.getByRole('button', { name: 'Cancel' })).toHaveFocus();
  await user.keyboard('{Enter}');
  expect(loadDecisionModel).not.toHaveBeenCalled();
  expect(screen.queryByRole('button', { name: 'Accept and download' })).toBeNull();
  await downloadOmni();
  await user.click(screen.getByRole('button', { name: 'Accept and download' }));
  expect(loadDecisionModel).toHaveBeenCalledExactlyOnceWith(omni.model_ref, true);

  const disclosure = screen.getByRole('button', { name: /d1-3B Not installed/ });
  await user.click(disclosure);
  const row = within(disclosure.parentElement!);
  expect(row.getByRole('link', { name: 'LFM Open License' })).toHaveAttribute('href', three.license_url);
  await user.click(screen.getByRole('button', { name: 'Download and load d1-3B' }));
  expect(loadDecisionModel).toHaveBeenCalledTimes(1);
  await user.click(screen.getByRole('button', { name: 'Accept and download' }));
  expect(loadDecisionModel).toHaveBeenLastCalledWith(three.model_ref, true);
});

it('loads installed Liquid and uninstalled D3 without asking for consent', async () => {
  const installed: DecisionModel = {
    ...cold, model_ref: 'd1-3B', installed: true, license: 'LFM Open License',
  };
  const loadDecisionModel = vi.fn(async (model_ref: string) => ({ ...ready, model_ref }));
  open({
    decisionModels: async () => ({ models: [{ ...cold, license: 'Apache-2.0' }, installed] }),
    loadDecisionModel,
    testDecisionModel: vi.fn(),
  });
  fireEvent.click(await screen.findByRole('button', { name: /d3-edge Not installed/ }));
  fireEvent.click(screen.getByRole('button', { name: 'Download and load d3-edge' }));
  await screen.findByRole('button', { name: /d3-edge Loaded/ });
  fireEvent.click(screen.getByRole('button', { name: /d1-3B Installed/ }));
  fireEvent.click(screen.getByRole('button', { name: 'Load d1-3B' }));
  await screen.findByRole('button', { name: /d1-3B Loaded/ });
  expect(loadDecisionModel.mock.calls).toEqual([['d3-edge'], ['d1-3B']]);
});

it('retries a catalog error, finds a model by ref and refreshes its idle residency', async () => {
  vi.useFakeTimers();
  const installed: DecisionModel = {
    ...cold, installed: true, variants: { int8: { installed: true, residency: 'cold' } },
  };
  const decisionModels = vi.fn()
    .mockRejectedValueOnce(new Error('Network failed'))
    .mockResolvedValueOnce({ models: [ready, { ...cold, model_ref: 'other' }] })
    .mockResolvedValue({ models: [installed] });
  open({ decisionModels, loadDecisionModel: vi.fn(), testDecisionModel: vi.fn() }, 'd3_edge');
  await act(() => vi.advanceTimersByTimeAsync(0));
  expect(screen.getByRole('alert')).toHaveTextContent('Network failed');
  fireEvent.click(screen.getByRole('button', { name: 'Retry' }));
  await act(() => vi.advanceTimersByTimeAsync(0));
  expect(screen.getByText('Loaded')).toBeVisible();
  expect(screen.queryByText('other')).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: /d3-edge Loaded/ }));
  await act(() => vi.advanceTimersByTimeAsync(5_000));
  expect(screen.getByText('Installed · not loaded')).toBeVisible();
  expect(screen.getByRole('button', { name: 'Load d3-edge' })).toBeVisible();
  expect(screen.getByRole('button', { name: 'Test d3-edge' })).toBeVisible();
});

it('moves speech options and independent model timeouts out of General without moving Sounds', () => {
  const row = (id: string, label: string): Toggle => ({ id, label, type: 'boolean', enabled: false });
  const sounds = row('sounds', 'Sounds');
  const memory = row('speech_model_memory', 'Voice model memory limit');
  const preload = row('speech_preload_model', 'Preload the voice model');
  const decision = row('engine_idle_d3_edge', 'D3 Edge idle timeout');
  const speech = row('engine_idle_gigaam_multilingual_v2_q8', 'GigaAM idle timeout');
  const groups: ToggleGroup[] = [
    { id: 'general', title: 'General', toggles: [sounds, memory] },
    { id: 'engines', title: 'Engines', toggles: [preload, decision, speech] },
  ];
  expect(searchMachine(groups, '').generalRows).toEqual([]);
  expect(searchMachine(groups, '').sounds).toEqual([sounds]);
  expect(searchMachine(groups, '').speechOptions).toEqual([memory, preload]);
  expect(searchMachine(groups, '').engineRows).toEqual([decision, speech]);
  expect(searchMachine(groups, 'memory').isGeneralShown).toBe(false);
  const match = searchMachine(groups, 'd3-edge');
  expect(match.isEmpty).toBe(false);
  expect(match.isGeneralShown).toBe(false);
  expect(match.engineRows).toEqual([decision]);
  expect(match.isDecisionShown).toBe(true);
});

it('keeps engine summaries visible when expanding models and timeouts', async () => {
  vi.spyOn(GatewayClient.prototype, 'cachedSettings').mockReturnValue(null);
  vi.spyOn(GatewayClient.prototype, 'settings').mockResolvedValue({
    revision: 'tabs', groups: [{ id: 'engines', title: 'Engines', toggles: [
      { id: 'engine_idle_d3_edge', label: 'D3 Edge idle timeout', type: 'enum', value: '1 hour', choices: ['1 hour'] },
    ] }],
  });
  vi.spyOn(GatewayClient.prototype, 'capabilities').mockResolvedValue({ features: {} } as Awaited<ReturnType<GatewayClient['capabilities']>>);
  vi.spyOn(GatewayClient.prototype, 'decisionModels').mockResolvedValue({ models: [ready] });
  vi.spyOn(GatewayClient.prototype, 'generationModels').mockResolvedValue({ backends: [], models: [] });
  renderOpenBands(<MachineSettings
    gateway={{ url: 'http://tabs-test.example.com' }} speechPrefs={DEFAULT_SPEECH_PREFS}
    onSpeechChange={async () => DEFAULT_SPEECH_PREFS} search="Engines"
  />);
  const idle = await screen.findByRole('button', { name: /Idle timeout/ });
  expect(screen.queryByRole('tablist', { name: 'Engines' })).toBeNull();
  expect(await screen.findByRole('button', { name: /Generation 0 models/ })).toHaveAttribute('aria-expanded', 'false');
  fireEvent.click(await screen.findByRole('button', { name: /Decision 1 model/ }));
  expect(screen.getByText('Loaded')).toBeVisible();
  expect(screen.getByText('Loaded').closest('.bg-input')).toBeNull();
  expect(screen.queryByText('D3 Edge idle timeout')).toBeNull();
  fireEvent.click(idle);
  expect(screen.getByRole('combobox', { name: 'D3 Edge idle timeout' })).toBeVisible();
  expect(screen.getByRole('button', { name: /Speech to text/ })).toBeVisible();
});

it('saves the decision and speech idle choices by their own gateway setting IDs', async () => {
  const idle = (id: string, label: string): Toggle => ({
    id, label, type: 'enum', value: '1 hour', choices: ['1 minute', '5 minutes', '1 hour'],
  });
  const decision = idle('engine_idle_d3_edge', 'D3 Edge idle timeout');
  const speech = idle('engine_idle_gigaam_multilingual_v2_q8', 'GigaAM idle timeout');
  vi.spyOn(GatewayClient.prototype, 'cachedSettings').mockReturnValue(null);
  vi.spyOn(GatewayClient.prototype, 'settings').mockResolvedValue({
    revision: 'engine-test', groups: [{ id: 'engines', title: 'Engines', toggles: [decision, speech] }],
  });
  const write = vi.spyOn(GatewayClient.prototype, 'setSetting').mockImplementation(async (id, _action, value) => ({
    ...(id === decision.id ? decision : speech), value,
  }));
  renderOpenBands(<MachineSettings
    gateway={{ url: 'http://idle-test.example.com' }} speechPrefs={DEFAULT_SPEECH_PREFS}
    onSpeechChange={async () => DEFAULT_SPEECH_PREFS} search="idle timeout per model"
  />);

  const decisionPicker = await screen.findByRole('combobox', { name: decision.label });
  const speechPicker = screen.getByRole('combobox', { name: speech.label });
  const user = userEvent.setup();
  await user.click(decisionPicker);
  await user.click(screen.getByRole('option', { name: '1 minute' }));
  await waitFor(() => expect(decisionPicker).toHaveTextContent('1 minute'));
  expect(speechPicker).toHaveTextContent('1 hour');
  await user.click(speechPicker);
  await user.click(screen.getByRole('option', { name: '5 minutes' }));
  await waitFor(() => expect(speechPicker).toHaveTextContent('5 minutes'));
  expect(decisionPicker).toHaveTextContent('1 minute');
  expect(write.mock.calls).toEqual([[decision.id, 'value', '1 minute'], [speech.id, 'value', '5 minutes']]);
});
