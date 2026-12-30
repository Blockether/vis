import { createElement } from 'react';
import type { ComposerResponseControlsModel } from '@/components/ComposerResponseControls/ComposerResponseControls';
import { ProviderMark } from '@/components/ProviderMark/ProviderMark';
import { routeText } from '@/lib/provider-accounts';
import type { PickerKnob } from '@/scenes/Router/RouterScreen';
import type { SessionParts } from './model';

export function buildResponseControls({
  modelPreferences: { modelPref, setRouterAnchor, openRouter },
  responseSettings: {
    defaultPref, modelFleet, speedCycle, reasoningBusy, setCodexSpeed,
    flipSwitch, chooseReasoning, cycleReasoning, cycleResponseControl,
  },
  modelOptions: {
    codexSpeedAvailable, selectedModel, modelProvider, reasoningPick, reasoningLevel,
  },
}: Pick<SessionParts, 'modelPreferences' | 'responseSettings' | 'modelOptions'>) {
  // provider@label/model when the provider has several accounts: the account the session runs on.
  const modelLabel = routeText(modelPref?.model ? modelPref : defaultPref, modelFleet) ?? selectedModel;
  const speedValue = speedCycle?.value ?? (typeof codexSpeedAvailable?.value === 'string'
    ? codexSpeedAvailable.value
    : codexSpeedAvailable?.enabled ? 'fast' : 'normal');
  const responseControls: ComposerResponseControlsModel = {
    model: {
      value: modelLabel ?? 'model',
      title: modelLabel ?? 'Change provider and model',
      mark: modelProvider ? createElement(ProviderMark, { provider: modelProvider }) : undefined,
      choose: openRouter,
      follow: setRouterAnchor,
    },
    reasoning: !reasoningPick
      ? undefined
      : reasoningPick.setting.id === 'reasoning_level'
        ? {
            label: reasoningPick.setting.label,
            value: reasoningLevel,
            busy: reasoningBusy,
            cycle: () =>
              cycleReasoning(reasoningPick.setting, reasoningPick.choices, reasoningLevel),
          }
        : {
            label: reasoningPick.setting.label,
            value: reasoningLevel,
            choices: reasoningPick.choices,
            busy: reasoningBusy,
            choose: (value: string) => chooseReasoning(reasoningPick.setting, value),
          },
    speed: codexSpeedAvailable
      ? {
          label: 'Speed',
          value: speedValue,
          busy: Boolean(speedCycle),
          cycle: () => codexSpeedAvailable.type === 'boolean'
            ? flipSwitch(codexSpeedAvailable, codexSpeedAvailable.enabled ?? false, setCodexSpeed)
            : cycleResponseControl('codex_fast_mode', codexSpeedAvailable, setCodexSpeed),
        }
      : undefined,
  };

  return { modelLabel, speedValue, responseControls };
}

export function buildPickerKnobs({
  responseSettings: {
    speedCycle, setCodexSpeed, flipSwitch, chooseResponseValue,
  },
  modelOptions: { codexSpeedAvailable },
  responseControls: { speedValue },
}: Pick<SessionParts, 'responseSettings' | 'modelOptions' | 'responseControls'>) {
  const isSwitch = codexSpeedAvailable?.type === 'boolean';
  const speedKnob: PickerKnob | null = codexSpeedAvailable ? {
    id: 'speed',
    label: 'Speed',
    value: speedValue,
    choices: isSwitch ? ['normal', 'fast'] : codexSpeedAvailable.choices ?? [],
    busy: Boolean(speedCycle),
    choose: async (value) => {
      if (!isSwitch) return chooseResponseValue('codex_fast_mode', codexSpeedAvailable, value, setCodexSpeed);
      const on = codexSpeedAvailable.enabled ?? false;
      if ((value === 'fast') !== on) await flipSwitch(codexSpeedAvailable, on, setCodexSpeed);
    },
  } : null;
  const pickerKnobs = speedKnob ? [speedKnob] : [];

  return { pickerKnobs };
}
