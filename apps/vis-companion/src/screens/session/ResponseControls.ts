import { createElement } from 'react';
import type { ComposerResponseControlsModel } from '../../components/ComposerResponseControls';
import { ProviderMark } from '../../components/ProviderMark';
import { routeText } from '../../lib/provider-accounts';
import type { PickerKnob } from '../RouterScreen';
import type { SessionParts } from './model';

export function buildResponseControls({
  modelPreferences: { modelPref, setRouterAnchor, openRouter },
  responseSettings: {
    defaultPref, modelFleet, verbosityCycle, speedCycle, reasoningBusy, setVerbosity, setCodexSpeed,
    flipSwitch, chooseReasoning, cycleReasoning, cycleResponseControl,
  },
  modelOptions: {
    codexSpeedAvailable, selectedModel, modelProvider, reasoningPick, reasoningLevel, verbosityAvailable,
  },
}: Pick<SessionParts, 'modelPreferences' | 'responseSettings' | 'modelOptions'>) {
  // provider@label/model when the provider has several accounts: the account the session runs on.
  const modelLabel = routeText(modelPref?.model ? modelPref : defaultPref, modelFleet) ?? selectedModel;
  const speedValue = speedCycle?.value ?? (typeof codexSpeedAvailable?.value === 'string'
    ? codexSpeedAvailable.value
    : codexSpeedAvailable?.enabled ? 'fast' : 'normal');
  const verbosityValue = verbosityCycle?.value ?? (typeof verbosityAvailable?.value === 'string'
    ? verbosityAvailable.value
    : 'default');
  const hasVerbosity = !!verbosityAvailable?.choices?.length;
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
    verbosity:
      verbosityAvailable && hasVerbosity
        ? {
            label: verbosityAvailable.label,
            value: verbosityValue,
            busy: Boolean(verbosityCycle),
            cycle: () => cycleResponseControl('verbosity', verbosityAvailable, setVerbosity),
          }
        : undefined,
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

  return { modelLabel, speedValue, verbosityValue, hasVerbosity, responseControls };
}

export function buildPickerKnobs({
  responseSettings: {
    verbosityCycle, speedCycle, setVerbosity, setCodexSpeed, flipSwitch,
    chooseResponseValue, simplifiedThinking,
  },
  modelOptions: { codexSpeedAvailable, verbosityAvailable },
  responseControls: { speedValue, verbosityValue, hasVerbosity },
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
  // With exact levels the low-to-high row is the thinking of the model. A second one, for the
  // length of the answer, reads as the same thing.
  const isExact = simplifiedThinking?.enabled === false;
  const verbosityKnob: PickerKnob | null = verbosityAvailable && hasVerbosity && !isExact ? {
    id: 'verbosity',
    label: verbosityAvailable.label,
    value: verbosityValue,
    choices: verbosityAvailable.choices ?? [],
    busy: Boolean(verbosityCycle),
    choose: (value) => chooseResponseValue('verbosity', verbosityAvailable, value, setVerbosity),
  } : null;
  const pickerKnobs = [
    ...(speedKnob ? [speedKnob] : []),
    ...(verbosityKnob ? [verbosityKnob] : []),
  ];

  return { pickerKnobs };
}
