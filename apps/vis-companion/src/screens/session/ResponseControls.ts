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
    setThinkingSummary, flipSwitch, chooseReasoning, cycleReasoning, cycleResponseControl,
  },
  modelOptions: {
    codexSpeedAvailable, selectedModel, modelProvider, reasoningPick, reasoningLevel, verbosityAvailable,
    thinkingSummaryAvailable,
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
    thinking: thinkingSummaryAvailable
      ? {
          enabled: thinkingSummaryAvailable.enabled ?? true,
          busy: false,
          toggle: () =>
            flipSwitch(
              thinkingSummaryAvailable,
              thinkingSummaryAvailable.enabled ?? true,
              setThinkingSummary,
            ),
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
    verbosityCycle, speedCycle, setVerbosity, setCodexSpeed, setThinkingSummary, flipSwitch,
    chooseResponseValue,
  },
  modelOptions: { codexSpeedAvailable, verbosityAvailable, thinkingSummaryAvailable },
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
      if (!isSwitch) return chooseResponseValue(codexSpeedAvailable, value, setCodexSpeed);
      const on = codexSpeedAvailable.enabled ?? false;
      if ((value === 'fast') !== on) await flipSwitch(codexSpeedAvailable, on, setCodexSpeed);
    },
  } : null;
  const verbosityKnob: PickerKnob | null = verbosityAvailable && hasVerbosity ? {
    id: 'verbosity',
    label: verbosityAvailable.label,
    value: verbosityValue,
    choices: verbosityAvailable.choices ?? [],
    busy: Boolean(verbosityCycle),
    choose: (value) => chooseResponseValue(verbosityAvailable, value, setVerbosity),
  } : null;
  const shown = thinkingSummaryAvailable ? thinkingSummaryAvailable.enabled ?? true : false;
  const thinkingKnob: PickerKnob | null = thinkingSummaryAvailable ? {
    id: 'thinking',
    label: 'Thinking summary',
    value: shown ? 'summarized' : 'omitted',
    choices: ['summarized', 'omitted'],
    busy: false,
    choose: async (value) => {
      if ((value === 'summarized') !== shown) await flipSwitch(thinkingSummaryAvailable, shown, setThinkingSummary);
    },
  } : null;
  const pickerKnobs = [
    ...(codexSpeedAvailable ? [speedKnob!] : []),
    ...(verbosityAvailable && hasVerbosity ? [verbosityKnob!] : []),
    ...(thinkingSummaryAvailable ? [thinkingKnob!] : []),
  ];

  return { pickerKnobs };
}
