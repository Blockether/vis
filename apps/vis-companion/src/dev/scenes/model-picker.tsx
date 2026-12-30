import { useEffect, useMemo, useState } from 'react';
import { ButtonBase } from '@/components/Button/Button';
import { STORY_FLEET_CLIENT, STORY_FLEET_PROVIDERS, STORY_SESSION } from '@/dev/story-data';
import type { GatewayClient } from '@/lib/gateway';
import type { RouterProvider } from '@/lib/wire.generated';
import { ProviderRouterDialog, type PickerKnob } from '@/scenes/Router/RouterScreen';

const noop = () => {};
const MODES = ['quick', 'balanced', 'deep'];
const RUNGS = ['none', 'minimal', 'low', 'medium', 'high', 'xhigh', 'max'];
const LEVELS: Record<string, [levels: string[], value: string]> = {
  quick: [MODES, 'quick'], balanced: [MODES, 'balanced'], deep: [MODES, 'deep'], exact: [RUNGS, 'high'],
  first: [RUNGS, 'none'], strong: [RUNGS, 'xhigh'],
};
const speed: PickerKnob = { id: 'speed', label: 'Speed', value: 'normal', choices: ['normal', 'fast', 'ultrafast'], busy: false, choose: noop };

/** The fleet with the Codex quota spent: its logo stands last, in gray. */
const fleet = STORY_FLEET_PROVIDERS.map((provider): RouterProvider => provider.id !== 'openai-codex' ? {
  // The longest label of a preset: the column must show it whole.
  ...provider, label: provider.id === 'anthropic' ? 'Anthropic (Subscription)' : provider.label,
} : {
  ...provider,
  label: 'OpenAI (Subscription)',
  model_details: provider.models.map((name) => ({
    name, is_reasoning_effort_configurable: false, reasoning_effort_options: [],
    verbosity_style: null, thinking_display_style: null,
    modalities: { input: ['text', 'image', 'pdf', 'audio', 'video'], output: ['text'] },
  })),
  limits: { ...provider.limits, dynamic: { ...provider.limits.dynamic, limits: provider.limits.dynamic.limits.map((row) => ({
    ...row, presentation: row.presentation && { ...row.presentation, is_exhausted: true },
  })) } },
});
const client = Object.assign(Object.create(STORY_FLEET_CLIENT) as GatewayClient, {
  cachedRouter: () => fleet, router: async () => fleet,
});

/** The model picker over its button, with the reasoning slider in its foot. */
export function ModelPickerScene({ state, ready }: { state: string; ready: () => void }) {
  const [anchor, setAnchor] = useState<HTMLElement | null>(null);
  const [levels, value] = LEVELS[state]!;
  const reasoning = useMemo(() => ({ label: 'Reasoning effort', value, choices: levels, busy: false, choose: noop }), [levels, value]);
  useEffect(() => {
    // The thumb glides to its level first.
    const timer = setTimeout(ready, 900);
    return () => clearTimeout(timer);
  }, [state, ready]);
  return (
    <main className="flex h-dvh flex-col justify-end p-(--layout-md)">
      <ButtonBase ref={setAnchor} type="button" className="self-start">Claude Opus 5.5</ButtonBase>
      {anchor && (
        <ProviderRouterDialog client={client} sid={STORY_SESSION.id} onClose={noop} onManageProvider={noop}
          pin={{ provider: 'anthropic', model: 'claude-opus-5-5' }} anchor={anchor}
          reasoning={reasoning} knobs={RUNGS === levels || state === 'quick' ? [speed] : []} />
      )}
    </main>
  );
}
