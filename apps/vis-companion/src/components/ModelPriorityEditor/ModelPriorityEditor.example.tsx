import { useState } from 'react';
import { Example } from '@/design/Example';
import type { FleetModel, ModelPresets } from '@/lib/model-priority';
import type { ModelsValue } from '@/lib/wire.generated';
import { ModelPriorityEditor } from './ModelPriorityEditor';

export const group = 'Settings';

const large = { provider: 'anthropic', model: 'claude-opus-5-6' };
const middle = { provider: 'openai-codex', model: 'gpt-6.2-sol' };
const small = { provider: 'anthropic', model: 'claude-haiku-5-5' };
const fleet: FleetModel[] = [large, middle, small];
const presets: ModelPresets = { quality: [large, middle], balanced: [middle, large], cost: [small] };

export default function ModelPriorityEditorExample() {
  const [value, setValue] = useState<ModelsValue>({
    mode: 'recommended', preset: 'balanced', custom: [{ ...middle, account: 'a1' }, large],
  });
  const custom = value.custom ?? [];
  // The app opens the model picker here. The example takes the next model that the list does not hold.
  function add() {
    const next = fleet.find(({ model }) => !custom.some((entry) => entry.model === model));
    if (next) setValue({ ...value, custom: [...custom, next] });
  }
  return (
    <Example component="ModelPriorityEditor" summary="Choose a preset or open Custom to reorder, remove and add models.">
      <div className="settings-view w-full min-w-0 border border-edge">
        <ModelPriorityEditor label="Model priority" value={value} presets={presets} available={fleet}
          labels={{ anthropic: 'Anthropic', 'openai-codex': 'OpenAI Codex' }} accounts={{ a1: 'work' }}
          onChange={setValue} onAdd={add} />
      </div>
    </Example>
  );
}
