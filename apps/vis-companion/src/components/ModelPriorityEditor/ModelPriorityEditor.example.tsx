import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import type { FleetModel, ModelPresets } from '@/lib/model-priority';
import type { ModelsValue } from '@/lib/wire.generated';
import { ModelPriorityEditor } from './ModelPriorityEditor';

export const group = 'Settings';

const large = { provider: 'anthropic', model: 'claude-opus-5-6' };
const middle = { provider: 'openai-codex', model: 'gpt-6.2-sol' };
const small = { provider: 'anthropic', model: 'claude-haiku-5-5' };
const fleet: FleetModel[] = [large, middle, small];
const presets: ModelPresets = { quality: [large, middle], balanced: [middle, large], cost: [small] };

function Editor({ label, initial }: { label: string; initial: ModelsValue }) {
  const [value, setValue] = useState(initial);
  const custom = value.custom ?? [];
  // The app opens the model picker here. The example takes the next model that the list does not hold.
  function add() {
    const next = fleet.find(({ model }) => !custom.some((entry) => entry.model === model));
    if (next) setValue({ ...value, custom: [...custom, next] });
  }
  return (
    <Row label={label}>
      <div className="settings-view w-full min-w-0 border border-edge">
        <ModelPriorityEditor label={label} value={value} presets={presets} available={fleet}
          labels={{ anthropic: 'Anthropic', 'openai-codex': 'OpenAI Codex' }} accounts={{ a1: 'work' }}
          onChange={setValue} onAdd={add} />
      </div>
    </Row>
  );
}

export default function ModelPriorityEditorExample() {
  return (
    <Example component="ModelPriorityEditor" summary="The order of models for a turn: a ready preset or an own list.">
      <Editor label="Recommended" initial={{ mode: 'recommended', preset: 'balanced', custom: null }} />
      <Editor label="Custom" initial={{ mode: 'custom', preset: 'balanced', custom: [{ ...middle, account: 'a1' }, large] }} />
      <Editor label="Empty" initial={{ mode: 'custom', preset: 'balanced', custom: [] }} />
    </Example>
  );
}
