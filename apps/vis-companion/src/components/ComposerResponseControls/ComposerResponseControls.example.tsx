import { useState } from 'react';
import { ProviderMark } from '@/components/ProviderMark/ProviderMark';
import { Example, Row } from '@/design/Example';
import { ComposerResponseControls } from './ComposerResponseControls';

export const group = 'Composer';

const models = [
  { provider: { id: 'anthropic', label: 'Anthropic' }, value: 'anthropic/claude-opus-5-6' },
  { provider: { id: 'openai', label: 'OpenAI' }, value: 'openai/gpt-6.3-astra' },
] as const;
const local = { id: 'ollama', label: 'Ollama' };
const levels = ['low', 'medium', 'high'];

export default function ComposerResponseControlsExample() {
  const [index, setIndex] = useState(0);
  const { provider, value } = models[index];
  const next = () => setIndex((index + 1) % models.length);
  const model = { value, title: value, mark: <ProviderMark provider={provider} />, choose: next };
  return (
    <Example component="ComposerResponseControls" summary="The model of the next turn. Here a press takes the next one.">
      <Row label="model"><ComposerResponseControls controls={{ model }} /></Row>
      <Row label="with level">
        <ComposerResponseControls controls={{
          model, reasoning: { label: 'Reasoning', value: levels[index], choices: levels, busy: false, choose: () => {} },
        }} />
      </Row>
      <Row label="long name">
        <div className="flex w-36 min-w-0 border border-edge">
          <ComposerResponseControls controls={{ model: { ...model, value: 'ollama/a-model-with-a-very-long-name-32b', mark: <ProviderMark provider={local} /> } }} />
        </div>
      </Row>
    </Example>
  );
}
