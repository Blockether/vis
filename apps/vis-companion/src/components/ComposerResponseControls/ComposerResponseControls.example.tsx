import { useState } from 'react';
import { ProviderMark } from '@/components/ProviderMark';
import { Checkbox } from '@/components/Checkbox';
import { Example, Preview } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { ComposerResponseControls } from './ComposerResponseControls';

export const group = 'Composer';

const models = [
  { provider: { id: 'anthropic', label: 'Anthropic' }, value: 'anthropic/claude-opus-5-6' },
  { provider: { id: 'openai', label: 'OpenAI' }, value: 'openai/gpt-6.3-astra' },
] as const;
const local = { id: 'ollama', label: 'Ollama' };
const levels = ['low', 'medium', 'high'];

export default function ComposerResponseControlsExample() {
  const mode = useVariants('Default', 'Long name');
  const [withLevel, setWithLevel] = useState(false);
  const [index, setIndex] = useState(0);
  const [level, setLevel] = useState(levels[1]);
  const narrow = mode.selected === 'Long name';
  const { provider, value } = narrow ? { provider: local, value: 'ollama/a-model-with-a-very-long-name-32b' } : models[index];
  function next() {
    if (narrow) mode.onSelect('Default');
    else setIndex((index + 1) % models.length);
  }
  return (
    <Example component="ComposerResponseControls" summary="Press the model to change it. The reasoning level hides on phones." variants={mode}>
      <Preview controls={<Checkbox className="max-sm:hidden" checked={withLevel} onCheckedChange={setWithLevel}>Reasoning level</Checkbox>}>
        <div className={narrow ? 'flex w-36 min-w-0 border border-edge' : 'flex min-w-0'}>
          <ComposerResponseControls controls={{
            model: { value, title: value, mark: <ProviderMark provider={provider} />, choose: next },
            reasoning: withLevel ? { label: 'Reasoning', value: level, choices: levels, busy: false, choose: setLevel } : undefined,
          }} />
        </div>
      </Preview>
    </Example>
  );
}
