import { Text } from '@/components/Text/Text';
import { Example, Row } from '@/design/Example';
import { ProviderMark } from './ProviderMark';

export const group = 'Settings';

const colour = [
  { id: 'anthropic', label: 'Anthropic' }, { id: 'mistral', label: 'Mistral' }, { id: 'deepseek', label: 'DeepSeek' },
  { id: 'nvidia', label: 'NVIDIA' }, { id: 'huggingface', label: 'Hugging Face' },
];
const ink = [
  { id: 'openai', label: 'OpenAI' }, { id: 'github-copilot', label: 'GitHub Copilot' }, { id: 'openrouter', label: 'OpenRouter' },
  { id: 'ollama', label: 'Ollama' }, { id: 'xai', label: 'xAI' },
];
const unknown = [{ id: 'my-provider', label: 'My provider' }];

function Marks({ providers }: { providers: typeof colour }) {
  return providers.map((provider) => (
    <span key={provider.id} className="flex items-center gap-(--layout-sm)">
      <ProviderMark provider={provider} /><Text variant="option">{provider.label}</Text>
    </span>
  ));
}

export default function ProviderMarkExample() {
  return (
    <Example component="ProviderMark" summary="The logo of a model provider, or its first letter.">
      <Row label="colour"><Marks providers={colour} /></Row>
      <Row label="text ink"><Marks providers={ink} /></Row>
      <Row label="no logo"><Marks providers={unknown} /></Row>
      <Row label="sizes">
        {['size-(--icon-mark)', 'size-(--icon-row)', 'size-(--icon-action)'].map((size) => (
          <ProviderMark key={size} provider={colour[0]} className={size} />
        ))}
      </Row>
    </Example>
  );
}
