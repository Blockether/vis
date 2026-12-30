import { Example } from '@/design/Example';
import { Text } from './Text';

export const group = 'Text';

const texts = ['page', 'band', 'group', 'heading', 'section', 'label', 'option', 'description', 'meta', 'setting-value', 'band-label', 'tally'] as const;
const inks = ['default', 'inherit', 'hint', 'error'] as const;

export default function TextExample() {
  return (
    <Example component="Text" summary="The type roles and inks.">
      <div className="grid w-full items-baseline gap-(--layout-md) sm:grid-cols-2">
        {texts.map((variant) => <Text key={variant} variant={variant}>{variant}</Text>)}
      </div>
      {inks.map((ink) => <Text key={ink} variant="label" ink={ink}>{ink} ink</Text>)}
      <Text variant="label" size="compact">compact label</Text>
    </Example>
  );
}
