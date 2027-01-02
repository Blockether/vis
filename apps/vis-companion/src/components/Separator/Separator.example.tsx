import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { Separator } from './Separator';

export const group = 'Controls';

export default function SeparatorExample() {
  const mode = useVariants('Vertical', 'Horizontal');
  const horizontal = mode.selected === 'Horizontal';
  return (
    <Example component="Separator" summary="Separate adjacent actions or groups of options." variants={mode}>
      <div className={'flex items-center gap-(--layout-sm)' + (horizontal ? ' w-full max-w-sm flex-col' : '')}>
        Files<Separator orientation={horizontal ? 'horizontal' : 'vertical'} />Review
      </div>
    </Example>
  );
}
