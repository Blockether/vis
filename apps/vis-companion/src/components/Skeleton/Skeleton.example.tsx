import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { Skeleton } from './Skeleton';

export const group = 'Feedback';

export default function SkeletonExample() {
  const mode = useVariants('Text', 'Block');
  return (
    <Example component="Skeleton" summary="Reserve space for a paragraph or a block while it loads." variants={mode}>
      <div className="w-full max-w-sm">
        <Skeleton variant={mode.selected === 'Text' ? 'text' : 'block'} lines={mode.selected === 'Text' ? 3 : 1} />
      </div>
    </Example>
  );
}
