import { Example } from '@/design/Example';
import { NavigatorSkeleton } from './NavigatorSkeleton';

export const group = 'Sessions';

export default function NavigatorSkeletonExample() {
  return (
    <Example component="NavigatorSkeleton" summary="The session list while it loads. The rows have the height of real rows.">
      <div className="@container w-full min-w-0 max-w-md border border-edge bg-panel"><NavigatorSkeleton /></div>
    </Example>
  );
}
