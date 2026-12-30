import { Example, Row } from '@/design/Example';
import { Skeleton } from './Skeleton';

export const group = 'Feedback';

export default function SkeletonExample() {
  return (
    <Example component="Skeleton" summary="The place of content that loads.">
      <Row label="text"><div className="w-full"><Skeleton variant="text" lines={3} /></div></Row>
      <Row label="block"><div className="w-full"><Skeleton variant="block" lines={1} /></div></Row>
    </Example>
  );
}
