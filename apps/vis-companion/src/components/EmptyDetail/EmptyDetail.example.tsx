import { Example } from '@/design/Example';
import { EmptyDetail } from './EmptyDetail';

export const group = 'Transcript';

export default function EmptyDetailExample() {
  return (
    <Example component="EmptyDetail" summary="Tells that a result has nothing to show.">
      <EmptyDetail>No steps</EmptyDetail>
    </Example>
  );
}
