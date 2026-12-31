import { Example, Row } from '@/design/Example';
import { Separator } from './Separator';

export const group = 'Controls';

export default function SeparatorExample() {
  return (
    <Example component="Separator" summary="Separate adjacent actions or groups of options.">
      <Row label="vertical"><span className="inline-flex items-center gap-(--layout-sm)">Files<Separator />Review</span></Row>
      <Row label="horizontal"><Separator orientation="horizontal" /></Row>
    </Example>
  );
}
