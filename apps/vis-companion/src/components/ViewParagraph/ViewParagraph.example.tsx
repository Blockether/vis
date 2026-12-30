import { Example } from '@/design/Example';
import { ViewParagraph } from './ViewParagraph';

export const group = 'Transcript';

export default function ViewParagraphExample() {
  return (
    <Example component="ViewParagraph" summary="A paragraph in a view.">
      <ViewParagraph>One query now reads all rows, so the list opens at once. The order of the rows stays the same as before.</ViewParagraph>
    </Example>
  );
}
