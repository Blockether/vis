import { Example } from '@/design/Example';
import { ViewHeading } from './ViewHeading';

export const group = 'Transcript';

export default function ViewHeadingExample() {
  return (
    <Example component="ViewHeading" summary="A heading in a view, on three levels.">
      <div className="grid min-w-0 gap-(--layout-sm)">
        <ViewHeading level={1}>First level</ViewHeading>
        <ViewHeading level={2}>Second level</ViewHeading>
        <ViewHeading>Third level</ViewHeading>
      </div>
    </Example>
  );
}
