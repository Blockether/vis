import { Example } from '@/design/Example';
import { Kbd } from './Kbd';

export const group = 'Text';

const hint = 'type-ui text-dialog-hint';

export default function KbdExample() {
  return (
    <Example component="Kbd" summary="The visible key of a shortcut.">
      {['ArrowUp', 'Enter', 'Escape', 'q'].map((key) => <Kbd key={key} keyName={key} />)}
      <Kbd keyName="Enter" lit />
      <Kbd keyName="Enter" size="text" className="type-body" />
      <span className={hint}>Pointer only: <Kbd keyName="k" pointerOnly /></span>
    </Example>
  );
}
