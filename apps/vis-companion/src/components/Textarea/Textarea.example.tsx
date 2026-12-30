import { Example } from '@/design/Example';
import { Textarea } from './Textarea';

export const group = 'Controls';

export default function TextareaExample() {
  return (
    <Example component="Textarea" summary="Grows as you type.">
      <div className="w-full max-w-sm">
        <Textarea aria-label="Note" autoGrow placeholder="Write a note" />
      </div>
    </Example>
  );
}
