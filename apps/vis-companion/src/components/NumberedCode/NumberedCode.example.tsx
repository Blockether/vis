import { Example } from '@/design/Example';
import { NumberedCode } from './NumberedCode';

export const group = 'Transcript';

export default function NumberedCodeExample() {
  return (
    <Example component="NumberedCode" summary="Code of a file with its line numbers and marks.">
      <div className="w-full min-w-0 border border-edge bg-code">
        <NumberedCode text={'const rows = read();\nreturn rows.length;'} language="ts" start_line={41} marks={[42]} />
      </div>
    </Example>
  );
}
