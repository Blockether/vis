import { Example } from '@/design/Example';
import { TextFrame } from './TextFrame';

export const group = 'Files and media';

const lines = Array.from({ length: 20 }, (_, at) => `Line ${at + 1}: read one file`);
const log = `data:text/plain,${encodeURIComponent(lines.join('\n'))}`;

export default function TextFrameExample() {
  return (
    <Example component="TextFrame" summary="Reads a text file and shows it.">
      <div className="flex h-48 w-full min-w-0 flex-col overflow-hidden border border-edge"><TextFrame fill url={log} mime="text/plain" name="run.log" /></div>
    </Example>
  );
}
