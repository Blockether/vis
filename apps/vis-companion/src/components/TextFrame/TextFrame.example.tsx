import { Example } from '@/design/Example';
import log from '@/test-data/example.txt?url';
import { TextFrame } from './TextFrame';

export const group = 'Files and media';

export default function TextFrameExample() {
  return (
    <Example component="TextFrame" summary="Reads a text file and shows it.">
      <div className="flex h-48 w-full min-w-0 flex-col overflow-hidden border border-edge"><TextFrame fill url={log} mime="text/plain" name="run.log" /></div>
    </Example>
  );
}
