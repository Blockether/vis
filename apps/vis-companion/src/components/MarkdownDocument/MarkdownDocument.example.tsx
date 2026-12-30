import { Example } from '@/design/Example';
import { MarkdownDocument } from './MarkdownDocument';

export const group = 'Files and media';

const guide = `# Pair a device

Open the app on the phone and read the code from the computer.

## Steps

1. Start the gateway.
2. Open **Settings** and choose *Pair a device*.
3. Point the camera at the code.

> The code works for ten minutes.

\`\`\`sh
vis-agent gateway status
\`\`\`

| Device | State |
| --- | --- |
| Phone | paired |
| Tablet | waiting |
`;

export default function MarkdownDocumentExample() {
  return (
    <Example component="MarkdownDocument" summary="A whole Markdown file, read as a document.">
      <div className="h-96 w-full min-w-0 overflow-y-auto border border-edge">
        <MarkdownDocument>{guide}</MarkdownDocument>
      </div>
    </Example>
  );
}
