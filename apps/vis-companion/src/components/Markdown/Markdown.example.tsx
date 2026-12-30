import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import { InlineMarkdown, LocalAttachmentPreview, Markdown } from './Markdown';

export const group = 'Text';

const ATTACHMENT = '3f2a9c14-7b60-4d1e-8c55-90ab12cd34ef';
const answer = `## Why the list was slow

The list read the turns of **each session** on its own. Now \`listSessions\` reads them in *one* query.

1. Open the list with 200 sessions.
2. Compare the times:

| Sessions | Before | After |
| --- | --- | --- |
| 20 | 140 ms | 12 ms |
| 200 | 1.4 s | 31 ms |

> The first request after a restart is still slower.

\`\`\`ts
const rows = await listSessions({ limit: 200 });
\`\`\`

The full numbers are in [the report](attachment:${ATTACHMENT}). See also [the guide](https://example.com/guide).`;

const compact = 'Changed files:\n\n- `list.ts` reads all rows\n- `list.test.ts` opens **200** sessions';
const authored = 'two lines that a person typed\n  the second line keeps its indent\nand **bold** words';
const unfinished = 'The parts work together like this:\n\n```mermaid\nflowchart LR\n  App --> Gate';

export default function MarkdownExample() {
  const [opened, setOpened] = useState(false);
  return (
    <Example component="Markdown" summary="The text of a message: headings, lists, tables, code, diagrams and links.">
      <Row label="answer">
        <div className="w-full min-w-0 type-answer text-white">
          <Markdown onOpenAttachment={() => setOpened(true)}>{answer}</Markdown>
          <p role="status" className="pt-(--layout-sm) type-ui text-dialog-hint">{opened ? 'Opened: the report' : 'Press the report.'}</p>
        </div>
      </Row>
      <Row label="compact"><div className="w-full min-w-0 type-trace-caption text-white"><Markdown compact>{compact}</Markdown></div></Row>
      <Row label="typed by a person"><div className="w-full min-w-0 type-answer text-white"><Markdown authored>{authored}</Markdown></div></Row>
      <Row label="diagram arrives"><div className="w-full min-w-0 type-answer text-white"><Markdown streaming>{unfinished}</Markdown></div></Row>
      <Row label="one line"><p className="min-w-0 type-ui text-white"><InlineMarkdown>{'Moved `turns` into **its own** table, ~~not~~ with an index'}</InlineMarkdown></p></Row>
      <Row label="shared file">
        <div className="w-full min-w-0 type-answer text-white">
          <LocalAttachmentPreview><Markdown>{'Links of a shared file are text: [the guide](https://example.com/guide).'}</Markdown></LocalAttachmentPreview>
        </div>
      </Row>
    </Example>
  );
}
