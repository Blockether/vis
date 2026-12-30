import { useLayoutEffect, useRef, useState } from 'react';
import type { ComposerMark } from '@/components/MarkChip/MarkChip';
import { Example, Row } from '@/design/Example';
import { SlashCatalog } from '@/lib/slash-catalog';
import { ComposerEditor } from './ComposerEditor';
import type { ComposerEditorElement } from './composer-box';

export const group = 'Composer';

const picture = 'data:image/svg+xml,' + encodeURIComponent(
  '<svg xmlns="http://www.w3.org/2000/svg" width="320" height="180"><rect width="320" height="180" fill="teal"/></svg>',
);
const staged: ComposerMark[] = [
  { kind: 'image', token: '[IMAGE:aaaaaaaaaaaa]', name: 'header.png', id: 'header', src: picture },
  { kind: 'paste', token: '[Pasted:aaaaaaaaaaaa]', name: 'pasted block', id: 'aaaaaaaaaaaa' },
];
const catalog = [{ name: '/review', doc: 'Review the changes of this branch.' }];
const markdown = 'Fix the **sticky header** first, then run `npm run typecheck`.\n- keep the _spacing_\n- check the phone';

function Draft({ label, text, disabled = false }: { label: string; text: string; disabled?: boolean }) {
  const editor = useRef<ComposerEditorElement>(null);
  const [marks, setMarks] = useState(staged);
  const [note, setNote] = useState('');
  useLayoutEffect(() => {
    if (editor.current) editor.current.value = text;
  }, [text]);
  function remove(token: string) {
    if (editor.current) editor.current.value = editor.current.value.replace(token, '').trim();
    setMarks(marks.filter((mark) => mark.token !== token));
  }
  return (
    <Row label={label}>
      <div className="w-full min-w-0 border border-field-edge bg-input px-(--layout-md) py-(--layout-xs)">
        <ComposerEditor editorRef={editor} marks={marks} slashCompleted disabled={disabled}
          aria-label={`Message, ${label}`} placeholder="Message Vis" className="text-dialog-foreground"
          commands={{
            openPaste: (id) => setNote(`Pasted text ${id} opens in its editor.`),
            editAttachment: () => setNote('The picture has an edit.'),
            removePaste: () => remove('[Pasted:aaaaaaaaaaaa]'), removeAttachment: () => remove('[IMAGE:aaaaaaaaaaaa]'),
          }}
          onEdit={() => setNote('')} />
      </div>
      {note && <p role="status" className="type-ui text-dialog-hint">{note}</p>}
    </Row>
  );
}

export default function ComposerEditorExample() {
  return (
    <SlashCatalog value={catalog}>
      <Example component="ComposerEditor" summary="The message field. Markdown shows its look while you type.">
        <Draft label="empty" text="" />
        <Draft label="markdown" text={markdown} />
        <Draft label="chips" text="/review Compare [IMAGE:aaaaaaaaaaaa] with [Pasted:aaaaaaaaaaaa] and tell me what changed." />
        <Draft label="disabled" text="This message is on its way." disabled />
      </Example>
    </SlashCatalog>
  );
}
