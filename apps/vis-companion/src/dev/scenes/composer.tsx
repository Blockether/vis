import { useEffect, useRef } from 'react';
import { UserMessage } from '@/scenes/ChatContent/ChatContent';
import { ComposerEditor } from '@/components/ComposerEditor/ComposerEditor';
import type { ComposerEditorElement } from '@/components/ComposerEditor/composer-box';
import type { ComposerMark } from '@/components/MarkChip/MarkChip';

const noop = () => {};
const marks: ComposerMark[] = [
  { token: '[IMAGE #1]', name: 'screen.png', kind: 'image', id: 'a', src: 'data:image/gif;base64,R0lGODlhAQABAAAAACw=' },
  { token: '[Pasted #1]', name: 'pasted block 1', kind: 'paste', id: 1 },
];
const drafts: Record<string, string> = {
  empty: '',
  prose: 'Zobacz proszę jeszcze raz ten nieprawdopodobnie rozbudowany fragment, w którym `apps/vis-companion/src/components/ComposerEditor.tsx` łączy justowanie, Markdown i linki w jednym miejscu.',
  markdown: [
    '# Plan na dzisiaj',
    'Najpierw **popraw pole wpisywania**, potem _sprawdź_ `npm run typecheck` i ~~stary dialog~~ usuń na dobre.',
    '- pierwszy punkt jest na tyle długi, że zawija się do następnej linii na telefonie',
    '1. drugi punkt',
    '> cytat z wiadomości, na którą odpowiadam',
    '```ts',
    'const wartosc = policz(pierwszy, drugi, trzeci, czwarty);',
    '```',
  ].join('\n'),
  chips: 'Tutaj jest obrazek [IMAGE #1], wklejka [Pasted #1] oraz link https://github.com/Blockether/vis i **ważna** reszta zdania, która zawija się dalej.',
};

/** A draft in the message box above the message that it becomes. */
export function ComposerScene({ state, ready }: { state: string; ready: () => void }) {
  const editor = useRef<ComposerEditorElement>(null);
  const text = drafts[state] ?? '';
  useEffect(() => {
    if (editor.current) editor.current.value = text;
    requestAnimationFrame(() => requestAnimationFrame(ready));
  }, [text, ready]);
  return (
    <main className="mx-auto flex max-w-lg flex-col gap-(--layout-xxl) p-(--layout-md)">
      <div className="border border-edge bg-input px-(--layout-control) py-(--layout-compact)">
        <ComposerEditor editorRef={editor} marks={marks} disabled={false} placeholder="Message Vis" aria-label="Message Vis"
          commands={{ openPaste: noop, removePaste: noop, editAttachment: noop, removeAttachment: noop }}
          className="block min-h-7 w-full cursor-text overflow-y-auto whitespace-pre-wrap break-words border-0 bg-transparent py-(--layout-compact) type-composer text-dialog-foreground outline-none"
          onEdit={noop} onCaret={noop} onKeyDown={noop} onPaste={noop} onCopy={noop} onFocus={noop} />
      </div>
      <UserMessage>{text}</UserMessage>
    </main>
  );
}
