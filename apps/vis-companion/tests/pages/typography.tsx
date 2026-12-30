import { useEffect, useLayoutEffect, useRef, useState } from 'react';
import { UserMessage } from '@/scenes/ChatContent/ChatContent';
import { ComposerEditor } from '@/components/ComposerEditor/ComposerEditor';
import type { ComposerEditorElement } from '@/components/ComposerEditor/composer-box';
import { Button } from '@/components/Button/Button';
import { Switch } from '@/components/Switch/Switch';
import { Input } from '@/components/Input/Input';
import { Select } from '@/components/Select/Select';
import { SearchInput, SearchTrigger } from '@/components/SearchInput/SearchInput';
import { paintThemePref } from '@/lib/theme';
import { AppearanceRows } from '@/scenes/Settings/AppearanceRows';

const noop = () => {};
const draft = 'Zobacz proszę jeszcze raz ten nieprawdopodobnie rozbudowany fragment, w którym `apps/vis-companion/src/components/ComposerEditor.tsx` łączy justowanie, Markdown i linki w jednym miejscu.';

/** A draft in the message box above the message that it becomes. */
function Draft({ ready }: { ready: () => void }) {
  const editor = useRef<ComposerEditorElement>(null);
  useEffect(() => {
    if (editor.current) editor.current.value = draft;
    requestAnimationFrame(() => requestAnimationFrame(ready));
  }, [ready]);
  return (
    <main className="mx-auto flex max-w-lg flex-col gap-(--layout-xxl) p-(--layout-md)">
      <div className="border border-edge bg-input px-(--layout-control) py-(--layout-compact)">
        <ComposerEditor editorRef={editor} marks={[]} disabled={false} placeholder="Message Vis" aria-label="Message Vis"
          commands={{ openPaste: noop, removePaste: noop, editAttachment: noop, removeAttachment: noop }}
          className="block min-h-7 w-full cursor-text overflow-y-auto whitespace-pre-wrap break-words border-0 bg-transparent py-(--layout-compact) type-composer text-dialog-foreground outline-none"
          onEdit={noop} onCaret={noop} onKeyDown={noop} onPaste={noop} onCopy={noop} onFocus={noop} />
      </div>
      <UserMessage>{draft}</UserMessage>
    </main>
  );
}

/** Keep the same controls on screen while the theme and type scale change. */
export function TypographyPage({ ready }: { ready: () => void }) {
  const [query, setQuery] = useState('Theme');
  const [theme, setTheme] = useState(document.documentElement.dataset.theme ?? 'auto');
  useLayoutEffect(() => { paintThemePref(theme); }, [theme]);
  return (
    <main className="mx-auto max-w-3xl bg-ink text-dialog-foreground">
      <div className="settings-view">
        <SearchInput shortcut="/" aria-label="Search settings" placeholder="Search settings"
          clearLabel="Clear settings search" clearOnEscape value={query} onChange={event => setQuery(event.target.value)} onClear={() => setQuery('')} />
        <AppearanceRows theme={theme} status="idle" onTheme={setTheme} />
      </div>
      <SearchTrigger label="Search" onPress={noop} />
      <SearchInput value="Sessions" onClear={noop} readOnly aria-label="Sessions" />
      <Draft ready={ready} />
      <div className="flex items-center gap-(--layout-gap) px-(--layout-gutter)">
        <Button>Connect</Button>
        <Button variant="cancel" size="sm">Cancel</Button>
        <Button variant="outline" size="inline">Edit</Button>
        <Switch label="Updates" checked />
      </div>
      <Input aria-label="Address" value="localhost" readOnly />
      <div className="transcript-column">
        <SearchInput value="Table" onClear={noop} readOnly aria-label="Table" />
        <Select aria-label="Column" options={[{ value: 'time', label: 'Time' }]} value="time" onValueChange={noop} />
      </div>
    </main>
  );
}
