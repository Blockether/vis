import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { PlusIcon } from '@/components/Icons/Icons';
import { Example, Field } from '@/design/Example';
import { SearchInput, SearchTrigger } from './SearchInput';

export const group = 'Controls';

export default function SearchInputExample() {
  const [query, setQuery] = useState('gateway');
  const [settings, setSettings] = useState('');
  const [open, setOpen] = useState(false);
  const field = { value: query, onClear: () => setQuery(''), onChange: (event: { target: { value: string } }) => setQuery(event.target.value) };
  return (
    <Example component="SearchInput" summary="Add a path, actions or a shortcut. Escape clears the settings query.">
      <Field label="default"><SearchInput {...field} aria-label="Search" placeholder="Search" /></Field>
      <Field label="path and action">
        <SearchInput {...field} aria-label="Search files" placeholder="Search files"
          breadcrumbs={<span className="shrink-0 face-app type-ui">src /</span>}
          actions={<Button variant="ghost" size="icon" aria-label="Add" title="Add" onClick={() => setQuery('new')}><PlusIcon /></Button>} />
      </Field>
      <Field label="settings">
        <div className="settings-view grid min-w-0">
          <SearchInput shortcut="/" aria-label="Search settings" placeholder="Search settings"
            clearLabel="Clear settings search" clearOnEscape value={settings} onChange={event => setSettings(event.target.value)} onClear={() => setSettings('')} />
        </div>
      </Field>
      <Field label="trigger">
        {open
          ? <SearchInput {...field} aria-label="Search sessions" placeholder="Search sessions" onCloseSearch={() => setOpen(false)} />
          : <SearchTrigger label="Open search" onPress={() => setOpen(true)} />}
      </Field>
      <Field label="disabled"><SearchTrigger label="Search unavailable" onPress={null} /></Field>
    </Example>
  );
}
