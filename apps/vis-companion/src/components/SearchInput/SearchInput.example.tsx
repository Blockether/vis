import { useState } from 'react';
import { Button } from '@/components/Button';
import { Checkbox } from '@/components/Checkbox';
import { PlusIcon } from '@/components/Icons';
import { Example, Preview } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { SearchInput, SearchTrigger } from './SearchInput';

export const group = 'Controls';

function Trigger() {
  const [open, setOpen] = useState(false);
  const [disabled, setDisabled] = useState(false);
  const [icon, setIcon] = useState(false);
  const [query, setQuery] = useState('');
  return (
    <Preview controls={<>
      <Checkbox checked={icon} onCheckedChange={setIcon} disabled={open}>Icon only</Checkbox>
      <Checkbox checked={disabled} onCheckedChange={value => { setOpen(false); setDisabled(value); }}>Disabled</Checkbox>
    </>}>
      {open
        ? <SearchInput className="flex-1" value={query} aria-label="Search sessions" placeholder="Search sessions"
            onChange={event => setQuery(event.target.value)} onClear={() => setQuery('')} onCloseSearch={() => setOpen(false)} />
        : <SearchTrigger label="Open search" iconOnly={icon} onPress={disabled ? null : () => setOpen(true)} />}
    </Preview>
  );
}

export default function SearchInputExample() {
  const mode = useVariants('Search', 'Files', 'Settings', 'Trigger');
  const [query, setQuery] = useState('gateway');
  const [settings, setSettings] = useState('');
  const files = mode.selected === 'Files';
  const label = files ? 'Search files' : 'Search';
  return (
    <Example component="SearchInput" summary="Add a path, actions or a shortcut. Escape clears the settings query." variants={mode}>
      {mode.selected === 'Trigger' ? <Trigger /> : mode.selected === 'Settings' ? (
        <div className="settings-view grid w-full min-w-0 max-w-sm">
          <SearchInput shortcut="/" aria-label="Search settings" placeholder="Search settings"
            clearLabel="Clear settings search" clearOnEscape value={settings} onChange={event => setSettings(event.target.value)} onClear={() => setSettings('')} />
        </div>
      ) : (
        <div className="grid w-full min-w-0 max-w-sm">
          <SearchInput value={query} onClear={() => setQuery('')} onChange={event => setQuery(event.target.value)}
            aria-label={label} placeholder={label} breadcrumbs={files && <span className="shrink-0">src /</span>}
            actions={files && <Button variant="plain" size="icon" aria-label="Add" title="Add" onClick={() => setQuery('new')}><PlusIcon /></Button>} />
        </div>
      )}
    </Example>
  );
}
