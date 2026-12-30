import { useLayoutEffect, useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Switch } from '@/components/Switch/Switch';
import { Input } from '@/components/Input/Input';
import { Select } from '@/components/Select/Select';
import { SearchInput, SearchTrigger } from '@/components/SearchInput/SearchInput';
import { paintThemePref } from '@/lib/theme';
import { AppearanceRows } from '@/scenes/Settings/AppearanceRows';
import { ComposerScene } from './composer';

const noop = () => {};

/** Keep the same controls on screen while the theme and type scale change. */
export function TypographyScene({ state, ready }: { state: string; ready: () => void }) {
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
      <ComposerScene state="prose" ready={ready} />
      {state === 'embedded' && <>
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
      </>}
    </main>
  );
}
