import { useLayoutEffect, useState } from 'react';
import { Input } from '../components/ui/input';
import { Select } from '../components/ui/select';
import { SearchInput, SearchTrigger } from '../components/ui/search-input';
import { paintThemePref } from '../lib/theme';
import { AppearanceRows } from '../screens/settings/AppearanceRows';
import { ComposerScene } from './composer';

const noop = () => {};

/** Keep the same controls on screen while the theme and type scale change. */
export function TypographyScene({ state, ready }: { state: string; ready: () => void }) {
  const [theme, setTheme] = useState(document.documentElement.dataset.theme ?? 'auto');
  useLayoutEffect(() => { paintThemePref(theme); }, [theme]);
  return (
    <main className="mx-auto max-w-3xl bg-ink text-dialog-foreground">
      <div className="settings-view">
        <SearchInput value="Theme" onClear={noop} readOnly aria-label="Settings" />
        <AppearanceRows theme={theme} status="idle" onTheme={setTheme} />
      </div>
      <SearchTrigger label="Search" onPress={noop} />
      <SearchInput value="Sessions" onClear={noop} readOnly aria-label="Sessions" />
      <ComposerScene state="prose" ready={ready} />
      {state === 'embedded' && <>
        <Input aria-label="Address" value="localhost" readOnly />
        <div className="transcript-column">
          <SearchInput value="Table" onClear={noop} readOnly aria-label="Table" />
          <Select aria-label="Column" options={[{ value: 'time', label: 'Time' }]} value="time" onValueChange={noop} />
        </div>
      </>}
    </main>
  );
}
