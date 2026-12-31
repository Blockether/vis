import { Item } from '@/components/Item/Item';
import { SaveIndicator } from '@/components/SaveIndicator/SaveIndicator';
import { type SaveStatus } from '@/lib/ui/use-save-status';
import type { ReactNode } from 'react';
import { SettingInfo } from '@/components/SettingInfo/SettingInfo';
import { ThemePicker } from './AppearancePickers';
import { FontPreview } from './FontPreview';
import { ToggleGroup, ToggleGroupItem } from '@/components/ToggleGroup/ToggleGroup';
import { defaultFamily, themeModes, themeSelection } from '@/lib/appearance';

export function GeneralRow({ label, hint, status, children, compact }: { compact?: boolean; status?: SaveStatus; label: string; hint?: string; children: ReactNode }) {
  return (
    <Item inset={compact ? undefined : 'regular'} as="div" trailing={children} className={`flex items-center gap-(--layout-sm) ${compact ? 'appearance-choice' : 'min-h-(--layout-row) justify-between'}`}>
      <div className="flex min-w-0 items-center">
        <span className="type-appearance emphasis-label">{label}</span>
        <SaveIndicator status={status} label={label} />
        <SettingInfo label={label} hint={hint} />
      </div>
    </Item>
  );
}

type AppearanceProps = {
  theme: string;
  status: SaveStatus;
  onTheme: (theme: string) => void;
};

export function AppearanceRows({ theme, status, onTheme }: AppearanceProps) {
  const { family, mode } = themeSelection(theme) ?? { family: defaultFamily, mode: 'Auto' };
  const modes = themeModes(family);
  const saving = status === 'saving';
  const modePicker = modes.length > 1 && (
    <ToggleGroup variant="picker" type="single" aria-label="Mode" value={mode} disabled={saving}
      onValueChange={(next) => {
        const selected = modes.find((item) => item.mode === next);
        if (selected && selected.mode !== mode) onTheme(selected.pref);
      }}>
      {modes.map(({ mode: item }) => <ToggleGroupItem key={item} value={item}>{item}</ToggleGroupItem>)}
    </ToggleGroup>
  );
  return (
    <div className="@container/appearance">
      <div className="appearance-choices flex flex-wrap items-center justify-between gap-x-(--layout-xxl) gap-y-(--layout-xs) px-(--layout-gutter) pb-(--layout-sm)">
        <GeneralRow compact label="Theme" status={status}>
          <ThemePicker theme={theme} onTheme={onTheme} saving={saving} />
        </GeneralRow>
        {modePicker && <GeneralRow compact label="Mode">{modePicker}</GeneralRow>}
      </div>
      <FontPreview />
    </div>
  );
}
