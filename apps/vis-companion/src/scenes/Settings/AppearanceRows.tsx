import { Item } from '@/components/Item/Item';
import { SaveIndicator } from '@/components/SaveIndicator/SaveIndicator';
import { type SaveStatus } from '@/lib/ui/use-save-status';
import type { ReactNode } from 'react';
import { SettingInfo } from '@/components/SettingInfo/SettingInfo';
import { DeviceIcon, MoonIcon, SunIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { iconSize, pickerFrame } from '@/lib/ui/classes';
import { Select } from '@/components/Select/Select';
import { FontPreview } from './FontPreview';
import { ToggleGroup, ToggleGroupItem } from '@/components/ToggleGroup/ToggleGroup';
import { defaultFamily, families, themeModes, themeSelection } from '@/lib/appearance';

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

export function AppearancePickers({ theme, status, onTheme, header = false }: AppearanceProps & { header?: boolean }) {
  const { family, mode } = themeSelection(theme) ?? { family: defaultFamily, mode: 'Auto' };
  const modes = themeModes(family);
  const saving = status === 'saving';
  const familyPicker = (
    <Select aria-label="Theme" className={`${pickerFrame} type-appearance`}
      options={families.map((item) => ({
        value: item[mode] ?? item.Light,
        label: item.label,
        content: <span className="type-picker-value emphasis-strong">{item.label}</span>,
        menuContent: <span className="type-appearance">{item.label}</span>,
      }))}
      value={theme} disabled={saving} onValueChange={onTheme} />
  );
  if (header) {
    const Icon = { Auto: DeviceIcon, Light: SunIcon, Dark: MoonIcon }[mode];
    const next = modes[(modes.findIndex(item => item.mode === mode) + 1) % modes.length];
    return <>
      {modes.length > 1 && <Button variant="ghost" size="icon" disabled={saving}
        aria-label={`Mode: ${mode}`} title={`Switch to ${next.mode}`} onClick={() => onTheme(next.pref)}>
        <Icon className={iconSize.action} />
      </Button>}
      {familyPicker}
    </>;
  }
  const modePicker = modes.length > 1 && (
    <ToggleGroup variant="picker" type="single" aria-label="Mode" value={mode} disabled={saving}
      onValueChange={(next) => {
        const selected = modes.find((item) => item.mode === next);
        if (selected && selected.mode !== mode) onTheme(selected.pref);
      }}>
      {modes.map(({ mode: item }) => <ToggleGroupItem key={item} value={item}>{item}</ToggleGroupItem>)}
    </ToggleGroup>
  );
  return <>
    <GeneralRow compact label="Theme" status={status}>{familyPicker}</GeneralRow>
    {modePicker && <GeneralRow compact label="Mode">{modePicker}</GeneralRow>}
  </>;
}

export function AppearanceRows(props: AppearanceProps) {
  return (
    <div className="@container/appearance">
      <div className="appearance-choices flex flex-wrap items-center justify-between gap-x-(--layout-xxl) gap-y-(--layout-xs) px-(--layout-gutter) pb-(--layout-sm)">
        <AppearancePickers {...props} />
      </div>
      <FontPreview />
    </div>
  );
}
