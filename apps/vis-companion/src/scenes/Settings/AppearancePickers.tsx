import { DeviceIcon, MoonIcon, SunIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { iconSize, pickerFrame } from '@/lib/ui/classes';
import { Select } from '@/components/Select/Select';
import { defaultFamily, families, themeModes, themeSelection } from '@/lib/appearance';

type ThemeProps = { theme: string; onTheme: (theme: string) => void };

export function ThemePicker({ theme, onTheme, saving }: ThemeProps & { saving: boolean }) {
  const mode = themeSelection(theme)?.mode ?? 'Auto';
  return (
    <Select aria-label="Theme" className={`${pickerFrame} type-appearance`}
      options={families.map((item) => ({
        value: item[mode] ?? item.Light,
        label: item.label,
        content: <span className="type-picker-value emphasis-strong">{item.label}</span>,
        menuContent: <span className="type-appearance">{item.label}</span>,
      }))}
      value={theme} disabled={saving} onValueChange={onTheme} />
  );
}

export function AppearancePickers({ theme, onTheme }: ThemeProps) {
  const { family, mode } = themeSelection(theme) ?? { family: defaultFamily, mode: 'Auto' };
  const modes = themeModes(family);
  const Icon = { Auto: DeviceIcon, Light: SunIcon, Dark: MoonIcon }[mode];
  const next = modes[(modes.findIndex(item => item.mode === mode) + 1) % modes.length];
  return <>
    {modes.length > 1 && <Button variant="ghost" size="icon"
      aria-label={`Mode: ${mode}`} title={`Switch to ${next.mode}`} onClick={() => onTheme(next.pref)}>
      <Icon className={iconSize.action} />
    </Button>}
    <ThemePicker theme={theme} onTheme={onTheme} saving={false} />
  </>;
}
