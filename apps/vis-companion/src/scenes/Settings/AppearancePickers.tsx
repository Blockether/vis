import { DeviceIcon, MoonIcon, PaletteIcon, SunIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { iconSize, pickerFrame } from '@/lib/ui/classes';
import { Select } from '@/components/Select/Select';
import { defaultFamily, families, themeModes, themeSelection } from '@/lib/appearance';

type ThemeProps = { theme: string; onTheme: (theme: string) => void };

export function ThemePicker({ theme, onTheme, saving, iconOnly = false }: ThemeProps & { saving: boolean; iconOnly?: boolean }) {
  const mode = themeSelection(theme)?.mode ?? 'Auto';
  return (
    <Select aria-label="Theme" asChild={iconOnly}
      className={iconOnly ? 'size-(--layout-control-height) min-w-0 justify-center p-0 text-dialog-hint after:inset-auto after:left-1/2 after:top-1/2' : `${pickerFrame} type-appearance`}
      options={families.map((item) => ({
        value: item[mode] ?? item.Light,
        label: item.label,
        content: <span className="type-picker-value emphasis-strong">{item.label}</span>,
        menuContent: <span className="type-appearance">{item.label}</span>,
      }))}
      value={theme} disabled={saving} onValueChange={onTheme}>
      {iconOnly && <Button nativeClick variant="ghost" size="icon"><PaletteIcon className={iconSize.action} /></Button>}
    </Select>
  );
}

const modeIcons = { Auto: DeviceIcon, Light: SunIcon, Dark: MoonIcon };

export function AppearancePickers({ theme, onTheme, prerendered }: ThemeProps & { prerendered: boolean }) {
  const { family, mode } = themeSelection(theme) ?? { family: defaultFamily, mode: 'Auto' };
  const modes = themeModes(family);
  const Icon = modeIcons[mode];
  const next = modes[(modes.findIndex(item => item.mode === mode) + 1) % modes.length];
  return <>
    {modes.length > 1 && <Button variant="ghost" size="icon"
      aria-label={`Mode: ${mode}`} title={`Switch to ${next.mode}`} onClick={() => onTheme(next.pref)}>
      {prerendered ? Object.entries(modeIcons).map(([name, Glyph]) =>
        <span key={name} data-initial-icon={name}><Glyph className={iconSize.action} /></span>,
      ) : <Icon className={iconSize.action} />}
    </Button>}
    <ThemePicker theme={theme} onTheme={onTheme} saving={false} iconOnly />
  </>;
}
