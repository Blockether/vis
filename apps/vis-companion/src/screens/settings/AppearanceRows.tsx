import { SaveIndicator } from '@/components/ui/save-status';
import { type SaveStatus } from '@/components/ui/use-save-status';
import type { ReactNode } from 'react';
import { SettingInfo } from '@/components/ui/setting-info';
import { Select } from '@/components/ui/select';
import { FONT_PAIRS } from '@/lib/fonts';
import { FontPreview } from './FontPreview';
import { ToggleGroup, ToggleGroupItem } from '@/components/ui/toggle-group';
import { activeFont, type Appearance, type appearanceMatches } from '../../lib/appearance';
import { AUTO_THEME_PREF, THEMES } from '../../lib/themes.generated';

const palettes = [
  { value: AUTO_THEME_PREF, label: 'Auto' },
  ...THEMES.map(({ id, label }) => ({ value: id, label })),
].map(({ value, label }) => ({
  value,
  label,
  content: <span className="type-appearance">{label}</span>,
}));

const fonts = FONT_PAIRS.map(({ value, label, spacing }) => {
  const name = <span data-font={value} className="truncate face-app type-appearance">{label}</span>;
  return {
    value,
    label,
    content: name,
    menuContent: (
      <span className="flex items-baseline justify-between gap-(--layout-gap)">
        {name}
        <span className="shrink-0 type-caption italic opacity-80">({spacing})</span>
      </span>
    ),
  };
});

const picker = 'type-appearance max-w-[65%] justify-end border-0 bg-transparent pr-0 focus-visible:underline focus-visible:ring-0';

export function GeneralRow({ label, hint, status, children }: { status?: SaveStatus; label: string; hint?: string; children: ReactNode }) {
  return (
    <div className="flex min-h-(--layout-row) items-center justify-between gap-(--layout-gap) px-(--layout-gutter)">
      <div className="flex min-w-0 items-center">
        <span className="type-appearance emphasis-label">{label}</span>
        <SaveIndicator status={status} label={label} />
        <SettingInfo label={label} hint={hint} />
      </div>
      {children}
    </div>
  );
}

export function AppearanceRows({ show, theme, value, status, onTheme, onChange }: {
  show: ReturnType<typeof appearanceMatches>;
  theme: string;
  value: Appearance;
  status: Record<'theme' | 'font' | 'style', SaveStatus>;
  onTheme: (theme: string) => void;
  onChange: (next: Appearance) => void;
}) {
  const font = activeFont(value);
  const saving = status.style === 'saving' || status.font === 'saving';
  return (
    <div className="settings-expanded bg-panel pb-(--layout-sm)">
      {show.style && (
        <GeneralRow label="Style" status={status.style}>
          <ToggleGroup type="single" aria-label="Style" value={value.style} disabled={saving}
            onValueChange={(style) => {
              if ((style === 'classic' || style === 'modern') && style !== value.style) onChange({ ...value, style });
            }}>
            <ToggleGroupItem value="classic">Classic</ToggleGroupItem>
            <ToggleGroupItem value="modern">Modern</ToggleGroupItem>
          </ToggleGroup>
        </GeneralRow>
      )}
      <FontPreview font={font} />
      {show.theme && (
        <GeneralRow label="Theme" status={status.theme}>
          <Select aria-label="Theme" className={`w-44 ${picker}`} options={palettes} value={theme}
            disabled={status.theme === 'saving'} onValueChange={onTheme} />
        </GeneralRow>
      )}
      {show.font && (
        <GeneralRow label="Fonts" status={status.font}>
          <Select aria-label="Fonts" className={`w-44 ${picker}`} options={fonts} value={font}
            disabled={saving} onValueChange={(next) => onChange(value.style === 'modern'
              ? { ...value, modernFont: next }
              : { ...value, font: next })} />
        </GeneralRow>
      )}
    </div>
  );
}
