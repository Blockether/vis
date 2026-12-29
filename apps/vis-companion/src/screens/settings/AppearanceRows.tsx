import { SaveIndicator } from '@/components/ui/save-status';
import { type SaveStatus } from '@/components/ui/use-save-status';
import type { ReactNode } from 'react';
import { SettingInfo } from '@/components/ui/setting-info';
import { Select } from '@/components/ui/select';
import { FontPreview } from './FontPreview';
import { ToggleGroup, ToggleGroupItem } from '@/components/ui/toggle-group';
import type { Appearance, appearanceMatches } from '../../lib/appearance';
import { AUTO_THEME_PREF, THEMES } from '../../lib/themes.generated';

const palettes = [
  { value: AUTO_THEME_PREF, label: 'Auto' },
  ...THEMES.map(({ id, label }) => ({ value: id, label })),
].map(({ value, label }) => ({
  value,
  label,
  content: <span className="type-appearance">{label}</span>,
}));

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
  status: Record<'theme' | 'style', SaveStatus>;
  onTheme: (theme: string) => void;
  onChange: (next: Appearance) => void;
}) {
  const saving = status.style === 'saving';
  return (
    <div>
      <div className="flex flex-col gap-(--layout-sm) p-(--layout-gutter) @md:flex-row @md:items-center @md:justify-between">
        {show.style && (
          <div className="flex items-center justify-between gap-(--layout-gutter)">
            <span className="flex items-center type-appearance emphasis-label">
              Style
              <span className="w-(--layout-xl)"><SaveIndicator status={status.style} label="Style" /></span>
            </span>
            <ToggleGroup type="single" aria-label="Style" value={value.style} disabled={saving}
              onValueChange={(style) => {
                if ((style === 'classic' || style === 'modern') && style !== value.style) onChange({ style });
              }}>
              <ToggleGroupItem value="classic">Classic</ToggleGroupItem>
              <ToggleGroupItem value="modern">Modern</ToggleGroupItem>
            </ToggleGroup>
          </div>
        )}
        {show.theme && (
          <div className="flex items-center justify-between gap-(--layout-gutter)">
            <span className="flex items-center type-appearance emphasis-label">
              Theme
              <span className="w-(--layout-xl)"><SaveIndicator status={status.theme} label="Theme" /></span>
            </span>
            <Select aria-label="Theme" className="type-appearance w-36 ring-1 ring-inset ring-field-edge" options={palettes} value={theme}
              disabled={status.theme === 'saving'} onValueChange={onTheme} />
          </div>
        )}
      </div>
      <FontPreview />
    </div>
  );
}
