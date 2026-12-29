import { SaveIndicator } from '@/components/ui/save-status';
import { type SaveStatus } from '@/components/ui/use-save-status';
import type { ReactNode } from 'react';
import { SettingInfo } from '@/components/ui/setting-info';
import { Select } from '@/components/ui/select';
import { FontPreview } from './FontPreview';
import { MODERN_THEME_PREF } from '../../lib/appearance';
import { AUTO_THEME_PREF, THEMES } from '../../lib/themes.generated';

const palettes = [
  { value: AUTO_THEME_PREF, label: 'Auto' },
  { value: MODERN_THEME_PREF, label: 'Modern' },
  ...THEMES.map(({ id, label }) => ({ value: id, label })),
].map(({ value, label }) => ({
  value,
  label,
  content: <span className="type-appearance emphasis-strong">{label}</span>,
  menuContent: <span className="type-appearance">{label}</span>,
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

export function AppearanceRows({ theme, status, onTheme }: {
  theme: string;
  status: SaveStatus;
  onTheme: (theme: string) => void;
}) {
  return (
    <div>
      <div className="pb-(--layout-sm)">
        <GeneralRow label="Theme" status={status}>
          <Select aria-label="Theme" className="type-appearance w-44 max-w-[65%] ring-1 ring-inset ring-field-edge"
            options={palettes} value={theme} disabled={status === 'saving'} onValueChange={onTheme} />
        </GeneralRow>
      </div>
      <FontPreview />
    </div>
  );
}
