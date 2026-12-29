import { SaveIndicator } from '@/components/ui/save-status';
import { type SaveStatus } from '@/components/ui/use-save-status';
import type { ReactNode } from 'react';
import { SettingInfo } from '@/components/ui/setting-info';
import { Select } from '@/components/ui/select';
import { FontPreview } from './FontPreview';
import { ToggleGroup, ToggleGroupItem } from '@/components/ui/toggle-group';
import { defaultFamily, families, modes, themeSelection } from '../../lib/appearance';

export function GeneralRow({ label, hint, status, children, compact }: { compact?: boolean; status?: SaveStatus; label: string; hint?: string; children: ReactNode }) {
  return (
    <div className={`flex items-center gap-(--layout-sm) ${compact ? 'appearance-choice' : 'min-h-(--layout-row) justify-between px-(--layout-gutter)'}`}>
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
  const { family, mode, variant } = themeSelection(theme) ?? { family: defaultFamily, mode: 'Auto', variant: defaultFamily };
  const saving = status === 'saving';
  return (
    <div>
      <div className="appearance-choices flex flex-wrap items-center justify-between gap-x-(--layout-xxl) gap-y-(--layout-xs) px-(--layout-gutter) pb-(--layout-sm)">
        <GeneralRow compact label="Theme" status={status}>
          <Select aria-label="Theme" className="picker-height type-appearance min-w-32 ring-1 ring-inset ring-field-edge"
            options={families.map((item) => ({
              value: (item === family ? variant : item)[mode],
              label: item.label,
              content: <span className="type-picker-value emphasis-strong">{item.label}</span>,
              menuContent: <span className="type-appearance">{item.label}</span>,
            }))}
            value={theme} disabled={saving} onValueChange={onTheme} />
        </GeneralRow>
        <GeneralRow compact label="Mode">
          <ToggleGroup variant="picker" type="single" aria-label="Mode" value={mode} disabled={saving}
            onValueChange={(next) => {
              const selected = modes.find((item) => item === next);
              if (selected && selected !== mode) onTheme(variant[selected]);
            }}>
            {modes.map((item) => <ToggleGroupItem key={item} value={item}>{item}</ToggleGroupItem>)}
          </ToggleGroup>
        </GeneralRow>
        {family.variants && mode !== 'Light' && (
          <GeneralRow compact label="Dark variant">
            <ToggleGroup variant="picker" type="single" aria-label="Dark variant" value={variant.label} disabled={saving}
              onValueChange={(next) => {
                const selected = family.variants?.find((item) => item.label === next);
                if (selected && selected !== variant) onTheme(selected[mode]);
              }}>
              {family.variants.map(({ label }) => <ToggleGroupItem key={label} value={label}>{label}</ToggleGroupItem>)}
            </ToggleGroup>
          </GeneralRow>
        )}
      </div>
      <FontPreview />
    </div>
  );
}
