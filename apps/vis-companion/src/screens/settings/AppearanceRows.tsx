import { SaveIndicator } from '@/components/ui/save-status';
import { type SaveStatus } from '@/components/ui/use-save-status';
import { useState, type ReactNode } from 'react';
import { SettingInfo } from '@/components/ui/setting-info';
import { CollapsibleTrigger } from '@/components/ui/collapsible';
import { Select } from '@/components/ui/select';
import { FONT_PAIRS } from '@/lib/fonts';
import { FontPreview } from './FontPreview';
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

export function AppearanceRows({ searching, show, theme, value, status, onTheme, onFont }: {
  searching: boolean;
  show: ReturnType<typeof appearanceMatches>;
  theme: string;
  value: Appearance;
  status: Record<'theme' | 'font', SaveStatus>;
  onTheme: (theme: string) => void;
  onFont: (font: string) => void;
}) {
  const [expanded, setOpen] = useState<boolean>();
  const open = expanded ?? searching;
  return (
    <div className="min-w-0 bg-panel">
      <CollapsibleTrigger open={open} onOpenChange={setOpen} inlineChevron size="lg"
        className="type-appearance min-h-(--layout-row) w-full gap-(--layout-gap) px-(--layout-gutter) text-foreground">
        <span className="flex-1 emphasis-label">Appearance</span>
      </CollapsibleTrigger>
      {open && (
        <div className="settings-expanded pb-(--layout-sm)">
          <FontPreview font={value.font} />
          {show.theme && (
            <GeneralRow label="Theme" status={status.theme}>
              <Select aria-label="Theme" className={`w-44 ${picker}`} options={palettes} value={theme}
                disabled={status.theme === 'saving'} onValueChange={onTheme} />
            </GeneralRow>
          )}
          {show.font && (
            <GeneralRow label="Fonts" status={status.font}>
              <Select aria-label="Fonts" className={`w-44 ${picker}`} options={fonts} value={value.font}
                disabled={status.font === 'saving'} onValueChange={onFont} />
            </GeneralRow>
          )}
        </div>
      )}
    </div>
  );
}
