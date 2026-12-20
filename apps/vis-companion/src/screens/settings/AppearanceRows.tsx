import { SaveIndicator } from '@/components/ui/save-status';
import { type SaveStatus } from '@/components/ui/use-save-status';
import { useState, type ReactNode } from 'react';
import { SettingInfo } from '@/components/ui/setting-info';
import { CollapsibleTrigger } from '@/components/ui/collapsible';
import { Select } from '@/components/ui/select';
import { FONT_PAIRS } from '@/lib/fonts';
import { Text } from '@/components/ui/text';
import { FontPreview } from './FontPreview';
import type { Appearance, appearanceMatches } from '../../lib/appearance';
import { AUTO_THEME_PREF, THEMES } from '../../lib/themes.generated';

const palettes = [
  { value: AUTO_THEME_PREF, label: 'Auto' },
  ...THEMES.map(({ id, label }) => ({ value: id, label })),
];

const fonts = FONT_PAIRS.map(({ value, label }) => ({
  value,
  label,
  content: <span data-font={value} className="face-app">{label}</span>,
}));

const picker = 'max-w-[65%] justify-end border-0 bg-transparent pr-0 focus-visible:underline focus-visible:ring-0';

export function GeneralRow({ label, hint, status, children }: { status?: SaveStatus; label: string; hint?: string; children: ReactNode }) {
  return (
    <div className="flex min-h-(--layout-row) items-center justify-between gap-(--layout-gap) px-(--layout-gutter)">
      <div className="flex min-w-0 items-center">
        <Text as="p" variant="label">{label}</Text>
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
  const [open, setOpen] = useState(searching);
  return (
    <div className="min-w-0 bg-panel">
      <CollapsibleTrigger open={open} onOpenChange={setOpen} inlineChevron size="lg"
        className="min-h-(--layout-row) w-full gap-(--layout-gap) px-(--layout-gutter) text-foreground">
        <Text variant="label" ink="inherit" className="flex-1">Appearance</Text>
        <span className="text-accent-ink">Customize</span>
      </CollapsibleTrigger>
      {open && (
        <>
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
        </>
      )}
    </div>
  );
}
