import { SaveIndicator } from '@/components/ui/save-status';
import { type SaveStatus } from '@/components/ui/use-save-status';
import type { ReactNode } from 'react';
import { SettingInfo } from '@/components/ui/setting-info';
import { Button } from '@/components/ui/button';
import { Select } from '@/components/ui/select';
import { Text } from '@/components/ui/text';
import { MinusIcon } from '../../components/icons';
import { TEXT_FONTS, CODE_FONTS } from '../../lib/fonts';
import { ACCENTS, type Appearance, type appearanceMatches } from '../../lib/appearance';
import { AUTO_THEME_PREF, THEMES } from '../../lib/themes.generated';

const palettes = [
  { value: AUTO_THEME_PREF, label: 'Auto' },
  ...THEMES.map(({ id, label }) => ({ value: id, label })),
];

const picker = 'w-44 max-w-[65%] justify-end border-0 bg-transparent pr-0 focus-visible:underline focus-visible:ring-0';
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

export function AppearanceRows({ show, theme, value, status, onTheme, onChange }: {
  show: ReturnType<typeof appearanceMatches>;
  theme: string;
  value: Appearance;
  status: Record<'theme' | 'font' | 'codeFont' | 'accent', SaveStatus>;
  onTheme: (theme: string) => void;
  onChange: (key: keyof Appearance, value: string) => void;
}) {
  const busy = status.font === 'saving' || status.codeFont === 'saving' || status.accent === 'saving';
  return (
    <div className="min-w-0">
      {show.theme && (
        <GeneralRow label="Theme" status={status.theme}>
          <Select aria-label="Theme" className={picker} options={palettes} value={theme} disabled={status.theme === 'saving'} onValueChange={onTheme} />
        </GeneralRow>
      )}
      {show.font && (
        <GeneralRow label="Text font" hint="Inter is included. Geist and Source Sans 3 download from jsDelivr when selected." status={status.font}>
          <Select aria-label="Text font" className={picker} disabled={busy} options={TEXT_FONTS} value={value.font}
            onValueChange={(font) => onChange('font', font)} />
        </GeneralRow>
      )}
      {show.codeFont && (
        <GeneralRow label="Code font" hint="JetBrains Mono is included. Source Code Pro and Roboto Mono download from jsDelivr when selected." status={status.codeFont}>
          <Select aria-label="Code font" className={picker} disabled={busy} options={CODE_FONTS} value={value.codeFont}
            onValueChange={(codeFont) => onChange('codeFont', codeFont)} />
        </GeneralRow>
      )}
      {show.accent && (
        <GeneralRow label="Accent" status={status.accent}>
          <div role="group" aria-label="Accent color" className="-mr-(--layout-xs) flex min-w-0 flex-wrap justify-end">
            {ACCENTS.map(({ label, value: color }) => (
              <Button key={color} disabled={busy} variant="plain" aria-label={label} title={label}
                aria-pressed={value.accent === color}
                className="group grid min-h-(--layout-row) w-6 place-items-center focus-visible:outline-none focus-visible:opacity-70"
                onClick={() => onChange('accent', color)}>
                {color === 'default' ? (
                  <span className="grid size-4 place-items-center text-dialog-hint group-hover:text-accent-ink group-aria-pressed:text-foreground">
                    <MinusIcon className="size-4 -rotate-45" />
                  </span>
                ) : (
                  <span data-accent={color} className="size-4 bg-(--swatch) group-aria-pressed:h-7 pointer-fine:group-aria-pressed:h-5" />
                )}
              </Button>
            ))}
          </div>
        </GeneralRow>
      )}
    </div>
  );
}
