import type { ReactNode } from 'react';
import { SettingInfo } from '@/components/ui/setting-info';
import { Button } from '@/components/ui/button';
import { Select } from '@/components/ui/select';
import { Text } from '@/components/ui/text';
import { CheckIcon, MinusIcon } from '../../components/icons';
import { ACCENTS, FONTS, type Appearance, type appearanceMatches } from '../../lib/appearance';
import { AUTO_THEME_PREF, THEMES } from '../../lib/themes.generated';

const palettes = [
  { value: AUTO_THEME_PREF, label: 'Auto' },
  ...THEMES.map(({ id, label }) => ({ value: id, label })),
];

const picker = 'w-44 max-w-[65%] justify-end border-0 bg-transparent pr-0 focus-visible:underline focus-visible:ring-0';
export function GeneralRow({ label, hint, children }: { label: string; hint?: string; children: ReactNode }) {
  return (
    <div className="flex min-h-9 items-center justify-between gap-2 px-3 sm:px-4">
      <div className="flex min-w-0 items-center">
        <Text as="p" variant="label">{label}</Text>
        <SettingInfo label={label} hint={hint} />
      </div>
      {children}
    </div>
  );
}

export function AppearanceRows({ show, theme, value, busy, onTheme, onChange }: {
  show: ReturnType<typeof appearanceMatches>;
  theme: string;
  value: Appearance;
  busy: boolean;
  onTheme: (theme: string) => void;
  onChange: (value: Appearance) => void;
}) {
  return (
    <div className="min-w-0 pt-1">
      {show.theme && (
        <GeneralRow label="Theme">
          <Select aria-label="Theme" className={picker} options={palettes} value={theme} disabled={busy} onValueChange={onTheme} />
        </GeneralRow>
      )}
      {show.font && (
        <GeneralRow label="Font">
          <Select aria-label="Font" className={picker} options={FONTS} value={value.font}
            onValueChange={(font) => onChange({ ...value, font })} />
        </GeneralRow>
      )}
      {show.accent && (
        <GeneralRow label="Accent">
          <div role="group" aria-label="Accent color" className="-mr-1 flex min-w-0 flex-wrap justify-end">
            {ACCENTS.map(({ label, value: color }) => (
              <Button key={color} variant="plain" aria-label={label} title={label}
                aria-pressed={value.accent === color}
                className="group grid h-9 w-6 place-items-center focus-visible:outline-none focus-visible:opacity-70"
                onClick={() => onChange({ ...value, accent: color })}>
                {color === 'default' ? (
                  <span className="grid size-4 place-items-center bg-dialog-hint/20 text-dialog-hint group-aria-pressed:bg-foreground group-aria-pressed:text-background">
                    <MinusIcon className="size-4 -rotate-45" />
                  </span>
                ) : (
                  <span data-accent={color} className="grid size-4 place-items-center bg-(--swatch) text-(--primary-fg)">
                    {value.accent === color && <CheckIcon className="size-3" />}
                  </span>
                )}
              </Button>
            ))}
          </div>
        </GeneralRow>
      )}
    </div>
  );
}
