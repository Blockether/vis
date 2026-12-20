import { SaveIndicator } from '@/components/ui/save-status';
import { type SaveStatus } from '@/components/ui/use-save-status';
import { useState, type ReactNode } from 'react';
import { SettingInfo } from '@/components/ui/setting-info';
import { Button } from '@/components/ui/button';
import { Select } from '@/components/ui/select';
import { Text } from '@/components/ui/text';
import { FontPreview } from './FontPreview';
import { MinusIcon, VisibilityIcon } from '../../components/icons';
import { FONT_PAIRS } from '../../lib/fonts';
import { ACCENTS, type Appearance, type appearanceMatches } from '../../lib/appearance';
import { AUTO_THEME_PREF, THEMES } from '../../lib/themes.generated';

const fontOptions = FONT_PAIRS.map(({ value, name, label, text, code }) => ({
  value,
  label,
  content: (
    <span data-font={value}>
      <span className="emphasis-heading">{name}</span> · <span className="face-app">{text}</span> + <span className="face-code">{code}</span>
    </span>
  ),
}));

const palettes = [
  { value: AUTO_THEME_PREF, label: 'Auto' },
  ...THEMES.map(({ id, label }) => ({ value: id, label })),
];

const picker = 'max-w-[65%] justify-end border-0 bg-transparent pr-0 focus-visible:underline focus-visible:ring-0';
export function GeneralRow({ label, hint, status, children, action }: { action?: ReactNode; status?: SaveStatus; label: string; hint?: string; children: ReactNode }) {
  return (
    <div className="flex min-h-(--layout-row) items-center justify-between gap-(--layout-gap) px-(--layout-gutter)">
      <div className={action ? 'flex min-w-0 items-center gap-(--layout-gap)' : 'flex min-w-0 items-center'}>
        <Text as="p" variant="label">{label}</Text>
        <SaveIndicator status={status} label={label} />
        <SettingInfo label={label} hint={hint} />
        {action}
      </div>
      {children}
    </div>
  );
}

export function AppearanceRows({ show, theme, value, status, onTheme, onChange }: {
  show: ReturnType<typeof appearanceMatches>;
  theme: string;
  value: Appearance;
  status: Record<'theme' | 'font' | 'accent', SaveStatus>;
  onTheme: (theme: string) => void;
  onChange: (key: keyof Appearance, value: string) => void;
}) {
  const [preview, setPreview] = useState(false);
  const busy = status.font === 'saving' || status.accent === 'saving';
  return (
    <div className="min-w-0">
      {show.theme && (
        <GeneralRow label="Theme" status={status.theme}>
          <Select aria-label="Theme" className={`w-44 ${picker}`} options={palettes} value={theme} disabled={status.theme === 'saving'} onValueChange={onTheme} />
        </GeneralRow>
      )}
      {show.font && (
        <GeneralRow label="Fonts" status={status.font} action={
            <Button size="icon" variant="ghost" aria-label="Preview fonts" title="Preview fonts"
              aria-haspopup="dialog" aria-expanded={preview} onClick={() => setPreview(true)}>
              <VisibilityIcon shown className="size-4" />
            </Button>
        }>
          <Select aria-label="Fonts" className={`w-72 ${picker}`} disabled={busy} options={fontOptions} value={value.font}
            onValueChange={(font) => onChange('font', font)} />
        </GeneralRow>
      )}
      {preview && (
        <FontPreview initial={value.font} options={fontOptions} onClose={() => setPreview(false)}
          onApply={(font) => { onChange('font', font); setPreview(false); }} />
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
