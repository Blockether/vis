import { Button } from '@/components/ui/button';
import { Select } from '@/components/ui/select';
import { Text } from '@/components/ui/text';
import { CheckIcon, PaletteIcon } from '../../components/icons';
import { ACCENTS, FONTS, type Appearance, type appearanceMatches } from '../../lib/appearance';
import { AUTO_THEME_PREF, THEMES } from '../../lib/themes.generated';

const palettes = [
  { value: AUTO_THEME_PREF, label: 'Auto' },
  ...THEMES.map(({ id, label }) => ({ value: id, label })),
];

const picker = 'w-44 max-w-[65%] justify-end border-0 bg-transparent pr-0 focus-visible:underline focus-visible:ring-0';
const row = 'flex min-h-9 items-center justify-between gap-2';

export function AppearanceRows({ show, theme, value, busy, onTheme, onChange }: {
  show: ReturnType<typeof appearanceMatches>;
  theme: string;
  value: Appearance;
  busy: boolean;
  onTheme: (theme: string) => void;
  onChange: (value: Appearance) => void;
}) {
  return (
    <div className="min-w-0 px-3 py-1 sm:px-4">
      {show.theme && (
        <div className={row}>
          <Text variant="label">Theme</Text>
          <Select aria-label="Theme" className={picker} options={palettes} value={theme} disabled={busy} onValueChange={onTheme} />
        </div>
      )}
      {show.font && (
        <div className={row}>
          <Text variant="label">Font</Text>
          <Select aria-label="Font" className={picker} options={FONTS} value={value.font}
            onValueChange={(font) => onChange({ ...value, font })} />
        </div>
      )}
      {show.accent && (
        <div className={row}>
          <Text variant="label">Accent</Text>
          <div role="group" aria-label="Accent color" className="-mr-2 flex min-w-0 flex-wrap justify-end">
            {ACCENTS.map(({ label, value: color }) => (
              <Button key={color} variant="plain" aria-label={label} title={label}
                aria-pressed={value.accent === color}
                className="grid h-9 w-8 place-items-center focus-visible:outline-none focus-visible:opacity-70"
                onClick={() => onChange({ ...value, accent: color })}>
                {color === 'default' ? (
                  <PaletteIcon className={value.accent === color ? 'size-4 text-white' : 'size-4 text-dialog-hint'} />
                ) : (
                  <span data-accent={color} className="grid size-4 place-items-center rounded-full bg-(--swatch) text-(--primary-fg)">
                    {value.accent === color && <CheckIcon className="size-3" />}
                  </span>
                )}
              </Button>
            ))}
          </div>
        </div>
      )}
    </div>
  );
}
