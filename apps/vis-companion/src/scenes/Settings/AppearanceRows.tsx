import { FormLabel } from '@/components/FormLabel/FormLabel';
import { type SaveStatus } from '@/lib/ui/use-save-status';
import { ThemePicker } from './AppearancePickers';
import { FontPreview } from './FontPreview';
import { ToggleGroup, ToggleGroupItem } from '@/components/ToggleGroup/ToggleGroup';
import { defaultFamily, themeModes, themeSelection } from '@/lib/appearance';

type AppearanceProps = {
  theme: string;
  status: SaveStatus;
  onTheme: (theme: string) => void;
};

export function AppearanceRows({ theme, status, onTheme }: AppearanceProps) {
  const { family, mode } = themeSelection(theme) ?? { family: defaultFamily, mode: 'Auto' };
  const modes = themeModes(family);
  const saving = status === 'saving';
  const modePicker = modes.length > 1 && (
    <ToggleGroup variant="picker" type="single" aria-label="Mode" value={mode} disabled={saving}
      onValueChange={(next) => {
        const selected = modes.find((item) => item.mode === next);
        if (selected && selected.mode !== mode) onTheme(selected.pref);
      }}>
      {modes.map(({ mode: item }) => <ToggleGroupItem key={item} value={item}>{item}</ToggleGroupItem>)}
    </ToggleGroup>
  );
  return (
    <div className="@container/appearance">
      <div className="appearance-choices grid items-start gap-(--layout-md) px-(--layout-gutter) pb-(--layout-sm)">
        <FormLabel label="Theme" status={status}>
          <ThemePicker theme={theme} onTheme={onTheme} saving={saving} />
        </FormLabel>
        {modePicker && <FormLabel group label="Mode">{modePicker}</FormLabel>}
      </div>
      <FontPreview />
    </div>
  );
}
