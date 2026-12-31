import { pickerFrame } from '@/lib/ui/classes';
import { Select } from '@/components/Select/Select';
import { Switch } from '@/components/Switch/Switch';
import { Text } from '@/components/Text/Text';
import { useBrowserPreferences } from '@/lib/browser-preferences';
import { FormLabel } from '@/components/FormLabel/FormLabel';
import { SettingsPanel } from '@/components/SettingsPanel/SettingsPanel';
import { engines, rows, matches } from './browser-rows';

const zoomLevels = [0.5, 0.67, 0.75, 0.8, 0.9, 1, 1.1, 1.25, 1.5, 1.75, 2];

function Guidance({ row }: { row: { label: string; detail: string } }) {
  return (
    <div className="space-y-(--layout-xs) px-(--layout-gutter) py-(--layout-sm)">
      <Text as="h4" variant="label">{row.label}</Text>
      <Text as="p" variant="description">{row.detail}</Text>
    </div>
  );
}

export function BrowserSettings({ query = '' }: { query?: string }) {
  const [prefs, update] = useBrowserPreferences();
  const levels = zoomLevels.includes(prefs.zoom) ? zoomLevels : [...zoomLevels, prefs.zoom].sort((a, b) => a - b);
  const controls = (['history', 'agentControl'] as const).filter(key => matches(rows[key], query));
  const guidance = [rows.profile, rows.downloads, rows.autofill].filter(row => matches(row, query));
  const showGuide = guidance.map(row => <Guidance key={row.label} row={row} />);
  const search = matches(rows.searchEngine, query);
  const zoom = matches(rows.zoom, query);
  return (
    <>
      <SettingsPanel title="Browser">
        {search && (
          <FormLabel className="px-(--layout-gutter) py-(--layout-sm)" label={rows.searchEngine.label}>
            <Select aria-label={rows.searchEngine.label} className={pickerFrame} options={engines}
              value={prefs.searchEngine} onValueChange={value => {
                const engine = engines.find(item => item.value === value);
                if (engine) update({ searchEngine: engine.value });
              }} />
          </FormLabel>
        )}
        {zoom && (
          <FormLabel className="px-(--layout-gutter) py-(--layout-sm)" label={rows.zoom.label}>
            <Select aria-label={rows.zoom.label} className={pickerFrame}
              options={levels.map(level => ({ value: String(level), label: Math.round(level * 100) + '%' }))}
              value={String(prefs.zoom)} onValueChange={value => update({ zoom: Number(value) })} />
          </FormLabel>
        )}
        {controls.map(key => (
          <div key={key} className="pb-(--layout-sm)">
            <FormLabel className="px-(--layout-gutter) py-(--layout-sm)" label={rows[key].label}>
              <Switch label={rows[key].label} checked={prefs[key]} onCheckedChange={value => update({ [key]: value })} />
            </FormLabel>
            <Text as="p" variant="description" className="px-(--layout-gutter)">{rows[key].detail}</Text>
          </div>
        ))}
        {query && showGuide}
      </SettingsPanel>
      {!query && (
        <SettingsPanel title="On this device">
          {showGuide}
        </SettingsPanel>
      )}
    </>
  );
}
