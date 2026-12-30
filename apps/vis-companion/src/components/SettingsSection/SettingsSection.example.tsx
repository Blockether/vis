import { SettingsPanel } from '@/components/SettingsPanel/SettingsPanel';
import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import { SettingsSection } from './SettingsSection';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';

export default function SettingsSectionExample() {
  return (
    <Example component="SettingsSection" summary="A section of settings with its panels.">
      <div className={frame}>
        <SettingsSection title="General" defaultOpen>
          <SettingsPanel title="Locale"><Text as="p" variant="description" className="px-(--layout-gutter)">Language and region</Text></SettingsPanel>
          <SettingsPanel title="Advanced" isFoldable><Text as="p" variant="description" className="px-(--layout-gutter)">Rare settings</Text></SettingsPanel>
        </SettingsSection>
      </div>
    </Example>
  );
}
