import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import { SettingsGroup } from './SettingsGroup';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';

export default function SettingsGroupExample() {
  return (
    <Example component="SettingsGroup" summary="A titled group of settings.">
      <div className={frame}>
        {['Speech', 'Models'].map((name) => (
          <SettingsGroup key={name} title={name}><Text as="p" variant="description" className="px-(--layout-gutter) py-(--layout-sm)">Settings of {name}</Text></SettingsGroup>
        ))}
      </div>
    </Example>
  );
}
