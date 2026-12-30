import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import { SettingsItemList } from './SettingsItemList';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';

export default function SettingsItemListExample() {
  return (
    <Example component="SettingsItemList" summary="The rows of one settings group.">
      <div className={frame}>
        <SettingsItemList>
          {['Language', 'Region'].map((name) => <Text key={name} as="p" variant="label" className="px-(--layout-gutter) py-(--layout-sm)">{name}</Text>)}
        </SettingsItemList>
      </div>
    </Example>
  );
}
