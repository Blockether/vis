import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import { SettingInfo } from './SettingInfo';

export const group = 'Overlays';

export default function SettingInfoExample() {
  return (
    <Example component="SettingInfo" summary="A note for one setting, on hover, focus or a press.">
      <span className="inline-flex items-center gap-(--layout-xs)">
        <Text variant="label">Setting</Text>
        <SettingInfo label="Setting info" hint="This note explains one setting." />
      </span>
    </Example>
  );
}
