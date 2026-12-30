import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import { SettingsBandsOpen } from '@/lib/ui/settings-layout-context';
import { ConnectionPanel } from './ConnectionPanel';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';

export default function ConnectionPanelExample() {
  return (
    <Example component="ConnectionPanel" summary="How to connect to a machine that does not answer.">
      <div className={frame}>
        <SettingsBandsOpen.Provider value>
          <ConnectionPanel machine="Studio"><Text variant="description">Scan the pairing code on that machine.</Text></ConnectionPanel>
        </SettingsBandsOpen.Provider>
      </div>
    </Example>
  );
}
