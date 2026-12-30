import { useState } from 'react';
import { SpeakerIcon } from '@/components/Icons/Icons';
import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import { iconSize } from '@/lib/ui/classes';
import { SettingsDisclosure } from './SettingsDisclosure';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';

export default function SettingsDisclosureExample() {
  const [isOpen, setOpen] = useState(true);
  return (
    <Example component="SettingsDisclosure" summary="A row that shows its value and opens its settings.">
      <div className={frame}>
        <SettingsDisclosure icon={<SpeakerIcon className={iconSize.row} />} label="Text to speech" value="This device" isOpen={isOpen} onClick={() => setOpen(!isOpen)} />
        {isOpen && <div className="settings-expanded"><Text variant="description">Voices of this device</Text></div>}
        <SettingsDisclosure icon={<SpeakerIcon className={iconSize.row} />} label="Not saved" status="error" value="Studio" isOpen={false} onClick={() => {}} />
      </div>
    </Example>
  );
}
