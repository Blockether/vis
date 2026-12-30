import { useState } from 'react';
import { Example } from '@/design/Example';
import { useSampleAuth } from '@/test-data/provider-sample';
import { AddProviderButton } from './AddProviderButton';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';

export default function AddProviderButtonExample() {
  const auth = useSampleAuth();
  const [isOpen, setOpen] = useState(false);
  return (
    <Example component="AddProviderButton" summary="Opens the list of providers that a machine does not have yet.">
      <div className={frame}><AddProviderButton auth={auth} isOpen={isOpen} onToggle={() => setOpen(!isOpen)} /></div>
    </Example>
  );
}
