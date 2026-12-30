import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example } from '@/design/Example';
import { useSampleAuth } from '@/test-data/provider-sample';
import { AddProviderPicker } from './AddProviderPicker';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';

export default function AddProviderPickerExample() {
  const auth = useSampleAuth();
  const [isOpen, setOpen] = useState(true);
  return (
    <Example component="AddProviderPicker" summary="Adds a provider: one from the list, or an own address.">
      <div className={frame}>
        {isOpen ? <AddProviderPicker auth={auth} onClose={() => setOpen(false)} /> : <Button onClick={() => setOpen(true)}>Add a provider</Button>}
      </div>
    </Example>
  );
}
