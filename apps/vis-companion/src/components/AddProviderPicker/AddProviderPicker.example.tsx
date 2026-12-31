import { Example } from '@/design/Example';
import { useSampleAuth } from '@/test-data/provider-sample';
import { AddProviderBand } from './AddProviderPicker';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';

export default function AddProviderPickerExample() {
  const auth = useSampleAuth();
  return (
    <Example component="AddProviderPicker" summary="Adds a provider: one from the list, or an own address.">
      <div className={frame}>
        <AddProviderBand auth={auth} />
      </div>
    </Example>
  );
}
