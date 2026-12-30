import { Example } from '@/design/Example';
import { useSampleAuth } from '@/test-data/provider-sample';
import { ProviderRows } from './ProviderRows';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';

export default function ProviderRowsExample() {
  const auth = useSampleAuth();
  return (
    <Example component="ProviderRows" summary="The model providers of a machine: sign in, read the limits, remove.">
      <div className={frame}><ProviderRows auth={auth} /></div>
    </Example>
  );
}
