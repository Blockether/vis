import { Example } from '@/design/Example';
import { SIGNED_IN_PROVIDER } from '@/test-data/provider-sample';
import { ProviderLimitMeters } from './ProviderLimitMeters';

export const group = 'Settings';

const now = Date.now();

export default function ProviderLimitMetersExample() {
  return (
    <Example component="ProviderLimitMeters" summary="How much of each limit of a provider is left.">
      <ProviderLimitMeters provider={SIGNED_IN_PROVIDER} now={now} className="w-full" />
    </Example>
  );
}
