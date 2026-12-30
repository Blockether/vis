import { Example, Row } from '@/design/Example';
import { REJECTED_PROVIDER, SIGNED_IN_PROVIDER } from '@/test-data/provider-sample';
import { ProviderSummary } from './ProviderSummary';

export const group = 'Settings';

const row = 'flex w-full min-w-0 items-center gap-(--layout-gap)';

export default function ProviderSummaryExample() {
  return (
    <Example component="ProviderSummary" summary="The name of a provider, its state and its tightest limit.">
      <Row label="ready"><div className={row}><ProviderSummary provider={SIGNED_IN_PROVIDER} detail="Signed in" mark="14%" isOpen={false} /></div></Row>
      <Row label="refused"><div className={row}><ProviderSummary provider={REJECTED_PROVIDER} detail="The provider refused the key." isAlarm isOpen={false} /></div></Row>
    </Example>
  );
}
