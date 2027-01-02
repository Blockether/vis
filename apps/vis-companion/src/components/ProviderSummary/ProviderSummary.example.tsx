import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { REJECTED_PROVIDER, SIGNED_IN_PROVIDER } from '@/test-data/provider-sample';
import { ProviderSummary } from './ProviderSummary';

export const group = 'Settings';

const row = 'flex w-full min-w-0 items-center gap-(--layout-gap)';

export default function ProviderSummaryExample() {
  const mode = useVariants('Ready', 'Refused');
  const refused = mode.selected === 'Refused';
  return (
    <Example component="ProviderSummary" summary="The name of a provider, its state and its tightest limit." variants={mode}>
      <div className={row}>
        <ProviderSummary provider={refused ? REJECTED_PROVIDER : SIGNED_IN_PROVIDER} isOpen={false} isAlarm={refused}
          detail={refused ? 'The provider refused the key.' : 'Signed in'} mark={refused ? undefined : '14%'} />
      </div>
    </Example>
  );
}
