import { Example, Row } from '@/design/Example';
import { KEY_PROVIDER, SIGNED_IN_PROVIDER, useSampleAuth } from '@/test-data/provider-sample';
import { ProviderNotice } from './ProviderNotice';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';

export default function ProviderNoticeExample() {
  const auth = useSampleAuth();
  return (
    <Example component="ProviderNotice" summary="What a provider says under its row: a sign-in, a note or an error.">
      <Row label="error"><div className={frame}><ProviderNotice auth={{ ...auth, flow: null, err: { text: 'The sign-in service is busy.', providerId: SIGNED_IN_PROVIDER.id } }} provider={SIGNED_IN_PROVIDER} /></div></Row>
      <Row label="sign-in"><div className={frame}><ProviderNotice auth={auth} provider={KEY_PROVIDER} /></div></Row>
    </Example>
  );
}
