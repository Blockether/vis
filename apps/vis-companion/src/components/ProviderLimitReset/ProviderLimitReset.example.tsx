import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import type { ProviderResetCredits } from '@/lib/wire.generated';
import { ProviderLimitReset } from './ProviderLimitReset';

export const group = 'Settings';

const account = 'team-42';
const wide = 'settings-view w-full min-w-0';

function Available({ hasPending }: { hasPending?: boolean }) {
  const [count, setCount] = useState(2);
  return (
    <ProviderLimitReset credits={{ status: 'ok', account_id: account, available_count: count }} hasPending={hasPending}
      onConsume={async () => {
        if (hasPending) return 'already_redeemed';
        setCount(count - 1);
        return 'reset';
      }} />
  );
}

const fixed: { label: string; credits: ProviderResetCredits; isChecking?: boolean }[] = [
  { label: 'none left', credits: { status: 'ok', account_id: account, available_count: 0 } },
  { label: 'checking', credits: { status: 'ok', account_id: account, available_count: 2 }, isChecking: true },
  { label: 'unsupported', credits: { status: 'unsupported' } },
  { label: 'error', credits: { status: 'error' } },
];

export default function ProviderLimitResetExample() {
  return (
    <Example component="ProviderLimitReset" summary="Uses one reset of an account, after a clear question.">
      <Row label="available"><div className={wide}><Available /></div></Row>
      <Row label="answer missing"><div className={wide}><Available hasPending /></div></Row>
      {fixed.map(({ label, ...props }) => (
        <Row key={label} label={label}>
          <div className={wide}><ProviderLimitReset {...props} onConsume={async () => 'no_credit'} /></div>
        </Row>
      ))}
    </Example>
  );
}
