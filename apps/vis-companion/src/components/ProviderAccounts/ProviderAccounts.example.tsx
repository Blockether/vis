import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import type { ProviderAccount } from '@/lib/wire.generated';
import { limitRow, providerReport, routerProvider } from '@/test-wire';
import { ProviderAccounts } from './ProviderAccounts';

export const group = 'Settings';

const hour = 3_600_000;
const signedIn: ProviderAccount['status'] = { auth_state: 'verified', is_authenticated: true };
const signedOut: ProviderAccount['status'] = { auth_state: 'signed_out', is_authenticated: false };
const account = (label: string, fields: Partial<ProviderAccount> = {}): ProviderAccount => (
  { account: label, label, provider_account: null, is_primary: false, status: signedOut, ...fields });
const weekly = providerReport({ limits: [limitRow({
  label: 'Weekly', window: { kind: 'rolling', resets_at: 30 * hour },
  presentation: { rank: 1, label: 'Weekly', value: '40% left', summary_text: '', is_exhausted: false, percent_left: 40 },
})] });

const start = [
  account('work', { is_primary: true, status: signedIn, provider_account: 'team-42', limits: weekly }),
  account('private'),
  account('old', { status: { auth_state: 'rejected', is_authenticated: false } }),
];

function Accounts({ initial }: { initial: ProviderAccount[] }) {
  const [accounts, setAccounts] = useState(initial);
  const sign = (id: string, status: ProviderAccount['status']) =>
    setAccounts((rows) => rows.map((row) => row.account === id ? { ...row, status } : row));
  return (
    <div className="settings-view w-full min-w-0">
      <ProviderAccounts provider={routerProvider({ id: 'openai-codex', label: 'OpenAI Codex', accounts })} now={0}
        onAdd={async (label) => {
          if (accounts.some((row) => row.label === label)) throw new Error('An account has this label already.');
          setAccounts([...accounts, account(label, { is_primary: !accounts.length })]);
        }}
        onSignIn={async (row) => {
          if (row.account === 'old') throw new Error('The sign-in service is busy.');
          sign(row.account, signedIn);
        }}
        onSignOut={async (row) => sign(row.account, signedOut)}
        onLimits={async () => weekly} />
    </div>
  );
}

export default function ProviderAccountsExample() {
  return (
    <Example component="ProviderAccounts" summary="The accounts of one provider. Each has its own sign-in and limits.">
      <Row label="three accounts"><Accounts initial={start} /></Row>
      <Row label="none yet"><Accounts initial={[]} /></Row>
    </Example>
  );
}
