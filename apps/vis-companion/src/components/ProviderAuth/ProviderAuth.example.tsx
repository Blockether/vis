import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import type { AuthFlow } from '@/lib/types';
import type { ProviderPreset, RouterProvider } from '@/lib/wire.generated';
import { limitRow, providerReport, routerProvider } from '@/test-wire';
import { AddProviderButton, AddProviderPicker, ProviderLimitMeters, ProviderNotice, ProviderRows, ProviderSummary } from './ProviderAuth';
import type { ProviderAuth, ProviderMessage } from './provider-auth';

export const group = 'Settings';

const hour = 3_600_000;
const now = Date.now();
const quota = (label: string, left: number, hours: number) => limitRow({
  label, window: { kind: 'rolling', resets_at: now + hours * hour },
  presentation: { rank: 0, label, value: `${left}% left`, summary_text: '', percent_left: left, is_exhausted: false },
});
const signedIn: RouterProvider['status'] = { is_authenticated: true, auth_state: 'verified' };
const limits = providerReport({
  quota_mark: '14%', limits: [quota('5 hours', 14, 2), quota('7 days', 46, 96), quota('Month', 72, 400)],
  reset_credits: { status: 'ok', account_id: 'team-42', available_count: 1 },
});
const codex = routerProvider({ id: 'openai-codex', label: 'OpenAI Codex', models: ['gpt-6.2-sol'], status: signedIn, limits, is_default: true, accounts: [] });
const rejected = routerProvider({ id: 'mistral', label: 'Mistral', auth_kind: 'api-key', status: { is_authenticated: false, auth_state: 'rejected', error: 'The provider refused the key.' } });
const fleet = [codex, routerProvider({ id: 'openrouter', label: 'OpenRouter', auth_kind: 'api-key' }), rejected,
  routerProvider({ id: 'github-copilot', label: 'GitHub Copilot' })];
const presets: ProviderPreset[] = [
  { id: 'deepseek', label: 'DeepSeek', auth_kind: 'api-key', is_local: false, models: [], base_url: 'https://api.example.com' },
  { id: 'ollama', label: 'Ollama', auth_kind: 'none', is_local: true, models: [], base_url: 'http://127.0.0.1:11434' },
];
const steps = (provider: RouterProvider): AuthFlow => provider.auth_kind === 'api-key'
  ? { flow_id: 'key', provider_id: provider.id, kind: 'api-key', expires_at: hour }
  : { flow_id: 'code', provider_id: provider.id, kind: 'device', expires_at: hour, user_code: 'ABCD-1234', instructions: ['Open the sign-in page.', 'Enter this code.'] };

/** The sign-in of the app, without a gateway: each verb changes only this state. */
function useSampleAuth(): ProviderAuth {
  const [providers, setProviders] = useState<RouterProvider[] | null>(fleet);
  const [flow, setFlow] = useState<AuthFlow | null>(() => steps(fleet[1]));
  const [err, showErr] = useState<ProviderMessage | null>(null);
  const [note, showNote] = useState<ProviderMessage | null>(null);
  const [pending, setPending] = useState<string | null>(null);
  const [apiKey, setApiKey] = useState('');
  const [redirectUrl, setRedirectUrl] = useState('');
  const [fieldValues, setFieldValues] = useState<Record<string, string>>({});
  const done = async () => {};
  const patch = (id: string, fields: Partial<RouterProvider>) =>
    setProviders((rows) => rows?.map((row) => row.id === id ? { ...row, ...fields } : row) ?? null);
  const say = (text: string | null, providerId: string | null = null) => showNote(text ? { text, providerId } : null);
  const finish = async () => {
    if (!flow) return;
    patch(flow.provider_id, { status: signedIn });
    say('Signed in.', flow.provider_id);
    setFlow(null);
    setApiKey('');
  };
  return {
    providers, setProviders, err, note, pending, setPending, flow, apiKey, setApiKey, redirectUrl, setRedirectUrl, fieldValues,
    presets: presets.filter(({ id }) => !providers?.some((row) => row.id === id)),
    setErr: (text, providerId = null) => showErr(text ? { text, providerId } : null), setNote: say,
    setFieldValue: (id, value) => setFieldValues({ ...fieldValues, [id]: value }),
    reload: done, refresh: done, recheck: done, loadPresets: done,
    signIn: async (provider) => { showNote(null); setFlow(steps(provider)); },
    finishApiKey: finish, finishPkce: finish, cancelFlow: async () => setFlow(null), openSignInPage: () => {},
    sameAccount: null, answerSameAccount: done, disconnectConsole: done,
    addAccount: async (provider, label) => patch(provider.id, { accounts: [...provider.accounts ?? [],
      { account: label, label, provider_account: null, is_primary: false, status: { auth_state: 'signed_out', is_authenticated: false } }] }),
    signOutAccount: done, accountLimits: async () => limits, resetLimits: async () => 'nothing_to_reset', hasPendingReset: () => false,
    addProvider: async ({ id, label, auth_kind }) => setProviders((rows) => [...rows ?? [], routerProvider({ id, label, auth_kind })]),
    removeProvider: async ({ id }) => setProviders((rows) => rows?.filter((row) => row.id !== id) ?? null),
    simplifiedThinking: true, setThinking: async (provider, setting, value) => patch(provider.id, { [setting]: value }),
  };
}

export default function ProviderAuthExample() {
  const auth = useSampleAuth();
  const [isAdding, setAdding] = useState(false);
  const frame = 'settings-view w-full min-w-0 border border-edge';
  return (
    <Example component="ProviderAuth" summary="The model providers of a machine: sign in, read the limits, add or remove.">
      <Row label="providers">
        <div className={frame}>
          <ProviderRows auth={auth} />
          <AddProviderButton auth={auth} isOpen={isAdding} onToggle={() => setAdding(!isAdding)} />
          {isAdding && <AddProviderPicker auth={auth} onClose={() => setAdding(false)} />}
        </div>
      </Row>
      <Row label="limits"><ProviderLimitMeters provider={codex} now={now} className="w-full" /></Row>
      <Row label="summary">
        <div className="flex w-full min-w-0 items-center gap-(--layout-gap)">
          <ProviderSummary provider={rejected} detail="The provider refused the key." isAlarm mark="14%" isOpen={false} />
        </div>
      </Row>
      <Row label="notice">
        <div className={frame}>
          <ProviderNotice auth={{ ...auth, flow: null, err: { text: 'The sign-in service is busy.', providerId: codex.id } }} provider={codex} />
        </div>
      </Row>
    </Example>
  );
}
