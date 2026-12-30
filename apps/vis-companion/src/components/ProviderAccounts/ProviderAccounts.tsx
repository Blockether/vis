import { useState, type FormEvent } from 'react';
import type { ProviderAccount, ProviderReport, RouterProvider } from '@/lib/wire.generated';
import { providerAccounts } from '@/lib/provider-accounts';
import { Button } from '@/components/Button/Button';
import { Input } from '@/components/Input/Input';
import { Text } from '@/components/Text/Text';
import { ProviderLimitMeters } from '@/components/ProviderLimitMeters/ProviderLimitMeters';

/** A label the contract takes: not blank, at most 64 characters, no `/` or `@`. */
function isLabel(label: string): boolean {
  return label.length > 0 && label.length <= 64 && !/[/@]/.test(label);
}

function statusText(account: ProviderAccount): string {
  if (account.status?.auth_state === 'rejected') return 'Credentials rejected';
  return account.status?.is_authenticated ? 'Signed in' : 'Signed out';
}

/**
 * The accounts of one provider, in router order, primary first. The person can add
 * an account, sign each in or out and read its limits. Which account serves a turn is
 * the gateway router's choice; nothing here picks one or retries on another.
 */
export function ProviderAccounts({
  provider,
  now,
  onAdd,
  onSignIn,
  onSignOut,
  onLimits,
}: {
  provider: RouterProvider;
  now: number;
  onAdd: (label: string) => Promise<void>;
  onSignIn: (account: ProviderAccount) => Promise<void>;
  onSignOut: (account: ProviderAccount) => Promise<void>;
  onLimits: (account: ProviderAccount) => Promise<ProviderReport>;
}) {
  const accounts = providerAccounts(provider);
  const [isAdding, setIsAdding] = useState(false);
  const [label, setLabel] = useState('');
  const [busy, setBusy] = useState<string | null>(null);
  const [addError, setAddError] = useState<string | null>(null);
  const [errors, setErrors] = useState<Record<string, string>>({});
  const [limits, setLimits] = useState<Record<string, ProviderReport>>({});
  const trimmed = label.trim();

  /** Run one verb of one account; a failure stays on that account's row. */
  async function run(key: string, verb: () => Promise<void>) {
    setBusy(key);
    setErrors((current) => {
      const next = { ...current };
      delete next[key];
      return next;
    });
    await Promise.resolve().then(verb).catch((e) => {
      setErrors((current) => ({ ...current, [key]: (e as Error).message }));
    }).finally(() => setBusy(null));
  }

  async function add(event: FormEvent) {
    event.preventDefault();
    if (!isLabel(trimmed)) return;
    setBusy('add');
    setAddError(null);
    await Promise.resolve().then(() => onAdd(trimmed)).then(() => {
      setLabel('');
      setIsAdding(false);
    }).catch((e) => setAddError((e as Error).message)).finally(() => setBusy(null));
  }

  return (
    <div>
      <span className="flex items-center gap-(--layout-md)">
        <Text as="p" variant="section" className="flex-1">
          Accounts
        </Text>
        <Button variant="meta" size="sm" aria-expanded={isAdding} onClick={() => setIsAdding((open) => !open)}>
          Add account
        </Button>
      </span>
      {isAdding && (
        <form className="settings-expanded flex items-center gap-(--layout-gap)" onSubmit={(event) => void add(event)}>
          <Input
            aria-label="Account label"
            placeholder="Label, such as work"
            autoCapitalize="none"
            autoCorrect="off"
            maxLength={64}
            value={label}
            onChange={(event) => setLabel(event.target.value)}
          />
          <Button type="submit" size="sm" disabled={!isLabel(trimmed) || busy === 'add'}>
            Add
          </Button>
        </form>
      )}
      {addError && (
        <Text as="p" variant="description" role="alert" className="mt-(--layout-sm) text-err-ink">
          {addError}
        </Text>
      )}
      {accounts.length > 0 && (
        <ul aria-label={`${provider.label} accounts`} className="mt-(--layout-sm) divide-y divide-edge">
          {accounts.map((account) => {
            const key = account.account;
            const signedIn = account.status?.is_authenticated === true;
            const report = limits[key] ?? account.limits ?? undefined;
            return (
              <li key={key} className="space-y-(--layout-compact) py-(--layout-sm)">
                <span className="flex min-w-0 items-center gap-(--layout-gap)">
                  <Text variant="option" className="min-w-0 truncate">
                    {account.label}
                  </Text>
                  {account.is_primary && <Text variant="meta">Primary</Text>}
                  <Text variant="meta" className="min-w-0 flex-1 truncate">
                    {[statusText(account), account.provider_account].filter(Boolean).join(' · ')}
                  </Text>
                  <Button
                    variant="meta"
                    size="sm"
                    aria-label={`Limits of ${account.label}`}
                    disabled={busy === key}
                    onClick={() =>
                      void run(key, async () => {
                        const read = await onLimits(account);
                        setLimits((current) => ({ ...current, [key]: read }));
                      })
                    }
                  >
                    Limits
                  </Button>
                  <Button
                    variant="meta"
                    size="sm"
                    aria-label={`${signedIn ? 'Sign out of' : 'Sign in to'} ${account.label}`}
                    disabled={busy === key}
                    onClick={() => void run(key, () => (signedIn ? onSignOut(account) : onSignIn(account)))}
                  >
                    {signedIn ? 'Sign out' : 'Sign in'}
                  </Button>
                </span>
                {report && (
                  <ProviderLimitMeters
                    provider={{ ...provider, label: `${provider.label} ${account.label}`, limits: report }}
                    now={now}
                  />
                )}
                {errors[key] && (
                  <Text as="p" variant="description" role="alert" className="text-err-ink">
                    {errors[key]}
                  </Text>
                )}
              </li>
            );
          })}
        </ul>
      )}
    </div>
  );
}
