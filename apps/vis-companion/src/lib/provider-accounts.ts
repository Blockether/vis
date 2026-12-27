// Provider accounts on the client: pin text and the answer of a gateway without
// the account routes. The gateway router picks accounts; a client only names one
// that the person chose (sign-in, sign-out, a limits read or a pin).
import { GatewayError } from './gateway';
import type { RouterProvider } from './types';
import type { ProviderAccount } from './wire.generated';

/** A session pin as text: `provider/model` or `provider@label/model`. */
export interface ProviderPin {
  provider: string;
  /** The account label, or null when the router picks the account. */
  label: string | null;
  model: string;
}

/** What a gateway without the account routes (501) makes every account verb say. */
export const ACCOUNTS_NOT_AVAILABLE = 'Accounts are not available yet on this gateway.';

/**
 * Read pin text. The model may hold `/`; a label never holds `/` or `@`.
 * Null when the text is not a pin.
 */
export function parsePin(text: string): ProviderPin | null {
  const slash = text.indexOf('/');
  if (slash < 0) return null;
  const head = text.slice(0, slash);
  const model = text.slice(slash + 1);
  const at = head.indexOf('@');
  const provider = at < 0 ? head : head.slice(0, at);
  const label = at < 0 ? null : head.slice(at + 1);
  if (!isWord(provider) || !model || model.trim() !== model) return null;
  if (label !== null && (!label || label.trim() !== label)) return null;
  return { provider, label, model };
}

function isWord(text: string): boolean {
  return text.length > 0 && !/\s/.test(text);
}

/** Pin text of a pin: the label only when the pin names an account. */
export function formatPin(pin: ProviderPin): string {
  return pin.label ? `${pin.provider}@${pin.label}/${pin.model}` : `${pin.provider}/${pin.model}`;
}

/**
 * Pin text of a session pin, with the label of its account read from the fleet.
 * An account that the fleet does not list shows its id, never a guess.
 */
export function pinText(
  pin: { provider?: string; model?: string; account?: string | null },
  providers: RouterProvider[] | null,
): string | null {
  if (!pin.model) return null;
  const provider = pin.provider ?? '?';
  if (!pin.account) return formatPin({ provider, label: null, model: pin.model });
  const row = providers?.find((p) => p.id === provider);
  const account = row?.accounts?.find((a) => a.account === pin.account);
  return formatPin({ provider, label: account?.label ?? pin.account, model: pin.model });
}

/** The accounts of a provider row in router order, primary first. */
export function providerAccounts(provider: RouterProvider): ProviderAccount[] {
  const rows = provider.accounts ?? [];
  return [...rows.filter((a) => a.is_primary), ...rows.filter((a) => !a.is_primary)];
}

/**
 * The accounts a person can pin: the signed-in accounts of a provider that has
 * several. A provider with one account offers no account pin.
 */
export function pinnableAccounts(provider: RouterProvider): ProviderAccount[] {
  const rows = providerAccounts(provider);
  return rows.length > 1 ? rows.filter((a) => a.status?.is_authenticated !== false) : [];
}

/**
 * The route a session runs on as text. For a provider with several accounts it
 * names the account; a route without one runs on the primary.
 */
export function routeText(
  route: { provider?: string; model?: string; account?: string | null } | null,
  providers: RouterProvider[] | null,
): string | null {
  if (!route?.model) return null;
  if (!route.provider) return route.model;
  if (route.account) return pinText(route, providers);
  const row = providers?.find((p) => p.id === route.provider);
  const rows = row ? providerAccounts(row) : [];
  const label = rows.length > 1 ? rows[0].label || null : null;
  return formatPin({ provider: route.provider, label, model: route.model });
}

/** True when the gateway does not serve the account routes yet. */
export function isNotAvailableYet(error: unknown): boolean {
  return error instanceof GatewayError && error.status === 501;
}

/** The text that an account verb shows for a failure. */
export function accountErrorText(error: unknown): string {
  return isNotAvailableYet(error) ? ACCOUNTS_NOT_AVAILABLE : (error as Error).message;
}
