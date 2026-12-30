import type { AuthFlow } from '@/lib/types';
import type { ProviderAccount, ProviderAdd, ProviderAuthPurpose, ProviderPreset, ProviderReport, ProviderResetOutcome, RouterProvider } from '@/lib/wire.generated';
import { providerAccounts } from '@/lib/provider-accounts';
import { isQuotaSpent } from '@/lib/provider-limits';
import { CircleAlertIcon, CircleCheckIcon, CircleDashedIcon, CircleXIcon } from '@/components/Icons/Icons';

/** The daemon classifies live evidence once; every surface only paints it. */
export function providerAuthState(provider: RouterProvider): ProviderAccount['status']['auth_state'] {
  return provider.status?.auth_state ?? 'unverified';
}

export function isProviderAuthed(provider: RouterProvider): boolean {
  return provider.status?.is_authenticated === true && providerAuthState(provider) !== 'rejected';
}

/** A turn can run here now: signed in, and at least one signed-in account has quota left. */
export function isProviderAvailable(provider: RouterProvider, now: number): boolean {
  if (!isProviderAuthed(provider)) return false;
  const accounts = providerAccounts(provider)
    .filter(({ status }) => status.is_authenticated && status.auth_state !== 'rejected');
  if (accounts.length === 0) return !isQuotaSpent(provider.limits, now);
  return accounts.some((account) =>
    !isQuotaSpent(account.limits ?? (account.is_primary ? provider.limits : null), now));
}

/** Present the explicit router default first without mutating the gateway fleet. */
export function defaultFirstProviders(providers: RouterProvider[]): RouterProvider[] {
  return [
    ...providers.filter((provider) => provider.is_default),
    ...providers.filter((provider) => !provider.is_default),
  ];
}

/**
 * THE VERDICT AS A SHAPE. Four states used to leave here as one dot in four inks
 * — and two of them were the SAME dot: verified and rejected differed by colour
 * alone, which is no difference at all for the twentieth of readers who cannot
 * separate them, and `text-ok` measures 3.0:1 on the light theme's paper. One
 * ring, four interiors: tick, cross, exclamation, dashed outline for a key that
 * has never been checked. The colour agrees with the shape; it no longer carries
 * the fact by itself.
 */
export function providerStatusMark(provider: RouterProvider) {
  switch (providerAuthState(provider)) {
    case 'verified':
      return { Mark: CircleCheckIcon, tone: 'text-ok', label: 'Authentication verified' };
    case 'rejected':
      return { Mark: CircleXIcon, tone: 'text-err', label: 'Authentication rejected' };
    case 'degraded':
      return { Mark: CircleAlertIcon, tone: 'text-warn', label: 'Live check unavailable' };
    case 'signed_out':
    case 'unverified':
      return {
        Mark: CircleDashedIcon,
        tone: 'text-dialog-hint',
        label: provider.status?.is_authenticated ? 'Saved, not verified' : 'Not signed in',
      };
  }
}

/**
 * One line about the sign-in of a provider: what is wrong with it, or who owns it. The
 * daemon owns the secret, so no surface shows a part of it.
 */
export function providerStatusLine(provider: RouterProvider): string {
  const status = provider.status;
  const authState = providerAuthState(provider);
  const limitsMessage = provider.limits?.dynamic?.note ?? provider.limits?.error?.message;
  if (authState === 'rejected') {
    return status?.error ?? limitsMessage ?? 'Provider credentials were rejected.';
  }
  if (authState === 'degraded') {
    return status?.error ?? limitsMessage ?? 'Live check failed; the credential still works.';
  }
  if (!status?.is_authenticated) return status?.detail ?? 'Not signed in';
  if (authState === 'unverified') return 'Saved, not verified';
  return status.detail || 'Signed in';
}

/** The first two quota cells in gateway order. */
export function providerLimitsLine(provider: RouterProvider): string | null {
  const report = provider.limits;
  if (report?.error?.message) return report.error.message;
  const rows = report?.dynamic?.limits;
  if (!rows?.length) return null;
  const text = rows.slice(0, 2)
    .map((row) => row.presentation?.summary_text)
    .filter(Boolean)
    .join(' · ');
  return text || null;
}

/**
 * A banner and WHOSE it is.
 *
 * `providerId` names the provider whose card the message belongs INSIDE: the
 * status of a provider is part of that provider, never a line floating above
 * the list. `null` is fleet-wide — a reload that failed, presets that could not
 * be read, a provider that no longer exists.
 */
export interface ProviderMessage {
  text: string;
  providerId: string | null;
}

/**
 * The part of a message that has nowhere else to live: fleet-wide, or scoped to
 * a provider these rows do not contain (an add that failed, a provider that was
 * just removed). Everything else is painted by `ProviderNotice` inside its own
 * provider card, so nothing is ever silently swallowed.
 */
export function unscopedMessage(
  message: ProviderMessage | null,
  providers: RouterProvider[] | null,
): ProviderMessage | null {
  if (!message) return null;
  if (message.providerId === null) return message;
  return (providers ?? []).some((row) => row.id === message.providerId) ? null : message;
}

export interface ProviderFleet {
  providers: RouterProvider[] | null;
  /** Patch one row in place (a live status re-check) without a refetch. */
  setProviders: (update: (rows: RouterProvider[] | null) => RouterProvider[] | null) => void;
  err: ProviderMessage | null;
  note: ProviderMessage | null;
  /**
   * Surface a caller-side failure (a model pick, say) in the same banner.
   * `providerId` scopes it to that provider's own card; omitting it makes the
   * message the fleet's.
   */
  setErr: (text: string | null, providerId?: string | null) => void;
  setNote: (text: string | null, providerId?: string | null) => void;
  /**
   * `auth:<id>` · `remove:<id>` · `status:<id>` · `default:<id>` ·
   * `fallback:<id>` · `auth:complete` · `reload`.
   */
  pending: string | null;
  setPending: (value: string | null) => void;
  reload: (signal?: AbortSignal, opts?: { force?: boolean }) => Promise<void>;
  refresh: () => Promise<void>;
}

export interface ProviderAuth extends ProviderFleet {
  flow: AuthFlow | null;
  redirectUrl: string;
  setRedirectUrl: (value: string) => void;
  apiKey: string;
  setApiKey: (value: string) => void;
  /** Values of the flow's extra `fields`, by field id. */
  fieldValues: Record<string, string>;
  setFieldValue: (id: string, value: string) => void;
  /**
   * `purpose` `console` starts the Alibaba Cloud sign-in that reads a plan quota.
   * `account` signs in that account the person chose; without it, the primary.
   */
  signIn: (provider: RouterProvider, purpose?: ProviderAuthPurpose['purpose'], account?: ProviderAccount) => Promise<void>;
  /** Add an account with a label; it starts signed out. Throws what the gateway refused. */
  addAccount: (provider: RouterProvider, label: string) => Promise<void>;
  /** Sign one account out. Throws what the gateway refused. */
  signOutAccount: (provider: RouterProvider, account: ProviderAccount) => Promise<void>;
  /** The live limits of one account. */
  accountLimits: (provider: RouterProvider, account: ProviderAccount) => Promise<ProviderReport>;
  /** End the Alibaba Cloud sign-in of an Alibaba plan. Its API key stays. */
  disconnectConsole: (provider: RouterProvider) => Promise<void>;
  recheck: (providerId: string) => Promise<void>;
  resetLimits: (providerId: string, accountId: string) => Promise<ProviderResetOutcome['outcome']>;
  hasPendingReset: (providerId: string, accountId: string) => boolean;
  finishPkce: () => Promise<void>;
  finishApiKey: () => Promise<void>;
  cancelFlow: () => Promise<void>;
  /** A sign-in that waits for the person: same account as `label`, or a new one. */
  sameAccount: { flow: AuthFlow; label: string } | null;
  /** Send the person's answer; `null` forgets the sign-in. */
  answerSameAccount: (answer: 'same' | 'new' | null) => Promise<void>;
  openSignInPage: () => void;
  /**
   * Presets this machine can still add. `null` means nobody has asked the
   * gateway yet; an empty array is the daemon's answer that there is nothing
   * left to configure, and the picker must not exist at all.
   */
  presets: ProviderPreset[] | null;
  loadPresets: () => Promise<void>;
  addProvider: (preset: Pick<ProviderPreset, 'id' | 'label' | 'auth_kind'>, baseUrl?: string, custom?: Pick<ProviderAdd, 'api_style' | 'models'>) => Promise<void>;
  removeProvider: (provider: RouterProvider) => Promise<void>;
  /**
   * Whether the gateway uses simplified thinking modes. It chooses the list of the
   * thinking-default menu. `null` means that the gateway has not answered yet.
   */
  simplifiedThinking: boolean | null;
  /**
   * Set the default thinking of sessions on this provider. A null `value` removes
   * it. The session footer changes only its own session.
   */
  setThinking: (provider: RouterProvider, setting: ThinkingSetting, value: string | null) => Promise<void>;
}

/**
 * What adding this preset will ask for next, in the user's words.
 *
 * A local runtime says only what it is. The address it listens on is the very
 * question the next step asks, and carrying it here put a URL in the middle of
 * a list of plain sentences; the field that wants it still offers it as its
 * default.
 */
export function presetHint(preset: ProviderPreset): string {
  if (preset.is_local) return 'Local runtime';
  if (preset.auth_kind === 'oauth') return 'Sign in';
  return 'API key';
}

/** The simplified thinking levels, lightest first. */
export const THINKING_LEVELS = ['quick', 'balanced', 'deep'] as const;

/** The session setting that a provider's thinking default fills. */
export type ThinkingSetting = 'reasoning_level' | 'reasoning_effort';

/**
 * What the thinking-default menu of `provider` lists, as the TUI does. Simplified
 * thinking modes list `reasoning_level`. With them off, a provider whose models
 * offer exact rungs lists those rungs through `reasoning_effort`.
 */
export function providerThinkingChoices(
  provider: RouterProvider,
  simplified: boolean | null | undefined,
): { setting: ThinkingSetting; choices: readonly string[]; current: string | null } {
  const rungs = [
    ...new Set((provider.model_details ?? []).flatMap((model) => model.reasoning_effort_options ?? [])),
  ];
  if (simplified === false && rungs.length > 0)
    return { setting: 'reasoning_effort', choices: rungs, current: provider.reasoning_effort ?? null };
  return { setting: 'reasoning_level', choices: THINKING_LEVELS, current: provider.reasoning_level ?? null };
}
