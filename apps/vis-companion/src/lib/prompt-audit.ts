/**
 * The prompt audit: every part of the system prompt of each variant, with its owner and
 * its tokens, the baseline that a person accepted, and the decisions about it. The gateway
 * answers the whole state (`GET /v1/sessions/:sid/prompt-audit`); this module holds its
 * types and the pure reads that the popup needs, so those can be tested without a screen.
 */

export const PROMPT_AUDIT_VERDICTS = ['keep', 'rewrite', 'move', 'question'] as const;
export type PromptAuditVerdict = (typeof PROMPT_AUDIT_VERDICTS)[number];

/** The roles of a variant, as `prompt_audit_variant` names them. */
export const PROMPT_AUDIT_AUDIENCES = ['leader', 'subagent'] as const;
export type PromptAuditAudience = (typeof PROMPT_AUDIT_AUDIENCES)[number];

/** How a part stands to the audited baseline: `new` and `changed` are what a person reads. */
export type PromptAuditStatus = 'new' | 'changed' | 'same';

/** One part of one system message. `key` is `owner | label`, so a part keeps it when another moves. */
export interface PromptAuditPart {
  key: string;
  message: string;
  owner: string;
  label: string;
  tokens: number;
  chars: number;
  digest: string;
  content: string;
  path?: string;
  audience?: PromptAuditAudience;
  status: PromptAuditStatus;
}

/** The tokens of one owner in one variant. The gateway sends these largest first. */
export interface PromptAuditOwner {
  owner: string;
  tokens: number;
}

/** One system prompt: a runtime, a role and the interactive flag. */
export interface PromptAuditVariant {
  variant: string;
  runtime: string;
  audience: PromptAuditAudience;
  interactive: boolean;
  tokens: number;
  chars: number;
  digest: string;
  /** How the gateway counted: the provider's count, or its own estimate. */
  token_source: 'provider' | 'estimate';
  /** When a person last accepted this variant as audited; null before the first accept. */
  baseline_at: number | null;
  by_owner: PromptAuditOwner[];
  parts: PromptAuditPart[];
  /** Keys that the baseline holds and the prompt no longer has. */
  removed: string[];
}

/** One decision about one part. `stale` says that the part changed after it was made. */
export interface PromptAuditDecision {
  id: string;
  at: number;
  by: 'human' | 'agent';
  key: string;
  variant: string;
  digest: string;
  verdict: PromptAuditVerdict;
  note: string;
  /** The note or the commit that closed it; null while it is open. */
  resolved: string | null;
  stale: boolean;
}

export interface PromptAuditState {
  root: string;
  verdicts: PromptAuditVerdict[];
  variants: PromptAuditVariant[];
  decisions: PromptAuditDecision[];
  /** Unresolved decisions. */
  open: number;
  /** The session that talks about this audit, once route 5 made it. */
  auditor: { session_id: string } | null;
}

export type PromptAuditFilter = { status: PromptAuditStatus | 'all'; text: string };

export const OWNER_KINDS = ['vis', 'runtime', 'extension', 'project', 'session', 'other'] as const;
export type OwnerKind = (typeof OWNER_KINDS)[number];

/** The family of an owner: the word before its `:`. An unknown family is `other`. */
export function ownerKind(owner: string): OwnerKind {
  const kind = owner.split(':')[0];
  return (OWNER_KINDS as readonly string[]).includes(kind) ? (kind as OwnerKind) : 'other';
}

/**
 * The mark of one owner family in the token bar and in its rows. Theme tokens only, and one
 * colour per family: the page the person decides on is read by these five bands.
 */
export const OWNER_TONE: Record<OwnerKind, string> = {
  vis: 'bg-accent',
  runtime: 'bg-code-syntax-number',
  extension: 'bg-code-syntax-special',
  project: 'bg-code-success',
  session: 'bg-footer-warning',
  other: 'bg-code-syntax-keyword',
};

export function ownerName(owner: string): string {
  const kind = ownerKind(owner);
  return kind === 'vis' ? 'Vis' : kind;
}

export function formatTokens(tokens: number): string {
  return tokens.toLocaleString('en-US');
}

/**
 * The day of a ledger row. The gateway writes Unix SECONDS (the format that the old
 * extension wrote), so a millisecond value would land in the year 58917 here.
 */
export function day(at: number): string {
  return new Date(at * 1000).toLocaleDateString('en-GB');
}

/** A part is audited once a person accepted the variant it belongs to. */
export function auditedLabel(variant: PromptAuditVariant): string {
  return variant.baseline_at === null
    ? 'not audited'
    : `audited ${new Date(variant.baseline_at * 1000).toLocaleDateString('en-GB')}`;
}

/**
 * Parts of one message and one owner that stand next to each other are one section of the
 * prompt, so the list reads as the prompt does and not as a table of rows.
 */
export interface PromptAuditGroup {
  message: string;
  owner: string;
  tokens: number;
  parts: PromptAuditPart[];
}

export function groupParts(parts: readonly PromptAuditPart[]): PromptAuditGroup[] {
  const groups: PromptAuditGroup[] = [];
  for (const part of parts) {
    const last = groups[groups.length - 1];
    if (last && last.message === part.message && last.owner === part.owner) {
      last.parts.push(part);
      last.tokens += part.tokens;
    } else {
      groups.push({ message: part.message, owner: part.owner, tokens: part.tokens, parts: [part] });
    }
  }
  return groups;
}

/** How many parts of the variant are new, changed and same. */
export function statusTally(parts: readonly PromptAuditPart[]): Record<PromptAuditStatus, number> {
  const tally: Record<PromptAuditStatus, number> = { new: 0, changed: 0, same: 0 };
  for (const part of parts) tally[part.status] += 1;
  return tally;
}

export function filterParts(
  parts: readonly PromptAuditPart[],
  filter: PromptAuditFilter,
): PromptAuditPart[] {
  const text = filter.text.trim().toLowerCase();
  return parts.filter((part) => {
    if (filter.status !== 'all' && part.status !== filter.status) return false;
    if (!text) return true;
    return [part.label, part.owner, part.key, part.path ?? ''].some((field) =>
      field.toLowerCase().includes(text),
    );
  });
}

/** The runtimes of the audit, in the order the gateway sent them: the session's own first. */
export function runtimesOf(variants: readonly PromptAuditVariant[]): string[] {
  return [...new Set(variants.map((variant) => variant.runtime))];
}

/** The roles of the audit: `leader` then `subagent`. */
export function audiencesOf(variants: readonly PromptAuditVariant[]): PromptAuditAudience[] {
  return [...new Set(variants.map((variant) => variant.audience))];
}

/** The variant of a runtime and a role, or the first one when this pair is absent. */
export function pickVariant(
  variants: readonly PromptAuditVariant[],
  runtime: string,
  audience: string,
): PromptAuditVariant | undefined {
  return (
    variants.find((variant) => variant.runtime === runtime && variant.audience === audience) ??
    variants[0]
  );
}

/** The decisions that still wait for the agent: the open ones, newest first. */
export function openDecisions(decisions: readonly PromptAuditDecision[]): PromptAuditDecision[] {
  return decisions.filter((decision) => decision.resolved === null);
}

/** The open decisions about one part of one variant. */
export function decisionsAbout(
  decisions: readonly PromptAuditDecision[],
  key: string,
  variant: string,
): PromptAuditDecision[] {
  return decisions.filter(
    (decision) => decision.key === key && decision.variant === variant && decision.resolved === null,
  );
}

/**
 * The ids that "send to session" carries: the chosen ones, or every open one. A stale decision
 * still goes — the agent reads the flag and the text as it stands now.
 */
export function sendIds(
  decisions: readonly PromptAuditDecision[],
  chosen: ReadonlySet<string>,
): string[] {
  const open = openDecisions(decisions);
  const picked = chosen.size ? open.filter((decision) => chosen.has(decision.id)) : open;
  return picked.map((decision) => decision.id);
}

/**
 * One request to the gateway, reported as its message. It lives beside the audit because
 * both the popup and its talk pane re-read their state after every step, and a `try` inside
 * a component ships that component without the React Compiler's memoization.
 */
export async function attemptStep(step: () => Promise<unknown>): Promise<string | null> {
  try {
    await step();
    return null;
  } catch (cause) {
    return (cause as Error).message;
  }
}

/** The value that the person picked, when the audit still lists it, else the first one. */
export function pickedOrFirst(picked: string | undefined, all: readonly string[]): string {
  return picked && all.includes(picked) ? picked : (all[0] ?? '');
}

/** The auditor session: the one this popup made, else the one the audit names. */
export function auditorRoom(made: string | null, state: PromptAuditState | null): string | null {
  return made ?? state?.auditor?.session_id ?? null;
}

/** What the popup says after the gateway queued the changes. */
export function sentNotice(count: number): string {
  return count === 1 ? 'Sent 1 change to the session.' : `Sent ${count} changes to the session.`;
}

/** The start of one step against the gateway: the props it sets and the note it ends on. */
export type AuditStep = {
  action: () => Promise<unknown>;
  /** The note of a step that passed. */
  done: string;
  /** The busy flag, set both ways: a failing step frees the buttons too. */
  busy: (on: boolean) => void;
  error: (said: string | null) => void;
  notice: (said: string | null) => void;
  /** Re-reads the audit after the step, passing or failing. */
  reload: () => Promise<unknown>;
};

/**
 * One step against the gateway: busy on, the call, busy off on either path, the state read
 * again, and the note of what happened.
 */
export async function runAuditStep({ action, done, busy, error, notice, reload }: AuditStep): Promise<void> {
  busy(true);
  error(null);
  notice(null);
  let said: string | null = null;
  try {
    await action();
  } catch (cause) {
    said = (cause as Error).message;
  } finally {
    busy(false);
  }
  await attemptStep(reload);
  error(said);
  notice(said ? null : done);
}
