// Private Companion entry only. Never fall back to a gateway URL or a bearer.
// A scan is not proof of identity, membership, or permission to browse the host.
type Mode = 'person' | 'device';

// Only the trusted local signer supplies these bytes, never the remote peer.
// Resolve after the pinned gateway acknowledges this exact pending application.
type Submission = { mode: 'device' } | {
  mode: 'person';
  document: Uint8Array;
  humanProof: Uint8Array;
  clientProof: Uint8Array;
};

function hex(bytes: ArrayBuffer): string {
  return Array.from(new Uint8Array(bytes), byte => byte.toString(16).padStart(2, '0')).join('');
}

// Same byte order and domain as invitation::admission::return_qr.
export async function returnQr(sent: Extract<Submission, { mode: 'person' }>): Promise<string> {
  const prefix = new TextEncoder().encode('vis:admission:return\0');
  const bytes = new Uint8Array(prefix.length + 3 * 32);
  bytes.set(prefix);
  const parts = [sent.document, sent.humanProof, sent.clientProof];
  const hashes = await Promise.all(parts.map(part => {
    if (!(part instanceof Uint8Array) || !part.length) throw new Error('Missing local proof');
    return crypto.subtle.digest('SHA-256', new Uint8Array(part));
  }));
  hashes.forEach((hash, i) => bytes.set(new Uint8Array(hash), prefix.length + i * 32));
  return `vis://applicant#${hex(await crypto.subtle.digest('SHA-256', bytes))}`;
}

// The caller authenticates the remote gateway and verifies the offer on that
// connection. No route, label, expiry, or storage choice comes from the QR.
export interface VerifiedOffer {
  readonly scan: string;
  readonly gatewayId: Uint8Array;
  readonly mode: Mode;
  readonly inviter: string;
  readonly machine: string;
  readonly expiresAt: number;
  // Trusted channel lease for this exact offer and pending application.
  // Invalidate permanently on suspension, disconnect or uncertain elapsed time.
  // Browser clocks alone cannot measure sleep. Never infer this from a QR.
  active(): boolean;
  // Bound to the verified offer and connection. The gateway consumes it once.
  begin(current: () => boolean): Promise<Submission>;
}

export interface EnrollmentPrompt {
  readonly mode: Mode;
  readonly inviter: string;
  readonly machine: string;
  readonly expiresAt: number;
  readonly existingIdentity?: boolean;
  readonly uncertainJoin?: boolean;
  readonly displayName?: string;
  dismiss(): void;
  pendingQr(): string | null;
  join(consent: { enroll: boolean; storeLocally: boolean; displayName?: string | null }): Promise<boolean>;
}

const invitationPattern = /^vis:\/\/invite\/(person|device)\/([0-9a-f]{64})#[0-9a-f]{64}$/;

// Classification only. The channel still has to verify this exact scan.
export function isPersonInvitation(scan: string) {
  return invitationPattern.exec(scan)?.[1] === 'person';
}

// Match Invitation::issue byte for byte. Do not normalize whitespace, escapes,
// fragments, or case. A different mode requires a different user action.
export async function prepareEnrollment(
  scan: string,
  action: Mode,
  offer: VerifiedOffer,
  existingIdentity = false,
): Promise<EnrollmentPrompt | null> {
  const match = invitationPattern.exec(scan);
  if (!match || offer.scan !== scan || match[1] !== action || offer.mode !== action || offer.gatewayId.length !== 32) return null;
  const { inviter, machine, expiresAt } = offer;
  const begin = offer.begin.bind(offer);
  const active = offer.active.bind(offer);
  const clock = performance.now();
  const start = Date.now();
  let dismissed = false;
  function current() {
    const now = Date.now();
    const elapsed = performance.now() - clock;
    if (now < start || now >= expiresAt || elapsed < 0 || elapsed >= expiresAt - start) dismissed = true;
    try {
      if (!dismissed && active() !== true) dismissed = true;
    } catch {
      dismissed = true;
    }
    return !dismissed;
  }
  if (!inviter.trim() || !machine.trim() || !Number.isSafeInteger(expiresAt)) return null;
  const digest = await crypto.subtle.digest('SHA-256', new Uint8Array(offer.gatewayId));
  const pin = hex(digest);
  if (pin !== match[2] || expiresAt - start > 60_000 || !current()) return null;

  let open = true;
  let qr: string | null = null;
  return Object.freeze({
    mode: action,
    existingIdentity,
    inviter,
    machine,
    expiresAt,
    dismiss() {
      open = false;
      dismissed = true;
      qr = null;
    },
    pendingQr() {
      if (!current()) qr = null;
      return qr;
    },
    async join({ enroll, storeLocally }: { enroll: boolean; storeLocally: boolean }) {
      if (!open || enroll !== true || storeLocally !== !existingIdentity) return false;
      open = false;
      if (!current()) return false;
      // Success means submission only. Approval and access are separate.
      try {
        const sent = await begin(current);
        if (sent.mode !== action || !current()) return false;
        const result = sent.mode === 'person' ? await returnQr(sent) : null;
        if (!current()) return false;
        qr = result;
        return true;
      } catch {
        return false;
      }
    },
  });
}
