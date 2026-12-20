// Private Companion entry only. Never fall back to a gateway URL or a bearer.
// A scan is not proof of identity, membership, or permission to browse the host.
type Mode = 'person' | 'device';

// The caller authenticates the remote gateway and verifies the offer on that
// connection. No route, label, expiry, or storage choice comes from the QR.
export interface VerifiedOffer {
  readonly scan: string;
  readonly gatewayId: Uint8Array;
  readonly mode: Mode;
  readonly inviter: string;
  readonly machine: string;
  readonly expiresAt: number;
  // Bound to the verified offer and connection. The gateway consumes it once.
  begin(): Promise<void>;
}

export interface EnrollmentPrompt {
  readonly mode: Mode;
  readonly inviter: string;
  readonly machine: string;
  dismiss(): void;
  join(consent: { enroll: boolean; storeLocally: boolean }): Promise<boolean>;
}

// Match Invitation::issue byte for byte. Do not normalize whitespace, escapes,
// fragments, or case. A different mode requires a different user action.
export async function prepareEnrollment(
  scan: string,
  action: Mode,
  offer: VerifiedOffer,
): Promise<EnrollmentPrompt | null> {
  const match = /^vis:\/\/invite\/(person|device)\/([0-9a-f]{64})#[0-9a-f]{64}$/.exec(scan);
  if (!match || offer.scan !== scan || match[1] !== action || offer.mode !== action || offer.gatewayId.length !== 32) return null;
  const { inviter, machine, expiresAt } = offer;
  const begin = offer.begin.bind(offer);
  if (!inviter.trim() || !machine.trim() || !Number.isSafeInteger(expiresAt)) return null;
  const digest = await crypto.subtle.digest('SHA-256', new Uint8Array(offer.gatewayId));
  const pin = Array.from(new Uint8Array(digest), byte => byte.toString(16).padStart(2, '0')).join('');
  if (pin !== match[2] || Date.now() >= expiresAt) return null;

  let open = true;
  return Object.freeze({
    mode: action,
    inviter,
    machine,
    dismiss() { open = false; },
    async join({ enroll, storeLocally }: { enroll: boolean; storeLocally: boolean }) {
      if (!open || enroll !== true || storeLocally !== true) return false;
      open = false;
      if (Date.now() >= expiresAt) return false;
      // Success means submission only. Approval and access are separate.
      try {
        await begin();
        return true;
      } catch {
        return false;
      }
    },
  });
}
