import { createHash } from 'node:crypto';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { prepareEnrollment, type VerifiedOffer } from './enrollment';
import { parsePairing } from './pairing';

const gatewayId = new Uint8Array(32).fill(7);
const pin = createHash('sha256').update(gatewayId).digest('hex');
const nonce = 'ab'.repeat(32);
const consent = { enroll: true, storeLocally: true };

function offer(mode: VerifiedOffer['mode'] = 'person') {
  return {
    scan: `vis://invite/${mode}/${pin}#${nonce}`,
    gatewayId, mode, inviter: 'Alice', machine: 'Studio', expiresAt: Date.now() + 60_000,
    active: () => true,
    begin: vi.fn<VerifiedOffer['begin']>(async () => mode === 'device' ? { mode } : {
      mode, document: Uint8Array.of(1), humanProof: Uint8Array.of(2), clientProof: Uint8Array.of(3),
    }),
  };
}

afterEach(() => vi.restoreAllMocks());

describe('private enrollment entry', () => {
  it('discards the QR when channel freshness is lost during sleep', async () => {
    vi.spyOn(Date, 'now').mockReturnValue(100_000);
    vi.spyOn(performance, 'now').mockReturnValue(5);
    const remote = { ...offer(), active: vi.fn(() => true) };
    const prompt = await prepareEnrollment(remote.scan, 'person', remote);
    expect(await prompt!.join(consent)).toBe(true);
    remote.active.mockReturnValue(false);
    expect(prompt!.pendingQr()).toBeNull();
    remote.active.mockReturnValue(true);
    expect(prompt!.pendingQr()).toBeNull();
  });

  it('expires the return QR even when the wall clock stalls', async () => {
    vi.spyOn(Date, 'now').mockReturnValue(100_000);
    const clock = vi.spyOn(performance, 'now').mockReturnValue(5);
    const remote = offer();
    const prompt = await prepareEnrollment(remote.scan, 'person', remote);
    expect(await prompt!.join(consent)).toBe(true);
    expect(prompt!.pendingQr()).not.toBeNull();
    clock.mockReturnValue(60_005);
    expect(prompt!.pendingQr()).toBeNull();
  });

  it.each(['person', 'device'] as const)('keeps %s invitations separate from ordinary pairing', async mode => {
    const remote = offer(mode);
    expect(parsePairing(remote.scan)).toBeNull();
    const prompt = await prepareEnrollment(remote.scan, mode, remote);
    expect(prompt).toMatchObject({ mode, inviter: 'Alice', machine: 'Studio' });
    expect(JSON.stringify(prompt)).not.toContain(nonce);
    expect(prompt!.pendingQr()).toBeNull();
    expect(await prompt!.join({ ...consent, enroll: false })).toBe(false);
    expect(await prompt!.join({ ...consent, storeLocally: false })).toBe(false);
    expect(remote.begin).not.toHaveBeenCalled();
    expect(await Promise.all([prompt!.join(consent), prompt!.join(consent)])).toEqual([true, false]);
    expect(remote.begin).toHaveBeenCalledTimes(1);
    if (mode === 'person') {
      expect(prompt!.pendingQr()).toMatch(/^vis:\/\/applicant#[a-f0-9]{64}$/);
      expect(parsePairing(prompt!.pendingQr()!)).toBeNull();
      expect(JSON.stringify(prompt)).not.toContain('applicant');
      vi.spyOn(Date, 'now').mockReturnValue(remote.expiresAt);
    }
    expect(prompt!.pendingQr()).toBeNull();
  });

  it('rejects mismatched acknowledgments and suppresses late replies after dismissal', async () => {
    const remote = offer();
    remote.begin.mockResolvedValueOnce({ mode: 'device' });
    const wrong = await prepareEnrollment(remote.scan, 'person', remote);
    expect(await wrong!.join(consent)).toBe(false);
    expect(wrong!.pendingQr()).toBeNull();
    const late = await prepareEnrollment(remote.scan, 'person', remote);
    const request = late!.join(consent);
    late!.dismiss();
    expect(await request).toBe(false);
    expect(late!.pendingQr()).toBeNull();
  });

  it('leaves legacy QR and bare addresses to the current Vis parser', async () => {
    const remote = offer();
    const url = 'http://localhost:7890';
    const link = `vis://gateway?url=${encodeURIComponent(url)}&token=example`;
    expect(parsePairing(link)).toEqual({ url, token: 'example', label: 'localhost:7890' });
    expect(parsePairing(url)).toEqual({ url, label: 'localhost:7890' });
    for (const scan of [url, link]) {
      expect(await prepareEnrollment(scan, 'person', { ...remote, scan })).toBeNull();
    }
    expect(remote.begin).not.toHaveBeenCalled();
  });

  it('rejects a different action, offer, gateway or noncanonical payload', async () => {
    const remote = offer();
    const { scan } = remote;
    expect(await prepareEnrollment(scan, 'device', remote)).toBeNull();
    expect(await prepareEnrollment(scan, 'person', { ...remote, mode: 'device' })).toBeNull();
    expect(await prepareEnrollment(scan, 'person', { ...remote, gatewayId: new Uint8Array(32) })).toBeNull();
    expect(await prepareEnrollment(scan.replace(nonce, 'ef'.repeat(32)), 'person', remote)).toBeNull();
    for (const bad of [scan + '?token=x', scan + '\n', scan.slice(0, -1), scan.replace('#', '%23'), scan.toUpperCase()]) {
      expect(await prepareEnrollment(bad, 'person', { ...remote, scan: bad })).toBeNull();
    }
    expect(remote.begin).not.toHaveBeenCalled();
  });

  it('does not enroll on dismissal or expiry during consent', async () => {
    const remote = offer();
    const dismissed = await prepareEnrollment(remote.scan, 'person', remote);
    dismissed!.dismiss();
    expect(await dismissed!.join(consent)).toBe(false);
    const pending = await prepareEnrollment(remote.scan, 'person', remote);
    vi.spyOn(Date, 'now').mockReturnValue(remote.expiresAt);
    expect(await pending!.join(consent)).toBe(false);
    expect(await prepareEnrollment(remote.scan, 'person', remote)).toBeNull();
    expect(remote.begin).not.toHaveBeenCalled();
  });

  it('never retries a failed submission or returns its error to the prompt', async () => {
    const remote = offer();
    remote.begin.mockRejectedValue(new Error(remote.scan));
    const prompt = await prepareEnrollment(remote.scan, 'person', remote);
    expect(await prompt!.join(consent)).toBe(false);
    expect(await prompt!.join(consent)).toBe(false);
    expect(remote.begin).toHaveBeenCalledTimes(1);
  });
});
