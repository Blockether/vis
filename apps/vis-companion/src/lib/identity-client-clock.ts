// A sample belongs to one identity reply. It is not a clock offset.
export type GatewayTime = { readonly at: number; elapsed(): number };
export const IDENTITY_TTL_MS = 60_000;

export function captureGatewayTime() {
  const start = Date.now();
  const tick = performance.now();
  let wall = start;
  let mono = tick;
  let lost = false;
  return (header: string | null, work: string | null = null): GatewayTime | null => {
    if (!header || !/^[1-9][0-9]{0,15}$/.test(header)) return null;
    const at = Number(header);
    // Only the measured processing interval precedes the sample for certain.
    // Never deduct more than the elapsed request, even with coarse timers.
    const duration = work && /^[0-9]{1,6}$/.test(work) ? Number(work) : 0;
    const credit = Math.max(0, Math.min(duration, performance.now() - tick, IDENTITY_TTL_MS));
    if (!Number.isSafeInteger(at)) return null;
    return {
      at,
      elapsed() {
        const now = Date.now();
        const next = performance.now();
        lost ||= !Number.isFinite(now) || !Number.isFinite(next) || now < wall || next < mono;
        wall = now;
        mono = next;
        // Charge transit and all later waits, but not server processing twice.
        // Keep the wall-clock guard for browsers whose monotonic clock pauses in sleep.
        return lost ? Infinity : Math.max(next - tick, now - start) - credit;
      },
    };
  };
}

/** Validate an absolute gateway expiry and return the (possibly exhausted) local budget. */
export function gatewayWindow(time: GatewayTime | null, expiry: number): (() => number) | null {
  if (!time || !Number.isSafeInteger(expiry)) return null;
  const lifetime = expiry - time.at;
  if (lifetime <= 0 || lifetime > IDENTITY_TTL_MS) return null;
  return () => lifetime - time.elapsed();
}
