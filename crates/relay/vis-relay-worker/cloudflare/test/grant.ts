/** Independent WebCrypto encoder for grants already held by gateways. */
export async function seal(
  secret: string,
  grant: {
    deviceToken: string;
    platform: string;
    environment: string;
    expiresAt: number;
  },
) {
  const encode = (s: string) => new TextEncoder().encode(s);
  const key = await crypto.subtle.importKey(
    'raw',
    await crypto.subtle.digest('SHA-256', encode(secret)),
    'AES-GCM',
    false,
    ['encrypt'],
  );
  const iv = crypto.getRandomValues(new Uint8Array(12));
  const body = JSON.stringify({
    t: grant.deviceToken,
    p: grant.platform,
    e: grant.environment,
    x: grant.expiresAt,
  });
  const sealed = await crypto.subtle.encrypt(
    { name: 'AES-GCM', iv, additionalData: encode('vis-companion-relay/grant/v1') },
    key,
    encode(body),
  );
  return `vg1.${Buffer.concat([iv, new Uint8Array(sealed)]).toString('base64url')}`;
}
