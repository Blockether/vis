/** The address of the signed-in page. It carries no link and no secret. */
export const IDENTITY_HASH = '#/identity';

const known = /^vis:\/\/(?:owner|invite\/person)\/[0-9a-f]{64}#[0-9a-f]{64}$/;

/** The owner link or invitation in a browser link or in its plain form, or null. */
export function identityLink(text: string): string | null {
  const encoded = /^(?:https?:\/\/[^/?#]+\/?)?#\/identity\?invite=([^&]+)$/.exec(text)?.[1];
  let link = text;
  try {
    if (encoded) link = decodeURIComponent(encoded);
  } catch {
    return null;
  }
  return known.test(link) ? link : null;
}

/**
 * Take the link out of the address bar before anything renders, so the secret never
 * stays in the address or in this history entry.
 */
export function takeIdentityLink(win: Pick<Window, 'location' | 'history'> = window): string | null {
  const { hash, pathname, search } = win.location;
  if (!hash.startsWith(`${IDENTITY_HASH}?`)) return null;
  win.history.replaceState(win.history.state, '', `${pathname}${search}${IDENTITY_HASH}`);
  return identityLink(hash);
}
