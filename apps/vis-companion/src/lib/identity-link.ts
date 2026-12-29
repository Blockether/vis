import { reachOf } from './endpoints';
import { isPersonInvitation } from './enrollment';
/** The address of the signed-in page. It carries no link and no secret. */
export const IDENTITY_HASH = '#/identity';
export const PEOPLE_SETTINGS_HASH = '#/settings/people';

const known = /^vis:\/\/(?:owner|invite\/person)\/[0-9a-f]{64}#[0-9a-f]{64}$/;

const device = /^(?:https?:\/\/[^/?#]+\/?)?#\/identity\?device=([0-9a-f]{64})$/;

/** The one-time secret in a link that adds a device of the owner, or null. */
export function deviceSecret(text: string): string | null {
  return device.exec(text)?.[1] ?? null;
}

/** Does the link open another address than this page? Its secret must not go to this gateway. */
export function isElsewhere(text: string, origin: string): boolean {
  return /^https?:/.test(text) && new URL(text).origin !== origin;
}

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
  return deviceSecret(hash) ? hash : identityLink(hash);
}

/** One address of a one-time code. Without HTTPS it has no link: a browser would not make keys there. */
export type CodePage = { address: string; link: string | null; modules: boolean[] };

/** The owner picks by address, so the link must open exactly that address. */
export function isCodePage({ address, link, modules }: CodePage, kind: 'invite' | 'device'): boolean {
  if (link === null) return true;
  if (!link.startsWith(`${address}/#/identity?${kind}=`)) return false;
  if (!/^https:\/\/[^/?#]+$/.test(address) && reachOf(address) !== 'loopback') return false;
  const isKnown = kind === 'device' ? deviceSecret(link) !== null : isPersonInvitation(identityLink(link) ?? '');
  const width = Math.sqrt(modules.length);
  return isKnown && width >= 21 && width <= 177 && (width - 21) % 4 === 0 && modules.every(bit => typeof bit === 'boolean');
}
