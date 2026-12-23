import { attachmentLimits } from './attachments';
import { addToDraft, draftMessageKey, flushDraftMessages } from './draft-messages';
import { GatewayClient, normalizeBase } from './gateway';
import type { Attach } from './identity-council';
import { IDENTITY_HASH } from './identity-link';
import { sessionHash } from './router';
import { loadConnections, upsertConnection } from './storage';

/**
 * Put the copy in the ordinary draft and open that session. The reload starts a new
 * root, so the signed-in page and the paired fleet never share one.
 */
export const attachToSession: Attach = async (session, file) => {
  const conn = (await loadConnections()).find(({ url }) => normalizeBase(url) === location.origin);
  // Another address could be another gateway, so never guess.
  if (!conn) throw new Error('This browser is not paired with this gateway');
  const client = new GatewayClient(conn);
  const limits = attachmentLimits((await client.capabilities()).features?.attachments);
  if (!limits) throw new Error('This gateway takes no attachments');
  const result = await addToDraft(draftMessageKey(client.base, session), file, limits.maxFiles);
  if (result === 'full') return result;
  await flushDraftMessages();
  location.hash = sessionHash(session, conn.id);
  location.reload();
  return result;
};

/** Open the ordinary Companion with this gateway in it. The reload starts a new root. */
export async function openSessions(): Promise<void> {
  const known = (await loadConnections()).some(({ url }) => normalizeBase(url) === location.origin);
  if (!known) await upsertConnection({ url: location.origin, label: location.host });
  location.hash = '#/';
  location.reload();
}

/** Open the signed-in page of this gateway. The reload starts a new root. */
export function openPeople(): void {
  location.hash = IDENTITY_HASH;
  location.reload();
}

/** The local signer of an activated gateway. An ordinary gateway does not have it. */
export async function loadSigner(): Promise<WebAssembly.Module> {
  const response = await fetch('/v1/identity/signer');
  if (!response.ok) throw new Error('This gateway has no local signer');
  return WebAssembly.compile(await response.arrayBuffer());
}
