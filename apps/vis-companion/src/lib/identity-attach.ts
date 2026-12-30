import { attachmentLimits } from './attachments';
import { addToDraft, draftMessageKey, flushDraftMessages } from './draft-messages';
import { GatewayClient } from './gateway';
import { normalizeBase } from './gateway-base';
import type { Attach } from './identity-council';
import { PEOPLE_SETTINGS_HASH } from './identity-link';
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

/** The reload replaces the enrollment root with the ordinary Companion. */
async function openCompanion(hash: string, { replace = false, signal }: { replace?: boolean; signal?: AbortSignal } = {}): Promise<void> {
  const known = (await loadConnections()).some(({ url }) => normalizeBase(url) === location.origin);
  signal?.throwIfAborted();
  if (!known) await upsertConnection({ url: location.origin, label: location.host });
  signal?.throwIfAborted();
  if (replace) history.replaceState(history.state, '', hash);
  else location.hash = hash;
  location.reload();
}

export const openSessions = () => openCompanion('#/');
export const openPeopleSettings = (signal?: AbortSignal) => openCompanion(PEOPLE_SETTINGS_HASH, { replace: true, signal });

/** The local signer of an activated gateway. An ordinary gateway does not have it. */
export async function loadSigner(): Promise<WebAssembly.Module> {
  const response = await fetch('/v1/identity/signer');
  if (!response.ok) throw new Error('This gateway has no local signer');
  return WebAssembly.compile(await response.arrayBuffer());
}
