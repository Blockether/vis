type Request = (project: string, action:
  | { prepare: { path: string; selection: string } }
  | { redeem: { ticket: string; selection: string } }
) => Promise<{ denied?: boolean; ticket?: string; base64?: string }>;

const limit = 16 * 1024 * 1024;

/** The bytes of one downloaded file. Refuse text that is not exact base64. */
export function downloadedBlob(base64: unknown): Blob {
  if (typeof base64 !== 'string' || base64.length > 4 * Math.ceil(limit / 3)) throw new Error('Invalid download');
  const bytes = atob(base64);
  if (bytes.length > limit || btoa(bytes) !== base64) throw new Error('Invalid download');
  return new Blob([Uint8Array.from(bytes, c => c.charCodeAt(0))], { type: 'application/octet-stream' });
}

export async function downloadSharedFile(
  request: Request, project: string, path: string, selection: string, signal: AbortSignal,
): Promise<Blob> {
  signal.throwIfAborted();
  const prepared = await request(project, { prepare: { path, selection } });
  signal.throwIfAborted();
  if (prepared.denied) throw Object.assign(new Error('Denied'), { status: 403 });
  const { ticket } = prepared;
  if (typeof ticket !== 'string' || !/^[0-9a-f]{32}$/.test(ticket)) throw new Error('Invalid ticket');

  const result = await request(project, { redeem: { ticket, selection } });
  signal.throwIfAborted();
  if (result.denied) throw Object.assign(new Error('Denied'), { status: 403 });
  return downloadedBlob(result.base64);
}
