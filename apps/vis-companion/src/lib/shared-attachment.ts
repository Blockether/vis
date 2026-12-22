import { pendingFromGateway, type PendingAttachment } from './attachments';
import type { GatewayAttachment } from './types';

export type SharedAttachment = Pick<GatewayAttachment, 'filename' | 'media_type' | 'base64'> & {
  size: number;
  version: number;
};

export function isTextAttachment({ media_type }: { media_type: string }) {
  return media_type === 'text/plain' || media_type === 'text/markdown';
}

function validAttachment({ filename, media_type, size, version, base64 }: SharedAttachment) {
  if (typeof filename !== 'string' || filename.length > 128 || new TextEncoder().encode(filename).length > 128 ||
      !/^[\p{Alphabetic}0-9 _.-]+$/u.test(filename) || /^[ .]|[ .]$/.test(filename) ||
      /^(con|prn|aux|nul|com\d|lpt\d)$/i.test(filename.split('.')[0].trimEnd())) return false;
  if (typeof media_type !== 'string' || media_type.length > 127 ||
      !/^[a-z0-9][a-z0-9!#$&^_.+-]*\/[a-z0-9][a-z0-9!#$&^_.+-]*$/.test(media_type)) return false;
  if (!Number.isSafeInteger(version) || version < 1 || !Number.isSafeInteger(size) ||
      size < 1 || size > 32 * 1024 * 1024 || typeof base64 !== 'string' ||
      base64.length !== 4 * Math.ceil(size / 3)) return false;
  const bytes = atob(base64);
  if (bytes.length !== size || btoa(bytes) !== base64) return false;
  if (isTextAttachment({ media_type })) {
    if (bytes.includes('\0')) return false;
    const data = new Uint8Array(size);
    for (let i = 0; i < size; i += 1) data[i] = bytes.charCodeAt(i);
    new TextDecoder('utf-8', { fatal: true }).decode(data);
  }
  return true;
}

// Only pass the reviewed bytes and metadata to the conversation renderer.
export function sharedAttachment(raw: SharedAttachment): PendingAttachment | null {
  try {
    if (!validAttachment(raw)) return null;
    const { filename, media_type, size, base64 } = raw;
    return pendingFromGateway({ filename, media_type, size, base64 });
  } catch {
    return null;
  }
}
