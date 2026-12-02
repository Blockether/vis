import type { GatewayAttachment } from './types';

// Track immutable bytes without reading the data URL or keeping the draft alive.
const uploadKeys = new WeakMap<GatewayAttachment, object>();

export function attachmentUploadKey(attachment: GatewayAttachment): object {
  const known = uploadKeys.get(attachment);
  if (known) return known;
  const key = {};
  uploadKeys.set(attachment, key);
  return key;
}

/** A reference edit changes only the marker, not what the gateway stores. */
export function withAttachmentReference<T extends GatewayAttachment>(attachment: T, reference?: string): T {
  const next = { ...attachment, reference };
  uploadKeys.set(next, attachmentUploadKey(attachment));
  return next;
}
