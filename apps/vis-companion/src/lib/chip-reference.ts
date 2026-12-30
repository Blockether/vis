/** Opaque ownership keys survive edits, moves and merges across drafts. */
export function chipKey(): string {
  const bytes = crypto.getRandomValues(new Uint8Array(12));
  return Array.from(bytes, byte => String.fromCharCode(97 + byte % 26)).join('');
}

export const imageMarker = /\[IMAGE:[a-z]{12}\]/g;
