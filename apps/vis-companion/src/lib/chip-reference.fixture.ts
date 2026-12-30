import { afterEach, beforeEach, vi } from 'vitest';

/** Repeatable entropy for caret and collision tests. Production still creates the markers. */
export function fixedChipKeys() {
  const random = crypto.getRandomValues.bind(crypto);
  beforeEach(() => {
    let seed = 0;
    vi.spyOn(crypto, 'getRandomValues').mockImplementation(<T extends ArrayBufferView<ArrayBuffer>>(bytes: T): T => {
      if (bytes instanceof Uint8Array && bytes.length === 12) {
        bytes.fill(seed++);
        return bytes;
      }
      return random(bytes);
    });
  });
  afterEach(() => vi.mocked(crypto.getRandomValues).mockRestore());
}
