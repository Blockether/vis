import { expect, it, vi } from 'vitest';
import { ObjectUrl } from './object-url';

it('revokes only the URL whose owner released it, once', () => {
  const revoke = vi.spyOn(URL, 'revokeObjectURL');
  const blob = new Blob(['preview']);
  const preview = new ObjectUrl(blob);
  const cached = new ObjectUrl(blob);
  try {
    expect(revoke).not.toHaveBeenCalled();
    preview.dispose();
    preview.dispose();
    expect(revoke.mock.calls).toEqual([[preview.url]]);
    cached.dispose();
    expect(revoke.mock.calls).toEqual([[preview.url], [cached.url]]);
  } finally {
    preview.dispose();
    cached.dispose();
    revoke.mockRestore();
  }
});
