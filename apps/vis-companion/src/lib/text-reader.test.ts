import { afterEach, describe, expect, it, vi } from 'vitest';
import { clampArtifactText, readArtifactText, TEXT_ARTIFACT_LIMIT } from './text-reader';

afterEach(() => {
  vi.unstubAllGlobals();
});

describe('reading the bytes', () => {
  it('never asks a phone to lay out a whole log', () => {
    const clamped = clampArtifactText('x'.repeat(TEXT_ARTIFACT_LIMIT + 10));
    expect(clamped.length).toBeLessThan(TEXT_ARTIFACT_LIMIT + 40);
    expect(clamped).toContain('… truncated');
    expect(clampArtifactText('short')).toBe('short');
  });

  it('refuses a failed read instead of painting an empty note', async () => {
    vi.stubGlobal(
      'fetch',
      vi.fn(async () => new Response('nope', { status: 404 })),
    );
    await expect(readArtifactText('blob:two')).rejects.toThrow('404');
  });
});
