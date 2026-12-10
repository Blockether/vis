import { describe, expect, it } from 'vitest';
import { turnChunks } from './turn-chunks';

describe('turnChunks', () => {
  const ids = (chunks: ReturnType<typeof turnChunks<{ id: string; position?: number }>>) =>
    chunks.map((chunk) => [chunk.key, chunk.start, chunk.turns.map((turn) => turn.id).join('')]);

  it('keeps each turn in its chunk when earlier turns land above', () => {
    const later = [{ id: 'c', position: 4 }, { id: 'd', position: 5 }, { id: 'e', position: 6 }];
    const all = [{ id: 'a', position: 2 }, { id: 'b', position: 3 }, ...later];
    expect(ids(turnChunks(later, 4))).toEqual([['chunk-1', 0, 'cde']]);
    expect(ids(turnChunks(all, 4))).toEqual([['chunk-0', 0, 'ab'], ['chunk-1', 2, 'cde']]);
  });

  it('puts a turn without a position in the run before it', () => {
    const turns = [{ id: 'a' }, { id: 'b', position: 1 }, { id: 'c' }, { id: 'd', position: 9 }];
    expect(ids(turnChunks(turns, 4))).toEqual([['chunk-start', 0, 'a'], ['chunk-0', 1, 'bc'], ['chunk-2', 3, 'd']]);
  });
});
