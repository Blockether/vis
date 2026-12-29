import { describe, expect, it } from 'vitest';
import { flag, keyed, savedMap } from './unchecked';

describe('savedMap', () => {
  it('keeps the values that the reader accepts', () => {
    expect(savedMap('{"a":true,"b":"yes","c":false,"d":null}', flag)).toEqual({ a: true, c: false });
  });

  it.each([null, undefined, '', 'not json', 'null', '[true]', '"text"', '7'])('reads %j as an empty map', (raw) => {
    expect(savedMap(raw, flag)).toEqual({});
  });
});

it('drops an item that is no object, or that the reader refuses', () => {
  const read = ({ id }: { id?: unknown }) => (typeof id === 'string' ? id : null);
  expect(keyed<{ id: string }, string>([{ id: 'a' }, null, 'b', [], { id: 3 }, { id: 'c' }], read)).toEqual(['a', 'c']);
  expect(keyed<{ id: string }, string>({ id: 'a' }, read)).toEqual([]);
});
