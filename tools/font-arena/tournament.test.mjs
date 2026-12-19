import { test } from 'node:test';
import assert from 'node:assert/strict';
import { pairs, draw, spaceDraw, selection, ballot, ranking } from './tournament.mjs';

test('100 distinct pairs, 80 choices and 20 survivors', () => {
  assert.equal(new Set(pairs.map((p) => p.join('/'))).size, 100);
  for (let trial = 0; trial < 100; trial++) {
    const seed = draw(),
      votes = [],
      alive = new Set(pairs.keys());
    assert.equal(new Set(seed.first.flat()).size, 100);
    for (let i = 0; i < 80; i++) {
      const { match } = selection(seed, votes);
      assert.ok(match.every((id) => alive.has(id)));
      if (i < 50) assert.notEqual(pairs[match[0]][0], pairs[match[1]][0]);
      const choice = (trial + i) % 2;
      votes.push(match[choice]);
      alive.delete(match[1 - choice]);
    }
    const { finalists } = selection(seed, votes);
    assert.equal(finalists.length, 20);
    assert.deepEqual(new Set(finalists), alive);
  }
});
test('all voters get the same 50 contests with five opponents per pair', () => {
  const ids = Array.from({ length: 20 }, (_, i) => i);
  const a = ballot(ids),
    b = ballot(ids);
  const keys = (rounds) => new Set(rounds.map((m) => [...m].sort().join(',')));
  assert.equal(keys(a).size, 50);
  assert.deepEqual(keys(a), keys(b));
  for (const id of ids) assert.equal(a.filter((m) => m.includes(id)).length, 5);
  const votes = a.map((m) => m.sort((x, y) => x - y));
  const result = ranking(ids, [votes, b.slice(0, 49)]);
  assert.deepEqual(result, ranking(ids, [votes]));
  assert.equal(
    result.reduce((sum, r) => sum + r.wins, 0),
    50,
  );
  assert.equal(result[0].wins, 5);
  assert.equal(result.at(-1).wins, 0);
});

test('returning winners have at least ten intervening duels, including playoffs', () => {
  for (let trial = 0; trial < 100; trial++) {
    const seed = draw();
    seed.second.forEach((source, i) => assert.ok(49 + Math.floor(i / 2) - source >= 10));
    seed.last.slice(0, 10).forEach((source, i) => assert.ok(24 + Math.floor(i / 2) - source >= 10));
  }
});

test('each group ballot keeps four other duels between appearances', () => {
  for (let trial = 0; trial < 100; trial++) {
    const last = new Map();
    for (const [i, match] of ballot(Array.from({ length: 20 }, (_, i) => i)).entries()) {
      for (const id of match) {
        if (last.has(id)) assert.ok(i - last.get(id) > 4);
        last.set(id, i);
      }
    }
  }
});

test('spacing a live bracket keeps the current screen, history, opponents and byes', () => {
  const original = draw();
  original.second.reverse();
  original.last.reverse();
  function bracket(seed) {
    const rows = Array.from({ length: 25 }, (_, i) =>
      seed.second.slice(i * 2, i * 2 + 2).map((j) => seed.first[j]),
    );
    return seed.last.map((i) => rows[i]);
  }
  for (let shown = 0; shown <= 80; shown++) {
    const next = spaceDraw(original, shown);
    assert.deepEqual(bracket(next), bracket(original));
    const votes = [];
    for (let i = 0; i <= shown; i++) {
      const before = selection(original, votes);
      assert.deepEqual(selection(next, votes), before);
      if (before.match) votes.push(before.match[i % 2]);
    }
  }
});
