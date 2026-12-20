import { test } from 'node:test';
import assert from 'node:assert/strict';
import { placeEntry, runoffSchedule, runoffRanking } from './tournament.mjs';

test('runoff covers every matchup with balanced sides and no consecutive repeats', () => {
  for (let n = 0; n < 50; n++) {
    const ids = [8, 31, 44, 55, 90];
    const schedule = runoffSchedule(ids);
    const duels = schedule.slice(0, 10);
    assert.equal(new Set(duels.map((d) => [...d].sort().join())).size, 10);
    for (const id of ids)
      for (const side of [0, 1]) assert.equal(duels.filter((d) => d[side] === id).length, 2);
    for (let i = 1; i < 15; i++) assert.ok(schedule[i].every((id) => !schedule[i - 1].includes(id)));
    assert.deepEqual(
      schedule
        .slice(10)
        .flat()
        .sort((a, b) => a - b),
      ids,
    );
  }
});
test('minimum rating beats mean, then mean beats wins', () => {
  const cards = [0, 1, 2].map((person) => {
    const schedule = runoffSchedule([0, 1, 2, 3, 4]);
    return {
      schedule,
      answers: schedule.map(([a, b], i) =>
        i < 10
          ? Number(b < a)
          : [
              [1, 5, 5],
              [3, 3, 3],
              [3, 4, 3],
              [4, 4, 4],
              [4, 4, 4],
            ][a][person],
      ),
    };
  });
  assert.deepEqual(
    runoffRanking(cards).map((r) => r.id),
    [3, 4, 2, 1, 0],
  );
  cards[0].answers.pop();
  assert.deepEqual(runoffRanking(cards), []);
});

test('places are unique and can be reassigned before and after completion', () => {
  assert.deepEqual(placeEntry([1, 0, 0, 0, 0], 2, 1), [0, 0, 1, 0, 0]);
  assert.deepEqual(placeEntry([1, 2, 3, 4, 5], 4, 1), [5, 2, 3, 4, 1]);
  assert.equal(placeEntry([1, 2, 3, 4, 5], 5, 1), null);
  assert.equal(placeEntry([1, 2, 3, 4, 5], 0, 6), null);
});
