import { readFileSync } from 'node:fs';
import { randomInt } from 'node:crypto';

export const pairs = readFileSync(new URL('pairs.txt', import.meta.url), 'utf8')
  .trim()
  .split('\n')
  .flatMap((row) => {
    const [text, ...codes] = row.split('|');
    return codes.map((code) => [text, code]);
  });

function shuffle(items) {
  const values = [...items];
  for (let i = values.length - 1; i > 0; i--) {
    const j = randomInt(i + 1);
    [values[i], values[j]] = [values[j], values[i]];
  }
  return values;
}

// Split the two versions of each text family across the first round.
export function draw() {
  const left = shuffle(Array.from({ length: 50 }, (_, i) => 2 * i + randomInt(2)));
  const shift = randomInt(1, 50);
  return {
    first: left.map((id, i) => shuffle([id, left[(i + shift) % 50] ^ 1])),
    second: shuffle(Array.from({ length: 50 }, (_, i) => i)),
    last: shuffle(Array.from({ length: 25 }, (_, i) => i)),
  };
}

export function selection(seed, votes) {
  if (votes.length < 50) return { match: seed.first[votes.length] };
  if (votes.length < 75) {
    const start = (votes.length - 50) * 2;
    return { match: seed.second.slice(start, start + 2).map((i) => votes[i]) };
  }
  const last = seed.last.map((i) => votes[50 + i]);
  if (votes.length < 80) {
    const start = (votes.length - 75) * 2;
    return { match: last.slice(start, start + 2) };
  }
  return { finalists: [...last.slice(10), ...votes.slice(75)] };
}

// Five rounds of a round robin. Each voter sees the same opponents in a fresh order.
export function ballot(finalists) {
  const order = [...finalists];
  return shuffle(
    Array.from({ length: 5 }, () => {
      const round = order.slice(0, 10).map((id, i) => shuffle([id, order[19 - i]]));
      order.splice(1, 0, order.pop());
      return shuffle(round);
    }),
  ).flat();
}

export function ranking(finalists, ballots) {
  const rows = new Map(finalists.map((id) => [id, { id, wins: 0, strength: 0 }]));
  const matches = ballots.filter((b) => b.length === 50).flat();
  for (const [win] of matches) rows.get(win).wins++;
  for (const [win, lose] of matches) rows.get(win).strength += rows.get(lose).wins;
  return [...rows.values()].sort((a, b) => b.wins - a.wins || b.strength - a.strength || a.id - b.id);
}
