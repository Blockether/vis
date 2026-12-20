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
  const shift = randomInt(14, 37);
  return spaceDraw(
    {
      first: left.map((id, i) => shuffle([id, left[(i + shift) % 50] ^ 1])),
      second: shuffle(Array.from({ length: 50 }, (_, i) => i)),
      last: shuffle(Array.from({ length: 25 }, (_, i) => i)),
    },
    -1,
  );
}

// Keep every opponent, side and bye. Only move duels that have not been shown.
export function spaceDraw(seed, shown) {
  const first = seed.first.slice();
  const positions = first.map((_, i) => i);
  const recent = new Map();
  // Avoid consecutive code faces when a nearby swap still separates both text samples.
  for (let i = 0; i < first.length; i++) {
    const penalty = (match) =>
      match.reduce((sum, id) => {
        const prev = recent.get(pairs[id][1]) ?? -10;
        return sum + (prev === i - 1 ? 3 : prev === i - 2 ? 1 : 0);
      }, 0);
    if (i > shown && penalty(first[i])) {
      for (let j = i + 1; j < Math.min(i + 5, first.length); j++) {
        if (penalty(first[j]) >= penalty(first[i])) continue;
        const safe = (match, target) =>
          match.every((id) => {
            const other = seed.first.findIndex((row) => row.includes(id ^ 1));
            return Math.abs(positions[other] - target) > 10;
          });
        if (!safe(first[i], j) || !safe(first[j], i)) continue;
        const a = seed.first.indexOf(first[i]),
          b = seed.first.indexOf(first[j]);
        positions[a] = j;
        positions[b] = i;
        [first[i], first[j]] = [first[j], first[i]];
        break;
      }
    }
    for (const id of first[i]) recent.set(pairs[id][1], i);
  }
  const sources = seed.second.map((i) => positions[i]);
  const locked = Math.max(0, Math.min(25, shown - 49));
  // Each second-round duel must follow both sources and precede its playoff.
  // Schedule the earliest deadline first, trying the longest feasible rest.
  for (let rest = 14; rest >= 0; rest--) {
    const pending = Array.from({ length: 25 }, (_, id) => {
      const last = seed.last.indexOf(id);
      const start = Math.max(...sources.slice(id * 2, id * 2 + 2)) + rest - 49;
      const end = last < 10 ? 24 + Math.floor(last / 2) - rest : 24;
      return { id, start, end };
    });
    const order = pending.splice(0, locked).map((row) => row.id);
    pending.sort((a, b) => a.end - b.end);
    while (pending.length) {
      const i = pending.findIndex((row) => row.start <= order.length);
      if (i < 0 || pending[i].end < order.length) break;
      order.push(pending.splice(i, 1)[0].id);
    }
    if (!pending.length)
      return {
        first,
        second: order.flatMap((i) => sources.slice(2 * i, 2 * i + 2)),
        last: seed.last.map((i) => order.indexOf(i)),
        spaced: true,
      };
  }
  throw Error('Cannot schedule remaining duels');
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
  const rounds = shuffle(
    Array.from({ length: 5 }, () => {
      const round = order.slice(0, 10).map((id, i) => shuffle([id, order[19 - i]]));
      order.splice(1, 0, order.pop());
      return shuffle(round);
    }),
  );
  const matches = [];
  for (const round of rounds) {
    while (round.length) {
      const recent = new Set(matches.slice(-4).flat());
      const i = round.findIndex((match) => match.every((id) => !recent.has(id)));
      if (i < 0) throw Error('Missing rested pair');
      matches.push(round.splice(i, 1)[0]);
    }
  }
  return matches;
}

export function ranking(finalists, ballots) {
  const rows = new Map(finalists.map((id) => [id, { id, wins: 0, strength: 0 }]));
  const matches = ballots.filter((b) => b.length === 50).flat();
  for (const [win] of matches) rows.get(win).wins++;
  for (const [win, lose] of matches) rows.get(win).strength += rows.get(lose).wins;
  return [...rows.values()].sort((a, b) => b.wins - a.wins || b.strength - a.strength || a.id - b.id);
}

// Two cycles cover every edge once. Consecutive duels share no entry.
export function runoffSchedule(finalists) {
  const order = shuffle(finalists);
  const duels = order.map((_, i) => [order[(2 * i) % 5], order[(2 * i + 1) % 5]]);
  duels.push(...order.map((id, i) => [id, order[(i + 2) % 5]]));
  const ratings = shuffle(order);
  while (duels.at(-1).includes(ratings[0])) ratings.push(ratings.shift());
  return [...duels, ...ratings.map((id) => [id])];
}

export function runoffRanking(cards) {
  if (!cards.length || cards.some((c) => c.answers.length !== 15)) return [];
  const rows = new Map(cards[0].schedule.slice(10).map(([id]) => [id, { id, ratings: [], wins: 0 }]));
  for (const { schedule, answers } of cards) {
    answers.forEach((value, i) => {
      if (i < 10) rows.get(schedule[i][value]).wins++;
      else rows.get(schedule[i][0]).ratings.push(value);
    });
  }
  return [...rows.values()]
    .map((row) => ({
      ...row,
      minimum: Math.min(...row.ratings),
      mean: row.ratings.reduce((a, b) => a + b, 0) / cards.length,
    }))
    .sort((a, b) => b.minimum - a.minimum || b.mean - a.mean || b.wins - a.wins);
}

export function placeEntry(places, slot, rank) {
  if (
    !Number.isInteger(slot) ||
    slot < 0 ||
    slot >= places.length ||
    !Number.isInteger(rank) ||
    rank < 1 ||
    rank > places.length
  )
    return null;
  const order = placementOrder(places);
  order.splice(order.indexOf(slot), 1);
  order.splice(rank - 1, 0, slot);
  return places.map((_, i) => order.indexOf(i) + 1);
}

export function placementOrder(places) {
  const order = Array(places.length).fill(null);
  places.forEach((rank, i) => {
    if (rank) order[rank - 1] = i;
  });
  const unused = places.map((_, i) => i).filter((i) => !places[i]);
  return order.map((i) => i ?? unused.shift());
}
