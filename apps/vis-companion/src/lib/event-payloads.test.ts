import { expect, it } from 'vitest';
import schema from '../../../../contract/schema/gateway.json';
import source from './types.ts?raw';

// The generator writes no map from an event to its payload, so `EventPayloads` stands by hand.
it('gives every event of the contract its payload', () => {
  const map = source.split('export interface EventPayloads {')[1]!.split('\n}')[0]!;
  const written = Object.fromEntries(
    [...map.matchAll(/^ {2}'?([\w.]+)'?: (\w+);$/gm)].map(([, event, payload]) => [event, payload]),
  );
  /** These stand for the generated type with one correction; `lib/types.ts` says which. */
  const corrected: Record<string, string> = {
    'session.attached': 'Attached', 'session.deleted': 'unknown', 'session.detail': 'Detail',
    'session.team_updated': 'TeamUpdate', 'stream.ready': 'Ready',
  };
  const pascal = (name: string) => name.split('_').map((word) => word[0]!.toUpperCase() + word.slice(1)).join('');
  const contract = Object.fromEntries(
    (Object.values(schema.$defs) as { oneOf?: { const?: string; 'x-vis-payload'?: string }[] }[])
      .flatMap((def) => def.oneOf ?? [])
      .filter((one) => one['x-vis-payload'])
      .map((one) => [one.const!, corrected[one.const!] ?? pascal(one['x-vis-payload']!)]),
  );
  expect(written).toEqual(contract);
});
