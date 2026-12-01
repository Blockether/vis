import { readFileSync } from 'node:fs';
import { describe, expect, it } from 'vitest';
import answers from '../../../packages/vis-contract/resources/vis-contract/fixtures/gateway-answers.json';

const prepare = readFileSync(new URL('./android-prepare.mjs', import.meta.url), 'utf8');
const filters = [...(prepare.match(/const SHARE_MEDIA_TYPES = \[([\s\S]*?)\];/)?.[1] ?? '').matchAll(/'([^']+)'/g)].map(
  ([, type]) => type,
);

function attachmentTypes(value) {
  if (!value || typeof value !== 'object') return null;
  if (Array.isArray(value.media_types) && 'max_files' in value) return value.media_types;
  for (const child of Object.values(value)) {
    const found = attachmentTypes(child);
    if (found) return found;
  }
  return null;
}

const offered = (type) =>
  filters.some((filter) => filter === type || (filter.endsWith('/*') && type.startsWith(filter.slice(0, -1))));

describe('Android share sheet', () => {
  // User regression: a Markdown file shared from another app did not offer Vis,
  // though the gateway stores it.
  it('offers Vis for every media type the gateway stores', () => {
    const types = attachmentTypes(answers);
    expect(types?.length).toBeGreaterThan(0);
    expect(types.filter((type) => !offered(type))).toEqual([]);
  });
});
