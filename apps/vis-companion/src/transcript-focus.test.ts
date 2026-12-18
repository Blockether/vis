import { readFileSync } from 'node:fs';
import { describe, expect, it } from 'vitest';

const css = readFileSync(new URL('./index.css', import.meta.url), 'utf8');

describe('transcript row focus', () => {
  it('rings a turn row only when a feed key focused it', () => {
    // Reported: Tab after a click in a turn ringed the whole turn in WebKit.
    const start = css.indexOf("[role='feed'] [data-turn-id]:focus:not([data-feed-focus]) {");
    expect(start).toBeGreaterThanOrEqual(0);
    expect(css.slice(start, css.indexOf('}', start))).toContain('outline: none');
  });
});
