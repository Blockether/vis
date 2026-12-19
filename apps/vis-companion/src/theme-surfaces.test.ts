import { readFileSync } from 'node:fs';
import { describe, expect, it } from 'vitest';

const css = readFileSync(new URL('./colors.css', import.meta.url), 'utf8');

/** The declarations of the first rule whose selector is exactly `selector`. */
function rule(selector: string): string {
  const start = css.indexOf(`${selector} {`);
  return start < 0 ? '' : css.slice(start, css.indexOf('}', start));
}

describe('blockether-dark set surfaces', () => {
  it('does not wash set headers with the amber accent', () => {
    // Amber mixed into the dark paper reads as brown.
    const groups = /--set-groups:\s*([^;]+);/.exec(rule("[data-theme='blockether-dark']"))?.[1];
    expect(groups).toBeDefined();
    expect(groups).not.toContain('--primary');
  });
});
