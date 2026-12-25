import { readFileSync } from 'node:fs';
import { describe, expect, it } from 'vitest';

const css = readFileSync(new URL('./lib/themes.generated.css', import.meta.url), 'utf8');

/** The declarations of the first rule whose selector is exactly `selector`. */
function rule(selector: string): string {
  const start = css.indexOf(`${selector} {`);
  return start < 0 ? '' : css.slice(start, css.indexOf('}', start));
}

describe('blockether-dark set surfaces', () => {
  it('does not wash set headers with the amber accent', () => {
    // Amber mixed into the dark paper reads as brown.
    const spaces = /--vis-color-set-spaces:\s*([^;]+);/.exec(rule("[data-theme='blockether-dark']"))?.[1];
    expect(spaces).toBeDefined();
    expect(spaces).not.toContain('--vis-color-primary');
  });
});
