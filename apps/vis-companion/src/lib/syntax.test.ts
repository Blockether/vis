import { describe, expect, it } from 'vitest';
import { highlightSegments, languageOfPath } from './syntax';

describe('languageOfPath', () => {
  it('colours ES module and CommonJS files', () => {
    expect(['a.mjs', 'a.cjs', 'a.mts', 'a.cts'].map(languageOfPath)).toEqual([
      'javascript',
      'javascript',
      'typescript',
      'typescript',
    ]);
  });
});

describe('fenced code', () => {
  it.each(['text', '', 'pseudo', 'pseudocode'])('colours solver pseudocode in %s', (language) => {
    const source = 'funkcja SOLVE(d, awaria):\n    cap(t) <- 2 jeśli awaria i 10 <= t < 19, inaczej 3';
    const tokens = highlightSegments(source, language);
    expect(tokens.map((token) => token.text).join('')).toBe(source);
    expect(tokens.find((token) => token.text === 'funkcja')?.className).toContain('syntax-keyword');
    expect(tokens.find((token) => token.text === 'SOLVE')?.className).toContain('syntax-special');
  });

  it.each(['C', 'C++'])('colours %s keywords', (language) => {
    expect(highlightSegments('int main() { return 0; }', language)
      .some((token) => token.className.includes('syntax-keyword'))).toBe(true);
  });

  it('leaves ordinary text alone', () => {
    expect(highlightSegments('jeśli x < 10, zwróć 2', 'text')).toHaveLength(1);
  });
});
