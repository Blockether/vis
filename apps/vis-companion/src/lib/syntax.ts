import { tokenize, type DisplayToken } from '../../../../packages/vis-display/target/pack/web/index.mjs';

export { languageOfPath } from '../../../../packages/vis-display/target/pack/web/index.mjs';

const syntaxTokenClasses: Record<string, string> = {
  boolean: 'text-code-syntax-number',
  builtin: 'text-code-syntax-special',
  char: 'text-code-syntax-string',
  className: 'text-code-syntax-special',
  comment: 'italic text-code-syntax-comment',
  constant: 'text-code-syntax-number',
  decorator: 'text-code-syntax-special',
  function: 'text-code-syntax-special',
  important: 'font-semibold text-code-syntax-keyword',
  keyword: 'font-medium text-code-syntax-keyword',
  number: 'text-code-syntax-number',
  operator: 'text-code-syntax-special',
  regex: 'text-code-syntax-string',
  string: 'text-code-syntax-string',
  symbol: 'text-code-syntax-number',
};

function syntaxClass(token: DisplayToken): string {
  const aliases = Array.isArray(token.alias) ? token.alias : token.alias ? [token.alias] : [];
  for (const candidate of [token.type, ...aliases]) {
    const normalized = candidate === 'class-name' ? 'className' : candidate;
    if (syntaxTokenClasses[normalized]) return syntaxTokenClasses[normalized];
  }
  return 'text-code-foreground';
}

export type SyntaxSegment = { text: string; className: string };

// The colour the `<pre>` already paints. A segment that only asks for it needs
// no element of its own — see `SyntaxCodeBlock`.
export const CODE_DEFAULT_CLASS = 'text-code-foreground';

function flattenSyntax(
  tokens: (string | DisplayToken)[],
  inherited: string,
  out: SyntaxSegment[],
): void {
  for (const token of tokens) {
    if (typeof token === 'string') {
      if (token) out.push({ text: token, className: inherited });
      continue;
    }
    const className = syntaxClass(token);
    if (Array.isArray(token.content)) {
      flattenSyntax(token.content, className, out);
    } else if (typeof token.content === 'string') {
      if (token.content) out.push({ text: token.content, className });
    } else {
      flattenSyntax([token.content], className, out);
    }
  }
}

export function highlightSegments(value: string, language: string): SyntaxSegment[] {
  const tokens = tokenize(value, language);
  if (!tokens) return [{ text: value, className: CODE_DEFAULT_CLASS }];
  const out: SyntaxSegment[] = [];
  flattenSyntax(tokens, CODE_DEFAULT_CLASS, out);
  return out;
}
