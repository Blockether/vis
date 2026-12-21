import Prism from './prism-core';
import 'prismjs/components/prism-ada';
import 'prismjs/components/prism-awk';
import 'prismjs/components/prism-bash';
import 'prismjs/components/prism-batch';
import 'prismjs/components/prism-bicep';
import 'prismjs/components/prism-c';
import 'prismjs/components/prism-clojure';
import 'prismjs/components/prism-cmake';
import 'prismjs/components/prism-coffeescript';
import 'prismjs/components/prism-cpp';
import 'prismjs/components/prism-ruby';
import 'prismjs/components/prism-crystal';
import 'prismjs/components/prism-csharp';
import 'prismjs/components/prism-cypher';
import 'prismjs/components/prism-d';
import 'prismjs/components/prism-dart';
import 'prismjs/components/prism-diff';
import 'prismjs/components/prism-docker';
import 'prismjs/components/prism-elixir';
import 'prismjs/components/prism-elm';
import 'prismjs/components/prism-erlang';
import 'prismjs/components/prism-fortran';
import 'prismjs/components/prism-fsharp';
import 'prismjs/components/prism-gdscript';
import 'prismjs/components/prism-glsl';
import 'prismjs/components/prism-go';
import 'prismjs/components/prism-gradle';
import 'prismjs/components/prism-graphql';
import 'prismjs/components/prism-groovy';
import 'prismjs/components/prism-markup-templating';
import 'prismjs/components/prism-handlebars';
import 'prismjs/components/prism-haskell';
import 'prismjs/components/prism-haxe';
import 'prismjs/components/prism-hcl';
import 'prismjs/components/prism-http';
import 'prismjs/components/prism-ini';
import 'prismjs/components/prism-java';
import 'prismjs/components/prism-jq';
import 'prismjs/components/prism-json';
import 'prismjs/components/prism-json5';
import 'prismjs/components/prism-jsx';
import 'prismjs/components/prism-julia';
import 'prismjs/components/prism-kotlin';
import 'prismjs/components/prism-latex';
import 'prismjs/components/prism-less';
import 'prismjs/components/prism-lisp';
import 'prismjs/components/prism-lua';
import 'prismjs/components/prism-makefile';
import 'prismjs/components/prism-markdown';
import 'prismjs/components/prism-mermaid';
import 'prismjs/components/prism-nasm';
import 'prismjs/components/prism-nim';
import 'prismjs/components/prism-nix';
import 'prismjs/components/prism-objectivec';
import 'prismjs/components/prism-ocaml';
import 'prismjs/components/prism-odin';
import 'prismjs/components/prism-pascal';
import 'prismjs/components/prism-perl';
import 'prismjs/components/prism-php';
import 'prismjs/components/prism-powershell';
import 'prismjs/components/prism-properties';
import 'prismjs/components/prism-protobuf';
import 'prismjs/components/prism-pug';
import 'prismjs/components/prism-purescript';
import 'prismjs/components/prism-python';
import 'prismjs/components/prism-r';
import 'prismjs/components/prism-scheme';
import 'prismjs/components/prism-racket';
import 'prismjs/components/prism-reason';
import 'prismjs/components/prism-rego';
import 'prismjs/components/prism-rust';
import 'prismjs/components/prism-sass';
import 'prismjs/components/prism-scala';
import 'prismjs/components/prism-scss';
import 'prismjs/components/prism-solidity';
import 'prismjs/components/prism-sql';
import 'prismjs/components/prism-swift';
import 'prismjs/components/prism-systemd';
import 'prismjs/components/prism-tcl';
import 'prismjs/components/prism-toml';
import 'prismjs/components/prism-typescript';
import 'prismjs/components/prism-tsx';
import 'prismjs/components/prism-basic';
import 'prismjs/components/prism-vbnet';
import 'prismjs/components/prism-verilog';
import 'prismjs/components/prism-vhdl';
import 'prismjs/components/prism-vim';
import 'prismjs/components/prism-wasm';
import 'prismjs/components/prism-wgsl';
import 'prismjs/components/prism-yaml';
import 'prismjs/components/prism-zig';
import { EXTENSION_LANGUAGES } from './file-types';

// The code colours of the transcript and of a review: one Prism pass, one class per token.

// The table of file types names the grammar of each extension; these are the other names.
const languageAliases: Record<string, string> = {
  ...EXTENSION_LANGUAGES,
  'c++': 'cpp',
  'c#': 'csharp',
  cc: 'cpp',
  cjs: 'javascript',
  clj: 'clojure',
  cljc: 'clojure',
  cljs: 'clojure',
  cts: 'typescript',
  dockerfile: 'docker',
  h: 'c',
  hpp: 'cpp',
  edn: 'clojure',
  js: 'javascript',
  kt: 'kotlin',
  kts: 'kotlin',
  jsx: 'jsx',
  md: 'markdown',
  mjs: 'javascript',
  mts: 'typescript',
  py: 'python',
  rb: 'ruby',
  rs: 'rust',
  sh: 'bash',
  shell: 'bash',
  ts: 'typescript',
  yml: 'yaml',
};

const syntaxTokenClasses: Record<string, string> = {
  boolean: 'text-code-syntax-number',
  builtin: 'text-code-syntax-special',
  char: 'text-code-syntax-string',
  className: 'text-code-syntax-special',
  comment: 'slant-aside text-code-syntax-comment',
  constant: 'text-code-syntax-number',
  decorator: 'text-code-syntax-special',
  function: 'text-code-syntax-special',
  important: 'emphasis-heading text-code-syntax-keyword',
  keyword: 'emphasis-label text-code-syntax-keyword',
  number: 'text-code-syntax-number',
  operator: 'text-code-syntax-special',
  regex: 'text-code-syntax-string',
  string: 'text-code-syntax-string',
  symbol: 'text-code-syntax-number',
};

function syntaxClass(token: Prism.Token): string {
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
  tokens: (string | Prism.Token)[],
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
      flattenSyntax(token.content as (string | Prism.Token)[], className, out);
    } else if (typeof token.content === 'string') {
      if (token.content) out.push({ text: token.content, className });
    } else {
      flattenSyntax([token.content as Prism.Token], className, out);
    }
  }
}

const pseudocode: Prism.Grammar = {
  comment: /(?:#|\/\/).*/,
  string: /"[^"\n]*"|'[^'\n]*'/,
  keyword: /(?<![\p{L}\w])(?:funkcja|procedura|jeśli|wtedy|inaczej|dla|każdego|dopóki|zwróć|przerwij|kontynuuj|oraz|lub|function|procedure|if|then|else|for|each|while|return|break|continue|and|or|end)(?![\p{L}\w])/iu,
  function: /[\p{L}_][\p{L}\w]*(?=\()/u,
  number: /\b\d+(?:\.\d+)?\b/,
  operator: /<-|:=|[+*/<>=←≤≥≠∈∉∪∩-]/,
};

export function highlightSegments(value: string, language: string): SyntaxSegment[] {
  const key = language.toLowerCase();
  const normalized = Object.hasOwn(languageAliases, key) ? languageAliases[key] : key;
  // Models often label pseudocode as text. Require a declaration before colouring plain text.
  const pseudo = key === 'pseudo' || key === 'pseudocode' ||
    (['', 'text', 'plaintext'].includes(key) && /^\s*(?:funkcja|procedura|function|procedure)\s+\w+\(/iu.test(value));
  const grammar = pseudo ? pseudocode : Object.hasOwn(Prism.languages, normalized) ? Prism.languages[normalized] : undefined;
  if (!grammar) return [{ text: value, className: CODE_DEFAULT_CLASS }];
  const out: SyntaxSegment[] = [];
  flattenSyntax(Prism.tokenize(value, grammar), CODE_DEFAULT_CLASS, out);
  return out;
}

/** The Prism language of a file, from the end of its name; '' when no grammar knows it. */
export function languageOfPath(path: string): string {
  const name = path.slice(path.lastIndexOf('/') + 1).toLowerCase();
  if (name === 'cargo.lock') return 'toml';
  if (name === 'dockerfile') return 'docker';
  const dot = name.lastIndexOf('.');
  if (dot <= 0) return '';
  const extension = name.slice(dot + 1);
  const language = languageAliases[extension] ?? extension;
  return Prism.languages[language] ? language : '';
}
