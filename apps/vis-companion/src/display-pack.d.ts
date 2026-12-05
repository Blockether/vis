declare module '*/vis-display/target/pack/web/index.mjs' {
  export type DisplayToken = {
    type: string;
    alias?: string | string[];
    content: DisplayToken | string | (string | DisplayToken)[];
  };

  export function tokenize(source: string, label: string): (string | DisplayToken)[] | null;
  export function languageOfPath(path: string): string;
}
