import type { StepBlock } from './wire.generated';

/** The part of `value` that failed, in characters. `startLine` is the number of its first line. */
export interface FailedCode {
  value: string;
  startLine: number;
  range: [from: number, to: number];
}

/** The span counts UTF-8 bytes of `code`. The formatted `display_code` has other positions. */
export function failedCode({ code, result_detail }: Pick<StepBlock, 'code' | 'result_detail'>): FailedCode | null {
  const span = result_detail?.span;
  if (!code || !span) return null;
  const bytes = new TextEncoder().encode(code);
  if (span.start > span.end || span.start > bytes.length) return null;
  const text = (from: number, to: number) => new TextDecoder('utf-8', { ignoreBOM: true }).decode(bytes.subarray(from, to));
  const value = code.trimEnd();
  const from = Math.min(text(0, span.start).length, value.length);
  const to = Math.min(from + text(span.start, span.end).trimEnd().length, value.length);
  if (to > from) return { value, startLine: 1, range: [from, to] };
  // A syntax error can have an empty span: take its whole line.
  const end = value.indexOf('\n', from);
  return { value, startLine: 1, range: [value.lastIndexOf('\n', from - 1) + 1, end < 0 ? value.length : end] };
}

const MOST_FAILED_LINES = 5;

/** The failed lines with one line on each side. A long form keeps only its start. */
export function failureExcerpt({ value, range: [from, to] }: FailedCode): FailedCode {
  const lines = value.split('\n');
  const lineAt = (offset: number) => value.slice(0, offset).split('\n').length - 1;
  const first = lineAt(from);
  const last = lineAt(to);
  const isLong = last - first >= MOST_FAILED_LINES;
  const start = Math.max(0, first - 1);
  const shown = lines.slice(start, isLong ? first + MOST_FAILED_LINES : last + 2).join('\n');
  const skipped = lines.slice(0, start).reduce((size, line) => size + line.length + 1, 0);
  return { value: shown, startLine: start + 1, range: [from - skipped, Math.min(to - skipped, shown.length)] };
}
