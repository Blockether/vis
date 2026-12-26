import type { StepBlock } from './wire.generated';

/** The first and the last failed line of `code`, from 1. */
export interface FailedLines {
  code: string;
  first: number;
  last: number;
}

const newlines = (text: string) => text.split('\n').length - 1;

/** The span counts UTF-8 bytes of `code`. The formatted `display_code` has other positions. */
export function failedLines({ code, result_detail }: Pick<StepBlock, 'code' | 'result_detail'>): FailedLines | null {
  const span = result_detail?.span;
  if (!code || !span) return null;
  const bytes = new TextEncoder().encode(code);
  if (span.start > span.end || span.start > bytes.length) return null;
  const text = (from: number, to: number) => new TextDecoder().decode(bytes.subarray(from, to));
  const first = newlines(text(0, span.start)) + 1;
  return { code, first, last: first + newlines(text(span.start, span.end).trimEnd()) };
}

const AROUND = 1;
const MOST_MARKED = 5;

/** The failed lines with one line on each side. A long form keeps only its start. */
export function failureExcerpt({ code, first, last }: FailedLines) {
  const end = Math.min(last, first + MOST_MARKED - 1);
  const start = Math.max(1, first - AROUND);
  const lines = code.trimEnd().split('\n').slice(start - 1, end + AROUND);
  return { value: lines.join('\n'), startLine: start, lineMarks: markedLines(first, Math.min(end, start + lines.length - 1)) };
}

export function markedLines(first: number, last: number): number[] {
  return Array.from({ length: Math.max(1, last - first + 1) }, (_, index) => first + index);
}
