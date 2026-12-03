import viewSchema from '../../../../packages/vis-contract/resources/vis-contract/schema/view.json';

import { LIVE_VOCABULARY } from './live-vocabulary.generated';

const schema = viewSchema.$defs;
export type ViewTone = (typeof LIVE_VOCABULARY.tone)[number];

export interface TallySegment {
  label: string;
  count: number;
  tone: ViewTone;
}

export interface TallyDetail {
  segments: TallySegment[];
  total?: number;
}

export interface CompareRow {
  label: string;
  text: string;
  tone?: ViewTone;
  language?: string;
}

export interface CodeLines {
  start_line?: number;
  marks?: number[];
}

function object(value: unknown): value is Record<string, unknown> {
  return value !== null && typeof value === 'object' && !Array.isArray(value);
}

function keys(value: Record<string, unknown>, properties: object): boolean {
  return Object.keys(value).every((key) => Object.hasOwn(properties, key));
}

function boundedText(value: unknown, max: number): value is string {
  return typeof value === 'string' && [...value].length <= max;
}

function label(value: unknown, max: number): boolean {
  return boundedText(value, max) && value.trim() !== '';
}

export function isViewTone(value: unknown): value is ViewTone {
  return (LIVE_VOCABULARY.tone as readonly unknown[]).includes(value);
}

function integerAtLeast(value: unknown, minimum: number): value is number {
  return typeof value === 'number' && Number.isInteger(value) && value >= minimum;
}

/** The sum keeps the unfilled part of a bounded tally non-negative. */
export function validTally(value: Record<string, unknown>): value is Record<string, unknown> & TallyDetail {
  const { segments, total } = value;
  const bounds = schema.tally_segments;
  const shape = schema.tally_segment.properties;
  if (!Array.isArray(segments) || segments.length < bounds.minItems || segments.length > bounds.maxItems ||
    !segments.every((item) => object(item) && keys(item, shape) &&
      label(item.label, shape.label.maxLength) && integerAtLeast(item.count, shape.count.minimum) &&
      isViewTone(item.tone))) return false;
  const sum = tallySum(segments);
  return Number.isFinite(sum) && (total === undefined ||
    (integerAtLeast(total, schema.tally_total.minimum) && sum <= total));
}

export function validCompareRows(value: unknown): value is CompareRow[] {
  const bounds = schema.compare_rows;
  const shape = schema.compare_row.properties;
  return Array.isArray(value) && value.length >= bounds.minItems && value.length <= bounds.maxItems &&
    value.every((item) => object(item) && keys(item, shape) && label(item.label, shape.label.maxLength) &&
      boundedText(item.text, shape.text.maxLength) &&
      (item.tone === undefined || isViewTone(item.tone)) &&
      (item.language === undefined || label(item.language, shape.language.maxLength)));
}

export function validCodeLines(value: Record<string, unknown>): value is Record<string, unknown> & CodeLines {
  const { start_line, marks, text } = value;
  const bounds = schema.code_marks;
  // Each mark is a line of the code: from start_line to start_line + the count of newlines.
  const first = typeof start_line === 'number' ? start_line : 1;
  const end = typeof text === 'string' ? first + 1 + (text.match(/\n/g)?.length ?? 0) : Infinity;
  return (start_line === undefined || integerAtLeast(start_line, schema.code_start_line.minimum)) &&
    (marks === undefined || (Array.isArray(marks) && marks.length <= bounds.maxItems &&
      new Set(marks).size === marks.length &&
      marks.every((mark) => integerAtLeast(mark, bounds.items.minimum) && mark >= first && mark < end)));
}

export function tallySum(segments: readonly TallySegment[]): number {
  return segments.reduce((sum, segment) => sum + segment.count, 0);
}

export function visibleTallySegments(segments: readonly TallySegment[]): readonly TallySegment[] {
  const counted = segments.filter((segment) => segment.count > 0);
  return counted.length ? counted : segments.slice(0, 1);
}
