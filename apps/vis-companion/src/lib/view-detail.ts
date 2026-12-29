import viewSchema from '../../../../contract/schema/view.json';

import { LIVE_VOCABULARY } from './live-vocabulary.generated';
import { record, type Unchecked } from './unchecked';
import type { ViewComponentOf } from './view';
import type { ViewCompareRow, ViewTallySegment, ViewTone } from './wire.generated';

const schema = viewSchema.$defs;

/** The counts of a tally, in a view and in an activity. */
export type TallyDetail = Pick<ViewComponentOf<'tally'>, 'segments' | 'total'>;

/** The line numbers of a code block, in a view and in an activity. */
export type CodeLines = Pick<ViewComponentOf<'code'>, 'start_line' | 'marks'>;

function keys(value: object, properties: object): boolean {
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

function isSegment(value: unknown, shape: typeof schema.tally_segment.properties): value is ViewTallySegment {
  const segment = record<ViewTallySegment>(value);
  return segment !== null && keys(segment, shape) && label(segment.label, shape.label.maxLength) &&
    integerAtLeast(segment.count, shape.count.minimum) && isViewTone(segment.tone);
}

/** The sum keeps the unfilled part of a bounded tally non-negative. */
export function validTally<T extends Unchecked<TallyDetail>>(value: T): value is T & TallyDetail {
  const { segments, total } = value;
  const bounds = schema.tally_segments;
  const shape = schema.tally_segment.properties;
  if (!Array.isArray(segments) || segments.length < bounds.minItems || segments.length > bounds.maxItems ||
    !segments.every((item) => isSegment(item, shape))) return false;
  const sum = tallySum(segments);
  return Number.isFinite(sum) && (total === undefined ||
    (integerAtLeast(total, schema.tally_total.minimum) && sum <= total));
}

export function validCompareRows(value: unknown): value is ViewCompareRow[] {
  const bounds = schema.compare_rows;
  const shape = schema.compare_row.properties;
  return Array.isArray(value) && value.length >= bounds.minItems && value.length <= bounds.maxItems &&
    value.every((item) => {
      const row = record<ViewCompareRow>(item);
      return row !== null && keys(row, shape) && label(row.label, shape.label.maxLength) &&
        boundedText(row.text, shape.text.maxLength) &&
        (row.tone === undefined || isViewTone(row.tone)) &&
        (row.language === undefined || label(row.language, shape.language.maxLength));
    });
}

export function validCodeLines<T extends Unchecked<CodeLines & { text: string }>>(value: T): value is T & CodeLines {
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

export function tallySum(segments: readonly ViewTallySegment[]): number {
  return segments.reduce((sum, segment) => sum + segment.count, 0);
}

export function visibleTallySegments(segments: readonly ViewTallySegment[]): readonly ViewTallySegment[] {
  const counted = segments.filter((segment) => segment.count > 0);
  return counted.length ? counted : segments.slice(0, 1);
}
