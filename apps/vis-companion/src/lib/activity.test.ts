/** The Activity projection against `internal.activity.core`'s own bounded snapshot. */
import { describe, expect, it } from 'vitest';
import type { ActivityProjection, ActivityRow } from './wire.generated';
import {
  activityContentWithoutError,
  activityCopyText,
  settleActivity,
  argumentGroups,
  operationGroups,
  visibleTargets,
  searchCaption,
  searchDescription,
} from './activity';
import { activityFrom } from '../test-wire';
import groupingCases from '../../../../contract/fixtures/activity-groups.json';
import argumentCases from '../../../../contract/fixtures/activity-arguments.json';
import copyCases from '../../../../contract/fixtures/activity-copy.json';

it.each(copyCases)('portable Activity copy: $name', (sample) => {
  expect(activityCopyText(activityFrom(sample.projection))).toBe(sample.text);
});

it.each(argumentCases)('portable argument grouping: $name', (sample) => {
  const projection = activityFrom(sample.projection);
  expect(
    argumentGroups(projection.rows).map(({ id, rows }) => ({
      id,
      rows: rows.map((row) => row.id),
    })),
  ).toEqual(sample.groups);
});

// Regression #201: the fixtures cover extension headlines and fallback order.
it.each(groupingCases)('portable grouping: $name', (sample) => {
  const projection = activityFrom(sample.projection);
  expect(
    operationGroups(projection.rows).map(({ id, label, rows }) => ({
      id,
      label,
      rows: rows.map((row) => row.id),
    })),
  ).toEqual(sample.groups);
});

const activityProjection = (state: ActivityProjection['state']): ActivityProjection => ({
  state,
  counts: {
    running: state === 'running' ? 1 : 0,
    succeeded: state === 'succeeded' ? 1 : 0,
    failed: state === 'failed' ? 1 : 0,
    cancelled: state === 'cancelled' ? 1 : 0,
  },
  rows: [
    {
      id: 'call-1',
      sequence: 1,
      operation: 'suite',
      presenter: 'tests',
      signal: 'verification',
      state,
      summary: 'suite',
      resources: [],
      evidence: [{ kind: 'arguments', text: 'suite' }],
    },
  ],
});

it('groups a handle receipt by the first call that it holds', () => {
  const page = activityProjection('succeeded');
  const row = { ...page.rows[0]!, handle_id: 'compare-7' };
  const group = { ...row, id: 'group-call-1', children: [row, { ...row, id: 'call-2', sequence: 2 }] };
  expect(operationGroups([group])[0]!.id).toBe('call-1');
  expect(argumentGroups([group])[0]!.id).toBe('call-1');
});

// #218: complete result content must survive copying, not only the headline.
describe('complete Activity presentation content', () => {
  const body = `${'x'.repeat(1_100_000)} final-code-detail`;
  const cell = `${'y'.repeat(300)} final-cell-detail`;
  const columns = Array.from({ length: 17 }, (_, i) => `Field ${i}`);
  const rows = Array.from({ length: 201 }, (_, i) =>
    columns.map((_, j) => (i === 200 && j === 16 ? cell : `${i}-${j}`)),
  );
  const presentation = {
    headline: 'Find builds for review',
    summary: 'Complete build results',
    content: [
      { type: 'code', language: 'text', text: body },
      { type: 'table', columns, rows },
      ...Array.from({ length: 33 }, (_, i) => ({ type: 'text', text: `Detail ${i}` })),
    ],
    sections: Array.from({ length: 9 }, (_, i) => ({
      headline: `Build ${i}`,
      summary: 'Completed',
      content: [{ type: 'text', text: `section-${i}-final-detail` }],
    })),
  };
  const page = activityProjection('succeeded');
  const row = { ...page.rows[0], presentation };

  it('retains all large blocks, table cells and sections in the copy', () => {
    const copied = activityCopyText(activityFrom({ ...page, rows: [row] }));
    expect(copied).toContain(body);
    expect(copied).toContain(cell);
    expect(copied).toContain('Detail 32');
    expect(copied).toContain('section-8-final-detail');
    expect(copied).not.toContain('Details truncated');
  });

});

describe('settling a snapshot its form outlived', () => {
  const row = (id: string, state: ActivityRow['state'], children?: ActivityRow[]): ActivityRow => ({
    id,
    sequence: 0,
    operation: 'suite',
    presenter: 'tests',
    signal: 'verification',
    state,
    summary: id,
    fallback: { headline: state === 'running' ? 'Running tests' : 'Ran tests' },
    resources: [],
    evidence: [],
    ...(children ? { children } : {}),
  });
  const snapshot: ActivityProjection = {
    state: 'running',
    counts: { running: 2, succeeded: 1, failed: 0, cancelled: 0 },
    rows: [row('done', 'succeeded'), row('group', 'running', [row('child', 'running')])],
  };

  const outcomes = ['failed', 'cancelled'] as const;

  it.each(outcomes)('closes every running row as %s, as the engine does', (outcome) => {
    const settled = settleActivity(snapshot, outcome);

    expect(settled.state).toBe(outcome);
    expect(settled.counts).toEqual({
      running: 0,
      succeeded: 1,
      failed: 0,
      cancelled: 0,
      [outcome]: 2,
    });
    expect(settled.rows.map((each) => each.state)).toEqual(['succeeded', outcome]);
    expect(settled.rows[1].children?.[0].state).toBe(outcome);
    expect(settled.rows[0].fallback?.headline).toBe('Ran tests');
    expect(settled.rows[1].fallback).toBeUndefined();
    expect(settled.rows[1].children?.[0].fallback).toBeUndefined();
    // The wire snapshot stays untouched.
    expect(snapshot.counts.running).toBe(2);
    expect(snapshot.rows[1].state).toBe('running');
  });
});

// #376: the error box shows a failure once; content that only repeats it is dropped.
describe('activityContentWithoutError', () => {
  it('drops repeated text across shortened paths and keeps everything else', () => {
    const content = [
      { type: 'text' as const, text: 'Collecting tests' },
      { type: 'heading' as const, text: 'Error' },
      { type: 'code' as const, text: 'file not found: /Users/me/proj/tests/test_a.py\n… truncated' },
    ];
    const error = 'RuntimeError: file not found: ~/proj/tests/test_a.py and more';

    expect(activityContentWithoutError(content, error)).toEqual([content[0]]);
    expect(activityContentWithoutError(content, undefined)).toBe(content);
    expect(activityContentWithoutError(content, 'something else')).toBe(content);
  });
});

it('fits whole targets and the remaining count at each available width', () => {
  const names = ['one', 'two', 'three', 'four'];
  const count = (width: number) => visibleTargets(names, text => text.length <= width);
  expect(count(2)).toBe(1);
  expect(count('one, two +2'.length - 1)).toBe(1);
  expect(count('one, two +2'.length)).toBe(2);
  expect(count('one, two, three +1'.length)).toBe(3);
  expect(count(names.join(', ').length)).toBe(4);
  expect(count(3)).toBe(1);
});

it('describes literal searches and declarations without inventing definitions from wildcards', () => {
  expect(searchCaption('path/to/index.ts')).toBe('path/to/index.ts');
  expect(searchCaption(String.raw`\bopenPath\b\s*[=(:] | openReviewPath`)).toBe('openPath, openReviewPath');
  expect(searchCaption(String.raw`^(pub(\(crate\))? )?fn \w+ | paths | Resource`)).toBe('paths, Resource');
  expect(searchCaption(String.raw`\d{2,4}\s*`)).toBe('Pattern in files');
  expect(searchDescription(['^export (function|const) (parseFile|openFile)', 'FileUrlLink'])).toEqual([
    { prefix: 'Definitions of ', names: ['parseFile'] },
    { prefix: ' and mentions of ', names: ['FileUrlLink'] },
  ]);
});
