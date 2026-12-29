/** The Activity projection against `internal.activity.core`'s own bounded snapshot. */
import { describe, expect, it } from 'vitest';
import type { ActivityProjection, ActivityRow } from './wire.generated';
import {
  activityContentWithoutError,
  activityCopyText,
  settleActivity,
  argumentGroups,
  operationGroups,
  activityProjectionFromWire,
  ACTIVITY_PRESENTERS,
  ACTIVITY_SIGNALS,
  ACTIVITY_STATES,
  ACTIVITY_TEXT_FORMATS,
  ACTIVITY_VERDICTS,
} from './activity';
import contract from '../../../../contract/schema/activity.json';
import cases from '../../../../contract/fixtures/activity-cases.json';
import groupingCases from '../../../../contract/fixtures/activity-groups.json';
import argumentCases from '../../../../contract/fixtures/activity-arguments.json';
import copyCases from '../../../../contract/fixtures/activity-copy.json';

it('uses the canonical vocabulary and verdicts', () => {
  expect(ACTIVITY_PRESENTERS).toEqual(contract.$defs.presenter.enum);
  expect(ACTIVITY_SIGNALS).toEqual(contract.$defs.signal.enum);
  expect(ACTIVITY_STATES).toEqual(contract.$defs.state.enum);
  expect(ACTIVITY_TEXT_FORMATS).toEqual(contract.$defs.text_format.enum);
  expect(ACTIVITY_VERDICTS).toEqual(contract.$defs.verdict.enum);
});

it.each(copyCases)('portable Activity copy: $name', (sample) => {
  const projection = activityProjectionFromWire(sample.projection);
  expect(activityCopyText(projection!)).toBe(sample.text);
});

it.each(argumentCases)('portable argument grouping: $name', (sample) => {
  const projection = activityProjectionFromWire(sample.projection);
  expect(projection).toEqual(sample.projection);
  expect(
    argumentGroups(projection!.rows).map(({ id, rows }) => ({
      id,
      rows: rows.map((row) => row.id),
    })),
  ).toEqual(sample.groups);
});

// Regression #201: the fixtures cover extension headlines and fallback order.
it.each(groupingCases)('portable grouping: $name', (sample) => {
  const projection = activityProjectionFromWire(sample.projection);
  expect(
    operationGroups(projection!.rows).map(({ id, label, rows }) => ({
      id,
      label,
      rows: rows.map((row) => row.id),
    })),
  ).toEqual(sample.groups);
  expect(projection).toEqual(sample.projection);
});

const activityProjection = (
  state: 'running' | 'succeeded' | 'failed' | 'cancelled' = 'running',
) => ({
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

describe('canonical Activity admission across SDK, engine and surfaces', () => {
  // These cases test gateway policy, not the shape needed to display the receipt.
  const gatewayOnly = new Set([
    'headline-utf8-byte-bound', 'presentation-rejects-lifecycle',
    'sections-reject-nesting', 'sections-reject-verdict',
  ]);
  it.each(cases)('$name', (sample) => {
    expect(activityProjectionFromWire(sample.projection)).toEqual(
      sample.valid || gatewayOnly.has(sample.name) ? sample.projection : null,
    );
  });
});

describe("one form's Activity read off the wire", () => {

  it('keeps the checkout warning separate from a passing test count', () => {
    const run = activityProjection('succeeded');
    const presentation = {
      headline: 'Rust', summary: '1 passed', aside: 'Checkout changed',
      content: [{ type: 'tally', segments: [{ label: 'passed', count: 1, tone: 'ok' }], total: 1 }],
    };
    const receipt = { ...run, rows: [{ ...run.rows[0], presentation }] };
    expect(activityProjectionFromWire(receipt)?.rows[0].presentation).toEqual(presentation);
  });

  it('reads a generic handle receipt without replacing its invocation identities', () => {
    const projection = activityProjection('succeeded');
    const row = { ...projection.rows[0], handle_id: 'compare-7' };
    const children = [row, { ...row, id: 'call-2', sequence: 2 }];
    const grouped = {
      ...projection,
      counts: { running: 0, succeeded: 2, failed: 0, cancelled: 0 },
      rows: [{ ...row, id: 'group-call-1', children }],
    };
    const parsed = activityProjectionFromWire(grouped);
    expect(parsed).toEqual(grouped);
    expect(parsed?.rows[0].handle_id).toBe('compare-7');
    expect(parsed?.rows[0].children?.map((child) => child.handle_id)).toEqual([
      'compare-7',
      'compare-7',
    ]);
    expect(operationGroups(parsed!.rows)[0].id).toBe('call-1');
    expect(argumentGroups(parsed!.rows)[0].id).toBe('call-1');
    expect(
      activityProjectionFromWire({ ...grouped, rows: [{ ...grouped.rows[0], handle_id: '' }] }),
    ).toBeNull();
    for (const invalid of ['界'.repeat(171), 'line\u0000break']) {
      expect(
        activityProjectionFromWire({ ...grouped, rows: [{ ...grouped.rows[0], handle_id: invalid }] }),
      ).toBeNull();
    }
    const authored = {
      ...projection,
      rows: [
        {
          ...projection.rows[0],
          presentation: {
            headline: 'Checking visual differences',
            summary: 'Done',
            content: [],
            handle_id: 'compare-7',
          },
        },
      ],
    };
    expect(activityProjectionFromWire(authored)).toEqual(authored);
    expect(
      activityProjectionFromWire({
        ...authored,
        rows: [
          {
            ...authored.rows[0],
            presentation: { ...authored.rows[0].presentation, handle_id: '界'.repeat(171) },
          },
        ],
      }),
    ).toBeNull();
  });

  it('reads structured diff evidence and rejects incomplete lines', () => {
    const projection = activityProjection();
    const diff = {
      kind: 'diff',
      text: 'fixture.rs',
      lines: [
        { kind: 'hunk', text: '@@ -1 +1 @@' },
        { kind: 'deletion', text: '[REDACTED]', is_redacted: true },
        { kind: 'addition', text: 'after' },
      ],
      additions: 0,
      deletions: 0,
      modifications: 1,
      is_truncated: true,
      is_redacted: true,
    };
    const withDiff = {
      ...projection,
      rows: [{ ...projection.rows[0], evidence: [diff] }],
    };
    expect(activityProjectionFromWire(withDiff)?.rows[0].evidence[0]).toEqual(diff);
    expect(
      activityProjectionFromWire({
        ...withDiff,
        rows: [
          {
            ...withDiff.rows[0],
            evidence: [{ ...diff, lines: [{ kind: 'addition' }] }],
          },
        ],
      }),
    ).toBeNull();
  });

  const projection = activityProjection();
  const [row] = projection.rows;

  it.each([
    ['missing projection', undefined],
    ['retired schema version', { ...projection, schema_version: 1 }],
    ['retired anchor', { ...projection, anchor: { iteration: 1, form_index: 0 } }],
    ['extra field', { ...projection, extra: true }],
    ['extra count', { ...projection, counts: { ...projection.counts, total: 1 } }],
    ['fractional duration', { ...projection, rows: [{ ...row, duration_ms: 1.5 }] }],
  ])('rejects an Activity projection with %s', (_name, input) => {
    expect(activityProjectionFromWire(input)).toBeNull();
  });

  it('carries a per-field text format and refuses one it does not know', () => {
    const projection = activityProjection();
    const row = projection.rows[0];
    const marked = {
      ...projection,
      rows: [
        {
          ...row,
          summary_format: 'inline',
          result_summary: 'wrote `a.rs`',
          result_format: 'markdown',
        },
      ],
    };

    expect(activityProjectionFromWire(marked)?.rows[0].summary_format).toBe('inline');
    expect(activityProjectionFromWire(marked)?.rows[0].result_format).toBe('markdown');
    // A row with no flag stays plain text; the app never guesses a format.
    expect(activityProjectionFromWire(projection)?.rows[0].summary_format).toBeUndefined();
    expect(
      activityProjectionFromWire({
        ...projection,
        rows: [{ ...row, summary_format: 'html' }],
      }),
    ).toBeNull();
    expect(
      activityProjectionFromWire({
        ...projection,
        rows: [{ ...row, result_format: true }],
      }),
    ).toBeNull();
  });
});

// #212: the gateway chooses the size of a receipt; the device only checks its shape.
it('reads a receipt of any size and refuses a repeated id', () => {
  const page = activityProjection('succeeded');
  const row = page.rows[0];
  const many = (prefix: string, length: number) =>
    Array.from({ length }, (_, i) => ({ ...row, id: `${prefix}-${i}`, sequence: i + 1 }));
  expect(activityProjectionFromWire({ ...page, rows: many('call', 33) })?.rows).toHaveLength(33);
  const children = many('nested', 32);
  const group = { ...row, id: 'group', operation: 'cat', children };
  expect(activityProjectionFromWire({ ...page, rows: [group] })?.rows[0].children).toHaveLength(32);
  expect(activityProjectionFromWire({ ...page, rows: [{ ...group, id: children[0].id }] })).toBeNull();
});

// #218: complete result content must survive admission and copying, not only the headline.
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

  it('retains all large blocks, table cells and sections through parsing and copying', () => {
    const parsed = activityProjectionFromWire({ ...page, rows: [row] });
    expect(parsed!.rows[0].presentation).toEqual(presentation);
    const copied = activityCopyText(parsed!);
    expect(copied).toContain(body);
    expect(copied).toContain(cell);
    expect(copied).toContain('Detail 32');
    expect(copied).toContain('section-8-final-detail');
    expect(copied).not.toContain('Details truncated');
  });

  it('still rejects malformed content rather than treating it as complete evidence', () => {
    for (const content of [
      [{ type: 'code', text: 1 }],
      [{ type: 'table', columns: ['Name', 'Result'], rows: [['missing result']] }],
      // BLO-172: one path per row, or the press opens the wrong file.
      [{ type: 'table', columns: ['Name'], rows: [['a.rs'], ['b.rs']], paths: ['/w/a.rs'] }],
      [{ type: 'table', columns: ['Name'], rows: [['a.rs']], paths: [7] }],
      [{ type: 'progress', label: 'Builds', value: 3, total: 2 }],
    ]) {
      expect(
        activityProjectionFromWire({
          ...page,
          rows: [{ ...row, presentation: { ...presentation, content } }],
        }),
      ).toBeNull();
    }
  });

  it('keeps the path a listed row names, so the client can open that file', () => {
    const content = [
      { type: 'table', columns: ['Name'], rows: [['a.rs'], ['util/']], paths: ['/w/a.rs', ''] },
    ];
    const parsed = activityProjectionFromWire({
      ...page,
      rows: [{ ...row, presentation: { ...presentation, content } }],
    });
    expect(parsed!.rows[0]!.presentation?.content).toEqual(content);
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
