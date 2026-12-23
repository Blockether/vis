import copyCases from '../../../../contract/fixtures/activity-copy.json';
import type { ActivityPresentation, ActivityRow } from '../lib/wire.generated';
import { activityProjectionFromWire } from '../lib/activity';
import { liveViewFromWire } from '../lib/live-view';

const sample = copyCases.find(({ name }) => name === 'shared components in a test presentation')!;
const receipt = activityProjectionFromWire(sample.projection)!.rows[0].presentation!;
const testEvidence = receipt.sections![0];
const lintSample = copyCases.find(({ name }) => name === 'shared code marks in a lint finding')!;
const lintEvidence = activityProjectionFromWire(lintSample.projection)!.rows[0].presentation!.sections![0];

export const SHARED_DETAIL_PROJECTION = sample.projection;
export const SHARED_CODE_PROJECTION = lintSample.projection;
export const SHARED_DETAIL_VIEW = liveViewFromWire({
  id: 'shared-components',
  title: 'Shared components',
  nodes: [...receipt.content, ...testEvidence.content, ...lintEvidence.content].map((block, index) => ({
    ...block, id: `result-${index}`,
  })),
})!;

function run(id: string, operation: string, duration_ms: number, presentation: ActivityPresentation, state: ActivityRow['state'] = 'succeeded') {
  return activityProjectionFromWire({
    state,
    counts: { running: 0, succeeded: 0, failed: 0, cancelled: 0, [state]: 1 },
    rows: [{ id, sequence: 1, operation, duration_ms, presenter: 'generic', signal: 'observation',
      state, summary: '', resources: [], evidence: [], presentation }],
  })!;
}

export const RUST_TESTS = run('rust-tests', 'rs.run_tests', 14200, {
  headline: 'Rust tests',
  summary: '',
  verdict: 'failed',
  content: [{
    type: 'tally', segments: [
      { label: 'passed', count: 41, tone: 'ok' }, { label: 'failed', count: 1, tone: 'error' },
      { label: 'skipped', count: 0, tone: 'idle' },
    ],
  }],
  sections: [{ ...testEvidence, summary: '[runtime_test.rs:103](https://example.com/src/runtime_test.rs#L103)', summary_format: 'markdown', content: testEvidence.content }],
});

export const PYTHON_TESTS = run('python-tests', 'py.run_tests', 2800, {
  headline: 'Python tests',
  summary: '',
  content: [
    { type: 'tally', segments: [{ label: 'passed', count: 128, tone: 'ok' }, { label: 'skipped', count: 3, tone: 'idle' }] },
    { type: 'badge', badges: [{ id: 'database', label: 'needs postgres ×2', tone: 'warn' }, { id: 'platform', label: 'win32 only' }] },
  ],
});

export const NODE_TESTS = run('node-tests', 'js.run_tests', 630, {
  headline: 'Node tests',
  summary: '',
  verdict: 'failed',
  content: [{
    type: 'tally', total: 14, segments: [{ label: 'passed', count: 12, tone: 'ok' }, { label: 'failed', count: 1, tone: 'error' }],
  }],
  sections: [{
    headline: 'keeps the active profile', trail: ['session', 'restore'], summary: 'profiles.test.ts:28',
    content: [{ type: 'diff', text: '- active: true\n+ active: false' }],
  }],
});

export const LINT_RESULT = run('lint-result', 'rs.check', 800, {
  headline: 'Lint', summary: '', verdict: 'failed',
  content: [{ type: 'badge', badges: [
    { id: 'errors', label: '2 errors', tone: 'error' }, { id: 'warnings', label: '3 warnings', tone: 'warn' },
    { id: 'files', label: '41 files' },
  ] }],
  sections: [{
    headline: 'gateway/state.rs', trail: ['crates/gateway'], summary: '2 errors', content: [
      { type: 'compare', rows: [{ label: 'error', text: 'cannot find value `sesion_id` in this scope', tone: 'error' }] },
      { type: 'code', language: 'rust', start_line: 9617, marks: [9617], text: 'if let Some(tree) = export(db, sesion_id) {' },
      { type: 'text', text: 'this function takes 2 arguments but 3 arguments were supplied' },
    ],
  }, {
    headline: 'util.rs', trail: ['crates/gateway'], summary: '3 warnings', content: [
      { type: 'text', text: 'unused variables: `done`, `index`, `state`' },
    ],
  }],
});

export const REPL_RESULT = run('repl-result', 'py.repl_eval', 38, {
  headline: 'Evaluate', summary: '', content: [
    { type: 'code', text: '>>> Counter(run.status for run in runs)', language: 'python' },
    { type: 'compare', rows: [
      { label: 'value', text: "Counter({'passed': 41, 'failed': 1, None: 3})", language: 'python', tone: 'ok' },
      { label: 'type', text: 'Counter · 3 keys' },
      { label: 'stdout', text: 'loading 42 runs…' },
    ] },
  ],
});

export const BUILD_RESULT = run('build-result', 'bash', 102000, {
  headline: 'Build release', summary: '', content: [
    { type: 'steps', steps: [
      { id: 'resolve', label: 'Resolve crates', tone: 'ok', detail: '18 s' },
      { id: 'compile', label: 'Compile crates', tone: 'ok', detail: '412 crates · 51 s' },
      { id: 'optimize', label: 'Optimize', tone: 'running', detail: '33 s' },
      { id: 'link', label: 'Link binary', tone: 'idle' },
    ] },
    { type: 'progress', label: 'Release build', value: 64, total: 100 },
    { type: 'compare', rows: [{ label: 'peak RSS', text: '9.8 GB' }, { label: 'warnings', text: '0', tone: 'ok' }] },
  ],
}, 'running');
