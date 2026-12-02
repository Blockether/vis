import copyCases from '../../../../packages/vis-contract/resources/vis-contract/fixtures/activity-copy.json';
import { activityProjectionFromWire, type ActivityPresentation, type ActivityRow } from '../lib/activity';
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

export const CLOJURE_TESTS = run('clojure-tests', 'clj.run_tests', 14200, {
  headline: 'Clojure tests',
  aside: 'lazytest',
  summary: '',
  verdict: 'failed',
  content: [{
    type: 'tally', segments: [
      { label: 'passed', count: 41, tone: 'ok' }, { label: 'failed', count: 1, tone: 'error' },
      { label: 'skipped', count: 0, tone: 'idle' },
    ],
  }],
  sections: [{ ...testEvidence, summary: '[runtime_test.clj:103](https://example.com/src/runtime_test.clj#L103)', summary_format: 'markdown', content: testEvidence.content }],
});

export const PYTHON_TESTS = run('python-tests', 'py.run_tests', 2800, {
  headline: 'Python tests',
  aside: 'pytest',
  summary: '',
  content: [
    { type: 'tally', segments: [{ label: 'passed', count: 128, tone: 'ok' }, { label: 'skipped', count: 3, tone: 'idle' }] },
    { type: 'badge', badges: [{ id: 'database', label: 'needs postgres ×2', tone: 'warn' }, { id: 'platform', label: 'win32 only' }] },
  ],
});

export const NODE_TESTS = run('node-tests', 'js.run_tests', 630, {
  headline: 'Node tests',
  aside: 'vitest',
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

export const LINT_RESULT = run('lint-result', 'clj.lint_code', 800, {
  headline: 'Lint', aside: 'clj-kondo', summary: '', verdict: 'failed',
  content: [{ type: 'badge', badges: [
    { id: 'errors', label: '2 errors', tone: 'error' }, { id: 'warnings', label: '3 warnings', tone: 'warn' },
    { id: 'files', label: '41 files' },
  ] }],
  sections: [{
    headline: 'gateway/state.clj', trail: ['src/vis/internal'], summary: '2 errors', content: [
      { type: 'compare', rows: [{ label: 'error', text: 'Unresolved symbol: sesion-id', tone: 'error' }] },
      { type: 'code', language: 'clojure', start_line: 9617, marks: [9617], text: '(when-let [tree (export db sesion-id)])' },
      { type: 'text', text: 'Wrong number of args (3) passed to redact' },
    ],
  }, {
    headline: 'util.clj', trail: ['src/vis/internal'], summary: '3 warnings', content: [
      { type: 'text', text: 'Unused bindings: done, index, state' },
    ],
  }],
});

export const REPL_RESULT = run('repl-result', 'clj.repl_eval', 38, {
  headline: 'Evaluate', aside: 'clojure · nrepl', summary: '', content: [
    { type: 'code', text: 'user=> (frequencies (map :status runs))', language: 'clojure' },
    { type: 'compare', rows: [
      { label: 'value', text: '{:passed 41 :failed 1 nil 3}', language: 'clojure', tone: 'ok' },
      { label: 'type', text: 'PersistentArrayMap · 3 keys' },
      { label: 'stdout', text: 'loading 42 runs…' },
    ] },
  ],
});

export const BUILD_RESULT = run('build-result', 'shell', 102000, {
  headline: 'Build native', aside: 'graalvm ce 25', summary: '', content: [
    { type: 'steps', steps: [
      { id: 'compile', label: 'Compile Clojure', tone: 'ok', detail: '18 s' },
      { id: 'analysis', label: 'Analysis', tone: 'ok', detail: '41 203 types · 51 s' },
      { id: 'methods', label: 'Compile methods', tone: 'running', detail: '33 s' },
      { id: 'link', label: 'Link image', tone: 'idle' },
    ] },
    { type: 'progress', label: 'Native build', value: 64, total: 100 },
    { type: 'compare', rows: [{ label: 'peak RSS', text: '9.8 GB' }, { label: 'reflection', text: '0 warnings', tone: 'ok' }] },
  ],
}, 'running');
