import { StoredTurnRow } from '@/scenes/TranscriptRows/TranscriptRows';
import { transcriptColumnClass } from '@/lib/ui/transcript-column';
import { TRANSCRIPT_SCROLLER_CLASS } from '@/lib/ui/transcript-layout';
import type { HeldTurn } from '@/lib/types';

const turn: HeldTurn = {
  turn_id: 'font-preview',
  position: 1,
  status: 'completed',
  request: 'Why does the file list skip żółw.ts? Add a regression test.',
  revisions: [{ id: 'check-file-list', position: 1, revision: 1, status: 'done' }],
  steps: [{
    id: 'check-file-list',
    position: 1,
    revision: 1,
    status: 'done',
    thinking: 'Check the filter against a file name with Polish letters.',
    blocks: [{
      id: 'check-file-list:0',
      index: 0,
      status: 'done',
      code: "await js.run_tests(cwd='.')",
      stdout: '12 tests passed',
      activity: {
        state: 'succeeded',
        counts: { running: 0, succeeded: 1, failed: 0, cancelled: 0 },
        rows: [{
          id: 'files-test', sequence: 1, operation: 'js.run_tests', presenter: 'tests',
          signal: 'verification', state: 'succeeded', summary: 'JavaScript',
          duration_ms: 125, result_summary: '12 tests passed', resources: [], evidence: [],
          presentation: {
            headline: 'JavaScript', summary: '12 passed', verdict: 'passed',
            content: [{
              type: 'tally', total: 12,
              segments: [
                { label: 'passed', count: 12, tone: 'ok' },
                { label: 'failed', count: 0, tone: 'error' },
              ],
            }],
          },
        }],
      },
    }],
  }],
  content: [
    { id: 'filter', type: 'prose', markdown: 'The filter only matched ASCII letters. I changed it to keep **Unicode file names** and added a test for `żółw.ts`.' },
    { id: 'test', type: 'code', language: 'typescript', text: [
      'const names = ["żółw.ts", "O0-lI1.ts"];',
      'for (const name of names) {',
      '  expect(files).toContain(name);',
      '}',
    ].join('\n') },
    { id: 'result', type: 'prose', markdown: 'All 12 tests passed.' },
  ],
};

export function FontPreview() {
  return (
    <div data-transcript-preview className={`${TRANSCRIPT_SCROLLER_CLASS} mx-(--layout-gutter) mb-(--layout-sm) border border-edge-strong bg-ink face-app`} role="region" aria-label="Transcript preview">
      <div className={transcriptColumnClass({ empty: false })} role="feed" aria-label="Session turns">
        <StoredTurnRow turn={turn} feedPosition={1} feedSize={1} settled whole />
      </div>
    </div>
  );
}
