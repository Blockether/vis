import { useId } from 'react';
import { StoredTurnRow } from '@/components/TranscriptRows';
import { transcriptColumnClass } from '@/components/transcript-column';
import { TRANSCRIPT_SCROLLER_CLASS } from '@/components/transcript-layout';
import type { TranscriptTurn } from '@/lib/types';

const turn: TranscriptTurn = {
  turn_id: 'font-preview',
  position: 1,
  status: 'completed',
  request: 'Why does the file list skip żółw.ts? Add a regression test.',
  iterations: [{
    id: 'check-file-list',
    thinking: 'Check the filter against a file name with Polish letters.',
    forms: [{
      source: "await js.run_tests(cwd='.')",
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

export function FontPreview({ font }: { font: string }) {
  const caption = useId();
  return (
    <div data-transcript-preview data-font={font} className={`${TRANSCRIPT_SCROLLER_CLASS} my-(--layout-sm) bg-foreground/3 [&_.bg-answer]:bg-transparent face-app`} role="region" aria-labelledby={caption}>
      <div className={transcriptColumnClass({ empty: false })} role="feed" aria-label="Session turns">
        <StoredTurnRow turn={turn} feedPosition={1} feedSize={1} settled whole />
      </div>
      <div className="transcript-column mx-auto max-w-3xl pb-(--layout-sm) text-right type-navigation-caption slant-aside text-dialog-hint mouse:max-w-6xl">
        <span id={caption} className="inline-block border border-edge-strong px-(--layout-xs) py-(--layout-pixel)">* sample conversation</span>
      </div>
    </div>
  );
}
