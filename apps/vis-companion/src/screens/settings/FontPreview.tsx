import { lazy, Suspense, useState, type ComponentProps } from 'react';
import { CheckIcon } from '@/components/icons';
import { transcriptColumnClass } from '@/components/transcript-column';
import { TRANSCRIPT_SCROLLER_CLASS } from '@/components/transcript-layout';
import { Button } from '@/components/ui/button';
import { Dialog, DialogContent } from '@/components/ui/dialog';
import { Select } from '@/components/ui/select';
import type { TranscriptTurn } from '@/lib/types';

const StoredTurnRow = lazy(async () => ({
  default: (await import('@/components/TranscriptRows')).StoredTurnRow,
}));

const turn: TranscriptTurn = {
  turn_id: 'font-preview',
  position: 1,
  status: 'completed',
  request: 'Why does the file list skip żółw.ts? Add a regression test.',
  iterations: [{
    id: 'check-file-list',
    thinking: 'Check the filter against a file name with Polish letters.',
    forms: [{
      source: "await bash('npm test -- files.test.ts')",
      stdout: '12 tests passed',
      activity: {
        state: 'succeeded',
        counts: { running: 0, succeeded: 1, failed: 0, cancelled: 0 },
        rows: [{
          id: 'files-test', sequence: 1, operation: 'suite', presenter: 'tests',
          signal: 'verification', state: 'succeeded', summary: 'Tested files.test.ts',
          duration_ms: 125, result_summary: '12 tests passed', resources: [], evidence: [],
          presentation: {
            headline: 'Tested files.test.ts', summary: '12 tests passed',
            content: [{ type: 'text', text: '12 tests passed' }],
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

export function FontPreview({ initial, options, onClose, onApply }: {
  initial: string;
  options: ComponentProps<typeof Select>['options'];
  onClose: () => void;
  onApply: (font: string) => void;
}) {
  const [preset, setPreset] = useState(initial);
  return (
    <Dialog variant="wide" paneClassName="sm:h-auto" onOpenChange={onClose}>
      <DialogContent title="Font preview" onClose={onClose} manageFocus
        band={<Select aria-label="Preview preset" options={options} value={preset}
          className="min-w-0 max-w-full" onValueChange={setPreset} />}
        actions={
          <Button size="icon-band" variant="ghost" aria-label="Apply preset" title="Apply preset"
            disabled={preset === initial} onClick={() => onApply(preset)}>
            <CheckIcon className="size-4" />
          </Button>
        }>
        <div data-font={preset} className={`${TRANSCRIPT_SCROLLER_CLASS} bg-ink face-app`} role="region" aria-label="Transcript">
          <Suspense fallback={<p role="status" className="p-(--layout-gutter) type-description">Loading transcript…</p>}>
            <div className={transcriptColumnClass({ empty: false })} role="feed" aria-label="Session turns">
              <StoredTurnRow turn={turn} feedPosition={1} feedSize={1} settled whole />
            </div>
          </Suspense>
        </div>
      </DialogContent>
    </Dialog>
  );
}
