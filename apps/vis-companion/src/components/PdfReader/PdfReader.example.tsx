import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Dialog, DialogContent } from '@/components/Dialog/Dialog';
import { Example } from '@/design/Example';
import type { PdfRangeSource } from '@/lib/pdf-annotate';
import { PdfReader } from './PdfReader';

export const group = 'Files and media';

const stream = (text: string) => `<< /Length ${text.length} >>\nstream\n${text}\nendstream`;
const page = (title: string, bars: number[]) => stream([
  `BT /F1 20 Tf 40 340 Td (${title}) Tj ET`,
  ...bars.map((height, at) => `0.27 0.51 0.71 rg ${40 + at * 60} 60 40 ${height} re f`),
].join('\n'));

/** A PDF of two pages with the table of offsets that a reader needs. */
function report(): PdfRangeSource {
  const objects = [
    '<< /Type /Catalog /Pages 2 0 R >>',
    '<< /Type /Pages /Count 2 /Kids [3 0 R 4 0 R] /MediaBox [0 0 300 400] /Resources << /Font << /F1 7 0 R >> >> >>',
    '<< /Type /Page /Parent 2 0 R /Contents 5 0 R >>',
    '<< /Type /Page /Parent 2 0 R /Contents 6 0 R >>',
    page('Builds in June', [90, 140, 120, 200]),
    page('Builds in July', [120, 180, 220, 240]),
    '<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>',
  ];
  let file = '%PDF-1.4\n';
  const offsets = objects.map((body, at) => {
    const offset = file.length;
    file += `${at + 1} 0 obj\n${body}\nendobj\n`;
    return `${String(offset).padStart(10, '0')} 00000 n \n`;
  });
  const table = file.length;
  file += `xref\n0 8\n0000000000 65535 f \n${offsets.join('')}trailer\n<< /Size 8 /Root 1 0 R >>\nstartxref\n${table}\n%%EOF`;
  const bytes = new TextEncoder().encode(file);
  return { length: bytes.length, read: async (begin, end) => bytes.slice(begin, end).buffer };
}

const files = {
  'builds.pdf': report(),
  'lost.pdf': { length: 100, read: async () => { throw new Error('Gone'); } },
} satisfies Record<string, PdfRangeSource>;

export default function PdfReaderExample() {
  const [name, setName] = useState<keyof typeof files>();
  const close = () => setName(undefined);
  return (
    <Example component="PdfReader" summary="A PDF, page by page. Swipe, or use the arrow keys, to turn the page.">
      <Button aria-haspopup="dialog" onClick={() => setName('builds.pdf')}>Open a PDF</Button>
      <Button variant="outline" aria-haspopup="dialog" onClick={() => setName('lost.pdf')}>Open a lost PDF</Button>
      {name && (
        <PdfReader name={name} range={files[name]} chrome={({ actions, note, body }) => (
          <Dialog variant="full" onOpenChange={close}>
            <DialogContent title={name} subtitle={note} actions={actions} manageFocus onClose={close}>
              <div className="relative flex h-full min-h-0 flex-col">{body}</div>
            </DialogContent>
          </Dialog>
        )} />
      )}
    </Example>
  );
}
