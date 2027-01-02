import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { TableDocument } from './TableDocument';

export const group = 'Files and media';

const usage = new Blob([['month,sessions,minutes', 'April,42,310', 'May,57,402', 'June,61,455'].join('\n')]);
const empty = new Blob(['month\tsessions']);
const broken = Object.assign(new Blob(), { text: () => Promise.reject(new Error('Gone')) });

const frame = 'h-48 w-full min-w-0';

export default function TableDocumentExample() {
  const mode = useVariants('CSV', 'Empty TSV', 'Error');
  const tsv = mode.selected === 'Empty TSV';
  const blob = tsv ? empty : mode.selected === 'Error' ? broken : usage;
  const name = tsv ? 'empty.tsv' : mode.selected === 'Error' ? 'lost.csv' : 'usage.csv';
  return (
    <Example component="TableDocument" summary="Opens a CSV or TSV file as a table that fills its parent." variants={mode}>
      <div className={frame}>
        <TableDocument key={mode.selected} blob={blob} name={name} mediaType={tsv ? 'text/tab-separated-values' : 'text/csv'}
          sizeLabel={blob.size + 'B'} />
      </div>
    </Example>
  );
}
