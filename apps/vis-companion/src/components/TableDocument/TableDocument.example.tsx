import { Example, Row } from '@/design/Example';
import { TableDocument } from './TableDocument';

export const group = 'Files and media';

const usage = new Blob([['month,sessions,minutes', 'April,42,310', 'May,57,402', 'June,61,455'].join('\n')]);
const empty = new Blob(['month\tsessions']);
const broken = Object.assign(new Blob(), { text: () => Promise.reject(new Error('Gone')) });

const frame = 'h-48 w-full min-w-0';

export default function TableDocumentExample() {
  return (
    <Example component="TableDocument" summary="Opens a CSV or TSV file as a table that fills its parent.">
      <Row label="csv"><div className={frame}><TableDocument blob={usage} name="usage.csv" mediaType="text/csv" sizeLabel={`${usage.size}B`} /></div></Row>
      <Row label="tsv, no rows">
        <div className={frame}><TableDocument blob={empty} name="empty.tsv" mediaType="text/tab-separated-values" sizeLabel={`${empty.size}B`} /></div>
      </Row>
      <Row label="cannot read"><div className="w-full border border-edge"><TableDocument blob={broken} name="lost.csv" mediaType="text/csv" sizeLabel="0B" /></div></Row>
    </Example>
  );
}
