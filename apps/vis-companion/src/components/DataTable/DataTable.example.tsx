import { Example, Row } from '@/design/Example';
import { DataTable } from './DataTable';

export const group = 'Files and media';

/** The block of a table file: five lines about the file, then its CSV. */
function table(name: string, lines: string[]) {
  const csv = lines.join('\n');
  const size = `${csv.length}B`;
  const columns = lines[0].split(',').length;
  return [`[Table: ${name}]`, name, 'text/csv', `${columns}x${lines.length - 1}`, size, csv].join('\n');
}

const builds = table('builds.csv', [
  'build,branch,seconds,note',
  '101,main,42,',
  '102,main,39,"Cache was warm, so it ran faster"',
  '103,release,118,First run after the update',
]);
const requests = table('requests.csv', [
  'id,path,status,ms',
  ...Array.from({ length: 60 }, (_, at) => `${at + 1},/files/${at % 5},${at % 7 ? 200 : 404},${20 + (at * 13) % 60}`),
]);
const empty = table('empty.csv', ['build,seconds']);

export default function DataTableExample() {
  return (
    <Example component="DataTable" summary="A CSV file as a table: sort, select rows, copy, and turn the pages.">
      <Row label="small"><DataTable body={builds} compact /></Row>
      <Row label="pages">
        <div className="h-80 w-full min-w-0"><DataTable body={requests} compact fill /></div>
      </Row>
      <Row label="no rows"><DataTable body={empty} compact isNameShown={false} /></Row>
    </Example>
  );
}
