import { useEffect, useState } from 'react';

import { Text } from '@/components/Text/Text';
import { DataTable } from '@/components/DataTable/DataTable';
import { parseCsv } from '@/components/DataTable/table-data';

/** Read raw CSV/TSV bytes into the same table block used in the transcript. */
export function TableDocument({ blob, name, mediaType, sizeLabel }: {
  blob: Blob;
  name: string;
  mediaType: string;
  sizeLabel: string;
}) {
  const [body, setBody] = useState<string | null>(null);
  useEffect(() => {
    let alive = true;
    blob.text()
      .then((csv) => {
        if (!alive) return;
        const grid = parseCsv(csv);
        const cols = grid.reduce((widest, row) => Math.max(widest, row.length), 0);
        const rows = Math.max(0, grid.length - 1);
        setBody(
          [
            `[Table: ${name} ${rows} rows × ${cols} cols, ${sizeLabel}]`,
            name,
            mediaType,
            `${cols}x${rows}`,
            sizeLabel,
            csv,
          ].join('\n'),
        );
      })
      .catch(() => {
        if (alive) setBody('');
      });
    return () => {
      alive = false;
    };
  }, [blob, name, mediaType, sizeLabel]);

  if (!body)
    return (
      <Text as="p" variant="description" className="px-(--layout-md) py-(--layout-lg) text-center">
        {body === null ? 'Loading…' : 'Cannot read this table.'}
      </Text>
    );
  return <DataTable body={body} compact fill />;
}
