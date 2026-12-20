/**
 * A ZIP archive opened in the app: its entries, a preview of one text or image entry,
 * and the original bytes of each entry.
 *
 * The bytes never leave the device for this. `lib/zip` reads the central directory, and
 * an entry is inflated only when the person selects it.
 */

import { useEffect, useState } from 'react';
import { attachmentBytes } from '../lib/artifacts';
import {
  canExtractZipEntry,
  extractZipEntry,
  readZipEntries,
  type ZipEntry,
} from '../lib/zip';
import { DataTable, parseCsv } from './DataTable';
import { ChevronIcon } from './icons';
import { MediaShareButton } from './Media';
import { TextBody } from './TextArtifact';
import { CollapsibleContent } from '@/components/ui/collapsible';
import { Item } from '@/components/ui/item';
import { Text } from '@/components/ui/text';

const TEXT_EXTENSIONS = new Set([
  'txt', 'md', 'markdown', 'csv', 'tsv', 'json', 'jsonl', 'ndjson', 'log', 'xml', 'html', 'htm',
  'css', 'js', 'mjs', 'ts', 'tsx', 'jsx', 'py', 'clj', 'cljs', 'cljc', 'edn', 'yml', 'yaml',
  'toml', 'ini', 'sh', 'sql', 'rs', 'java', 'go', 'rb', 'c', 'h', 'cpp', 'svg',
]);
const IMAGE_MEDIA: Record<string, string> = {
  png: 'image/png',
  jpg: 'image/jpeg',
  jpeg: 'image/jpeg',
  gif: 'image/gif',
  webp: 'image/webp',
  avif: 'image/avif',
};
const TEXT_PREVIEW_BYTES = 200_000;

/** The preview starts under the file name: the row gutter, the chevron and its gap. */
const PREVIEW_EDGE = 'pb-(--layout-md) pl-(--layout-nested) pr-(--layout-gutter)';

function extensionOf(name: string): string {
  const base = name.split('/').pop() ?? '';
  const dot = base.lastIndexOf('.');
  return dot > 0 ? base.slice(dot + 1).toLowerCase() : '';
}

/** The media type of an entry, from its extension. */
export function zipEntryMediaType(name: string): string {
  const extension = extensionOf(name);
  if (IMAGE_MEDIA[extension]) return IMAGE_MEDIA[extension];
  if (extension === 'zip') return 'application/zip';
  if (extension === 'md' || extension === 'markdown') return 'text/markdown';
  if (extension === 'csv') return 'text/csv';
  if (extension === 'tsv') return 'text/tab-separated-values';
  if (TEXT_EXTENSIONS.has(extension)) return 'text/plain';
  return 'application/octet-stream';
}

/** The `vis-table` block that `DataTable` reads: five header lines, then the CSV. */
function tableBlock(entry: ZipEntry, media: string, csv: string): string {
  const grid = parseCsv(csv);
  const cols = grid.reduce((widest, row) => Math.max(widest, row.length), 0);
  const rows = Math.max(0, grid.length - 1);
  const name = entry.name.split('/').pop() || entry.name;
  const size = attachmentBytes(entry.size);
  return [`[Table: ${name} ${rows} rows × ${cols} cols, ${size}]`, name, media, `${cols}x${rows}`, size, csv].join(
    '\n',
  );
}

type Preview =
  | { kind: 'text'; text: string; truncated: boolean }
  | { kind: 'image'; url: string }
  | { kind: 'none'; reason: string };

function EntryPreview({ buffer, entry }: { buffer: ArrayBuffer; entry: ZipEntry }) {
  const media = zipEntryMediaType(entry.name);
  let reason: string | undefined;
  if (!canExtractZipEntry(entry)) {
    reason = entry.encrypted ? 'This entry is encrypted.' : 'This entry cannot be opened in the app.';
  } else if (media.startsWith('text/') && entry.size > TEXT_PREVIEW_BYTES * 20) {
    reason = 'File too large to preview. Save the file to read it.';
  } else if (!media.startsWith('text/') && !media.startsWith('image/')) {
    reason = 'No preview for this file type. Save the file to open it.';
  }
  if (reason) return <Text as="p" variant="description" className={PREVIEW_EDGE}>{reason}</Text>;
  return <ExtractedPreview buffer={buffer} entry={entry} media={media} />;
}

function ExtractedPreview({ buffer, entry, media }: { buffer: ArrayBuffer; entry: ZipEntry; media: string }) {
  const [preview, setPreview] = useState<Preview | null>(null);
  useEffect(() => {
    let live = true;
    let url = '';
    extractZipEntry(buffer, entry)
      .then((bytes) => {
        if (!live) return;
        if (media.startsWith('image/')) {
          url = URL.createObjectURL(new Blob([bytes], { type: media }));
          setPreview({ kind: 'image', url });
          return;
        }
        const truncated = bytes.byteLength > TEXT_PREVIEW_BYTES;
        const text = new TextDecoder('utf-8').decode(truncated ? bytes.subarray(0, TEXT_PREVIEW_BYTES) : bytes);
        setPreview({ kind: 'text', text, truncated });
      })
      .catch((error: unknown) => {
        if (live) setPreview({ kind: 'none', reason: error instanceof Error ? error.message : 'This entry could not be read.' });
      });
    return () => {
      live = false;
      if (url) URL.revokeObjectURL(url);
    };
  }, [buffer, entry, media]);

  if (!preview) return <Text as="p" variant="description" className={`${PREVIEW_EDGE} pt-(--layout-md) text-center`}>Loading…</Text>;
  if (preview.kind === 'image') {
    return (
      <div className={PREVIEW_EDGE}>
        <img src={preview.url} alt={entry.name} className="max-h-96 max-w-full border border-edge-strong object-contain" />
      </div>
    );
  }
  if (preview.kind === 'text') {
    // The same readers as an opened artifact: a note renders as a document, a table as a
    // table, and other text keeps its own line breaks.
    // The table draws its own frame, so only other text gets one here: one frame, never two.
    const body =
      media === 'text/csv' || media === 'text/tab-separated-values' ? (
        <DataTable body={tableBlock(entry, media, preview.text)} compact isNameShown={false} />
      ) : (
        <div className="my-(--layout-sm) max-h-96 overflow-auto border border-edge-strong">
          <TextBody text={preview.text} mime={media} name={entry.name} />
        </div>
      );
    return (
      <div className={PREVIEW_EDGE}>
        {body}
        {preview.truncated ? (
          <Text as="p" variant="description" className="pt-(--layout-compact)">Partial preview. Save the file to read the rest.</Text>
        ) : null}
      </div>
    );
  }
  return <Text as="p" variant="description" className={PREVIEW_EDGE}>{preview.reason}</Text>;
}

/** The entries of one ZIP archive, readable and savable one by one. */
export function ZipArchive({ blob, name }: { blob: Blob; name: string }) {
  const [archive, setArchive] = useState<{ buffer: ArrayBuffer; entries: ZipEntry[] } | null>(null);
  const [error, setError] = useState('');
  const [selected, setSelected] = useState<string | null>(null);

  useEffect(() => {
    let live = true;
    blob
      .arrayBuffer()
      .then((buffer) => {
        const entries = readZipEntries(buffer).filter((entry) => !entry.directory);
        if (live) setArchive({ buffer, entries });
      })
      .catch((reason: unknown) => {
        if (live) setError(reason instanceof Error ? reason.message : 'This archive could not be read.');
      });
    return () => {
      live = false;
    };
  }, [blob]);

  if (error) {
    return (
      <p role="alert" className="face-app type-caption text-dialog-hint">
        {`${name} could not be read: ${error} Save the archive to open it in another app.`}
      </p>
    );
  }
  if (!archive) return <Text as="p" variant="description" className="py-(--layout-lg) text-center">Reading archive…</Text>;

  const total = archive.entries.reduce((sum, entry) => sum + entry.size, 0);
  const count = archive.entries.length;
  return (
    <div className="-mx-(--layout-md) sm:-mx-(--layout-lg)">
      {count > 0 ? (
        <Text as="p" variant="meta" className="px-(--layout-gutter) pb-(--layout-md)">
          {`${count} ${count === 1 ? 'file' : 'files'}, ${attachmentBytes(total)} unpacked`}
        </Text>
      ) : (
        <Text as="p" variant="description" className="px-(--layout-md) py-(--layout-lg) text-center">Empty archive.</Text>
      )}
      <ul aria-label={`Files in ${name}`} className={count > 0 ? 'border-t border-edge-strong' : ''}>
        {archive.entries.map((entry) => {
          const isOpen = selected === entry.name;
          const media = zipEntryMediaType(entry.name);
          return (
            <li key={`${entry.offset}:${entry.name}`} className="border-b border-edge">
              <div className="flex items-center gap-(--layout-gap) pr-(--layout-gutter)">
                <Item
                  size="sm"
                  selected={isOpen}
                  aria-expanded={isOpen}
                  className="min-w-0 flex-1"
                  onClick={() => setSelected(isOpen ? null : entry.name)}
                >
                  <span className="flex w-full min-w-0 items-center gap-(--layout-gap) face-app type-caption">
                    <ChevronIcon className={`size-(--layout-icon) shrink-0 ${isOpen ? 'rotate-90' : ''}`} />
                    <span className="min-w-0 flex-1 text-left whitespace-normal [overflow-wrap:anywhere]">{entry.name}</span>
                    <span className="shrink-0 figures-table text-dialog-hint">
                      {entry.encrypted ? 'encrypted' : attachmentBytes(entry.size)}
                    </span>
                  </span>
                </Item>
                {canExtractZipEntry(entry) ? (
                  <MediaShareButton
                    name={entry.name.split('/').pop() || entry.name}
                    mediaType={media}
                    load={async () => new Blob([await extractZipEntry(archive.buffer, entry)], { type: media })}
                  />
                ) : null}
              </div>
              <CollapsibleContent open={isOpen}>{() => <EntryPreview buffer={archive.buffer} entry={entry} />}</CollapsibleContent>
            </li>
          );
        })}
      </ul>
    </div>
  );
}
