import { useEffect, useState, type ReactNode } from 'react';

import { attachmentBytes, docKindLabel } from '@/lib/artifacts';
import { type FilePeek, type LogPulse, readFilePeek } from '@/lib/file-peek';
import type { GatewayClient } from '@/lib/gateway';
import { keyed } from '@/lib/keyed';
import { type FileMention, TurnFilesContext } from '@/lib/turn-files';
import { ActivityDiff } from '@/components/ActivityDiff/ActivityDiff';
import { SyntaxCodeBlock } from '@/components/SyntaxCodeBlock/SyntaxCodeBlock';
import { FileTypeIcon } from '@/components/Icons/Icons';
import { Markdown } from '@/components/Markdown/Markdown';

const KIND_NAMES: Record<string, string> = { TXT: 'Text', MD: 'Markdown' };
type Of<K extends FilePeek['kind']> = Extract<FilePeek, { kind: K }>;

/** The first pages side by side, the first one larger. */
function Pages({ pages }: Of<'pages'>) {
  return (
    <div className="flex items-start gap-(--layout-md) px-(--layout-lg) pt-(--layout-lg)">
      {pages.map((page, at) => (
        <img key={page.src} src={page.src} alt="" width={page.width} height={page.height}
          className="h-auto min-w-0 border border-edge-strong" style={{ flex: at === 0 ? '1.9 1 0' : '1 1 0', maxWidth: pages.length === 1 ? '60%' : undefined }} />
      ))}
    </div>
  );
}

function Pulse({ bars, errorAt, from, to }: LogPulse) {
  const most = Math.max(...bars);
  return (
    <div className="px-(--layout-md) pt-(--layout-md)" aria-hidden="true">
      <div className="flex h-14 items-end gap-(--layout-pixel)">
        {keyed(bars, () => 'bar').map(({ item: lines, key }, at) => (
          <span key={key} className={`min-w-0 flex-1 ${at === errorAt ? 'bg-code-error' : 'bg-edge-strong'}`}
            style={{ height: lines ? `${Math.max(4, (lines / most) * 100)}%` : 0 }} />
        ))}
      </div>
      <p className="flex justify-between pt-(--layout-xs) tabular-nums text-footer-muted"><span>{from}</span><span>{to}</span></p>
    </div>
  );
}

function Log({ pulse, rows }: Of<'log'>) {
  return (
    <div className="type-document-badge">
      {pulse && <Pulse {...pulse} />}
      <div className="py-(--layout-sm) face-code">
        {rows.map((row) => (
          <p key={row.key} className={`truncate px-(--layout-md) py-(--layout-pixel) ${row.isError ? 'bg-code-err text-code-error' : 'text-muted'}`}>{row.text || ' '}</p>
        ))}
      </div>
    </div>
  );
}

/** Numbers have a bar from zero to the largest value of their column. */
function Table({ head, rows, most }: Of<'table'>) {
  const side = (at: number) => (most[at] ? 'text-right' : 'text-left');
  const columns = keyed(head, (cell) => cell);
  return (
    <table className="w-full table-fixed border-collapse type-document-badge tabular-nums">
      <thead>
        <tr>{columns.map(({ item: cell, key }, at) => (
          <th key={key} className={`truncate px-(--layout-md) pt-(--layout-md) pb-(--layout-xs) emphasis-regular text-footer-muted ${side(at)}`}>{cell}</th>
        ))}</tr>
      </thead>
      <tbody>
        {keyed(rows, (row) => row.join('\t')).map(({ item: row, key }) => (
          <tr key={key}>{columns.map((column, at) => {
            const largest = most[at];
            const value = largest ? Number((row[at] ?? '').replace(/[,_\s%$€£]/g, '')) : 0;
            return (
              <td key={column.key} className={`px-(--layout-md) py-(--layout-xs) text-white ${side(at)}`}>
                <span className="block truncate">{row[at] ?? ''}</span>
                {largest && <span className="block h-0.5 bg-edge"><span className="block h-full bg-code-syntax-number" style={{ width: `${(value / largest) * 100}%` }} /></span>}
              </td>
            );
          })}</tr>
        ))}
      </tbody>
    </table>
  );
}

const JSON_INK = { string: 'text-code-syntax-string', number: 'text-code-syntax-number', word: 'text-code-syntax-keyword', group: 'text-footer-muted' };

function Json({ rows }: Of<'json'>) {
  return (
    <div className="p-(--layout-md) face-code type-document-badge">
      {keyed(rows, (row) => `${row.isNested}:${row.key}`).map(({ item: row, key }) => (
        <p key={key} className={`flex gap-(--layout-md) py-(--layout-pixel) ${row.isNested ? 'ml-(--layout-xs) border-l border-edge-strong pl-(--layout-md)' : ''}`}>
          <span className="w-24 shrink-0 truncate text-muted">{row.key}</span>
          <span className={`min-w-0 truncate ${JSON_INK[row.type]}`}>{row.value}</span>
        </p>
      ))}
    </div>
  );
}

/** The largest files of an archive. */
function Files({ files }: Of<'files'>) {
  const largest = files[0].size || 1;
  return (
    <div className="flex flex-col gap-(--layout-sm) p-(--layout-md) type-document-badge">
      {keyed(files, (file) => file.name).map(({ item: file, key }) => (
        <div key={key}>
          <p className="flex items-center gap-(--layout-gap)">
            <FileTypeIcon path={file.name} className="size-(--icon-chip) shrink-0 text-footer-muted" />
            <span className="min-w-0 flex-1 truncate text-white">{file.name}</span>
            <span className="shrink-0 tabular-nums text-footer-muted">{attachmentBytes(file.size)}</span>
          </p>
          <span className="mt-(--layout-pixel) block h-0.5 bg-code-syntax-number" style={{ width: `${(file.size / largest) * 100}%` }} />
        </div>
      ))}
    </div>
  );
}

function stageOf(peek: FilePeek): ReactNode {
  switch (peek.kind) {
    case 'none': return null;
    case 'pages': return <Pages {...peek} />;
    case 'diff': return <ActivityDiff diff={peek.diff} />;
    case 'log': return <Log {...peek} />;
    case 'table': return <Table {...peek} />;
    case 'json': return <Json {...peek} />;
    case 'files': return <Files {...peek} />;
    case 'markdown': return (
      // The links of the document are not files of the turn.
      <TurnFilesContext.Provider value={null}>
        <div className="px-(--layout-lg) py-(--layout-md)"><Markdown>{peek.text}</Markdown></div>
      </TurnFilesContext.Provider>
    );
    case 'lines': return (
      <div className="px-(--layout-md) py-(--layout-sm)">
        <SyntaxCodeBlock value={peek.text} language={peek.language} compact bare frameless padded={false} />
      </div>
    );
  }
}

/** What a file holds, drawn for its type. It mounts when the note opens, so only then it reads. */
export function FilePeekCard({ client, sid, file, at }: { client: GatewayClient; sid: string } & FileMention) {
  const [peek, setPeek] = useState<FilePeek | 'loading' | 'failed'>('loading');
  useEffect(() => {
    let alive = true;
    readFilePeek({ client, sid, file, at }).then(
      (read) => { if (alive) setPeek(read); },
      () => { if (alive) setPeek('failed'); },
    );
    return () => { alive = false; };
  }, [client, sid, file, at]);
  const cut = file.versions[at];
  const kind = docKindLabel(cut.media_type ?? '', file.name);
  const facts = [
    /\.zip$/i.test(file.name) ? 'ZIP' : KIND_NAMES[kind] ?? kind,
    (cut.version ?? 1) > 1 ? `v${cut.version}` : '',
    attachmentBytes(cut.size),
  ].filter(Boolean).join(' · ');
  const isRead = typeof peek === 'object';
  const stage = isRead ? stageOf(peek) : null;
  return (
    // The note is placed before the file arrives, so its size does not depend on the file.
    <div data-file-preview className="w-[min(26rem,calc(100vw-3rem))] max-w-full">
      {(stage || peek === 'loading') && (
        <div className="h-52 overflow-hidden border-b border-edge bg-code">
          {stage ?? <p className="p-(--layout-md) type-document-badge text-footer-muted">Loading…</p>}
        </div>
      )}
      <div className="flex flex-col gap-(--layout-xs) px-(--layout-md) py-(--layout-sm)">
        {isRead && <p className="truncate type-document-copy text-white">{peek.says}</p>}
        {peek === 'failed' && <p className="type-document-copy text-warn">Cannot load this document.</p>}
        <p className="flex items-center gap-(--layout-gap) type-document-badge text-footer-muted">
          <FileTypeIcon path={file.name} className="size-(--icon-chip) shrink-0" />
          <span className="min-w-0 truncate text-muted">{file.name}</span>
          <span className="ml-auto shrink-0">{facts}</span>
        </p>
      </div>
    </div>
  );
}
