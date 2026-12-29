import { Fragment, useCallback, useEffect, useMemo, useState, type ReactNode } from 'react';
import { createPortal } from 'react-dom';

import {
  attachmentBytes, docKindLabel, isCodeMedia, isMarkupMedia, isSubtitleMedia, isTableMedia, isTextMedia,
} from '../lib/artifacts';
import { useAttachmentDoc } from '../lib/attachment-doc';
import type { GatewayClient } from '../lib/gateway';
import { useStickyOverlay } from '../lib/sticky-overlay';
import { languageOfPath } from '../lib/syntax';
import { type FileMention, mentionedFiles, type TurnFile, turnFiles, TurnFilesContext } from '../lib/turn-files';
import type { IterationAttachment } from '../lib/wire.generated';
import { SyntaxCodeBlock } from './CodeBlock';
import { DocOverlay } from './DocArtifact';
import { FileUrlLink } from './linked-text';
import { overlayLayer } from './ui/layers';
import { Tooltip } from './ui/tooltip';

const PREVIEW_LINES = 8;
const PREVIEW_LINE_LENGTH = 100;
/** A preview reads only the start of a large file. */
const PREVIEW_BYTES = 256 * 1024;

type FileSource = { client: GatewayClient; sid: string };

const KIND_NAMES: Record<string, string> = { TXT: 'Text', MD: 'Markdown' };

function hasText(mime: string, name: string): boolean {
  return isCodeMedia(mime, name) || isTextMedia(mime, name) || isTableMedia(mime, name) ||
    isSubtitleMedia(mime, name) || isMarkupMedia(mime);
}

/** The words of a page, without its markup. */
function pageText(markup: string): string {
  const page = new DOMParser().parseFromString(markup, 'text/html');
  page.querySelectorAll('style, script').forEach((node) => node.remove());
  return (page.body.textContent ?? '').replace(/\n\s*\n+/g, '\n').trim();
}

type FileStart = { state: 'loading' | 'failed' } | { state: 'ready'; lines: string[]; isWhole: boolean };

function useFileStart({ client, sid }: FileSource, cut: IterationAttachment, isReadable: boolean): FileStart {
  const [start, setStart] = useState<FileStart>({ state: 'loading' });
  const { iteration_id: iterationId, index, media_type: mime } = cut;
  useEffect(() => {
    if (!isReadable) return;
    let alive = true;
    void (async () => {
      try {
        const blob = await client.attachmentBlob(sid, iterationId, index);
        const raw = await blob.slice(0, PREVIEW_BYTES).text();
        const text = (isMarkupMedia(mime) ? pageText(raw) : raw).trimEnd();
        if (alive) setStart({ state: 'ready', lines: text ? text.split(/\r?\n/) : [], isWhole: blob.size <= PREVIEW_BYTES });
      } catch {
        if (alive) setStart({ state: 'failed' });
      }
    })();
    return () => { alive = false; };
  }, [client, sid, iterationId, index, mime, isReadable]);
  return start;
}

/** What the file is, and its first lines. It mounts when the note opens, so only then it reads. */
function FilePreview({ client, sid, name, cut }: FileSource & { name: string; cut: IterationAttachment }) {
  const mime = cut.media_type ?? '';
  const kind = docKindLabel(mime, name);
  const isReadable = hasText(mime, name);
  const start = useFileStart({ client, sid }, cut, isReadable);
  const lines = start.state === 'ready' ? start.lines : [];
  const facts = [
    KIND_NAMES[kind] ?? kind,
    (cut.version ?? 1) > 1 ? `v${cut.version}` : '',
    attachmentBytes(cut.size),
  ].filter(Boolean).join(' · ');
  const note = !isReadable ? `Open the file to read this ${kind}.`
    : start.state === 'loading' ? 'Loading…'
      : start.state === 'failed' ? 'Cannot load this document.'
        : lines.length ? '' : 'Empty file';
  return (
    // The note is placed before the text arrives, so its width does not depend on the text.
    <div data-file-preview className="w-[min(26rem,calc(100vw-3rem))]">
      <p className="flex gap-(--layout-gap) type-document-badge text-footer-muted">
        <span className="min-w-0 flex-1 truncate">{facts}</span>
        {lines.length > 0 && start.state === 'ready' && start.isWhole && (
          <span className="shrink-0">{lines.length} {lines.length === 1 ? 'line' : 'lines'}</span>
        )}
      </p>
      <div className={`mt-(--layout-sm) bg-code px-(--layout-md) py-(--layout-sm) ${isReadable && start.state === 'loading' ? 'min-h-40' : ''}`}>
        {note ? <p className="type-document-badge text-footer-muted">{note}</p> : (
          <SyntaxCodeBlock
            value={lines.slice(0, PREVIEW_LINES).map((line) =>
              line.length > PREVIEW_LINE_LENGTH ? `${line.slice(0, PREVIEW_LINE_LENGTH)}…` : line).join('\n')}
            language={isMarkupMedia(mime) ? '' : languageOfPath(name) ?? ''}
            compact bare frameless padded={false}
          />
        )}
      </div>
    </div>
  );
}

function FileReader({ client, sid, file, at, onClose }: FileSource & FileMention & { onClose: () => void }) {
  const { mime, url, failed, shownAt, onPick, onAgentNote } =
    useAttachmentDoc({ client, sid, versions: file.versions, startAt: at, isWanted: true });
  return createPortal(
    // The text of the document is not text of the turn: its links use the links of the document.
    <TurnFilesContext.Provider value={null}>
      <DocOverlay
        name={file.name}
        mime={mime}
        sizeLabel={attachmentBytes(file.versions[shownAt]?.size)}
        url={url}
        failed={failed}
        versions={file.versions}
        shownAt={shownAt}
        onPick={onPick}
        onClose={onClose}
        onAgentNote={onAgentNote}
      />
    </TurnFilesContext.Provider>,
    overlayLayer().host,
  );
}

/** A file as a link in running text. A mouse or the keyboard previews it, a press opens it. */
function FileLink({ client, sid, file, at, label, hasMark = true }: FileSource & FileMention & {
  label: string;
  /** False for the rest of a name that starts on an earlier line. */
  hasMark?: boolean;
}) {
  // Keyed by the document: a turn that settles mounts its text again.
  const [isOpen, setOpen] = useStickyOverlay(`doc:${file.name}`);
  const close = useCallback(() => setOpen(false), [setOpen]);
  return (
    <>
      <Tooltip opensOnFocus content={<FilePreview client={client} sid={sid} name={file.name} cut={file.versions[at]} />}>
        <FileUrlLink path={file.name} label={label} title={null} hasMark={hasMark} openPath={() => setOpen(true)} />
      </Tooltip>
      {isOpen && <FileReader client={client} sid={sid} file={file} at={at} onClose={close} />}
    </>
  );
}

/** Files that no sentence names, in one line of links. */
export function FilesLine({ client, sid, files, label, className = '' }: FileSource & {
  files: TurnFile[];
  label: string;
  className?: string;
}) {
  return (
    <p data-files-line className={`type-document-copy text-footer-muted ${className}`}>
      {label}:{' '}
      {files.map((file, place) => (
        <Fragment key={file.name}>
          {place > 0 && ', '}
          <FileLink client={client} sid={sid} file={file} at={0} label={file.name} />
        </Fragment>
      ))}
    </p>
  );
}

/** Gives the text of a turn its files, so that a file named there is a link with a preview. */
export function TurnFilesProvider({ client, sid, attachments, children }: {
  client?: GatewayClient;
  sid?: string;
  attachments: IterationAttachment[];
  children: ReactNode;
}) {
  // Each frame of a running turn brings new step objects. The text renders again only for new files.
  const key = client && sid && attachments.length ? JSON.stringify(attachments) : '';
  const value = useMemo(() => {
    if (!client || !sid || !key) return null;
    const files = turnFiles(JSON.parse(key) as IterationAttachment[]);
    return files.length ? {
      files,
      link: (mention: FileMention, label: string, hasMark: boolean) => (
        <FileLink client={client} sid={sid} {...mention} label={label} hasMark={hasMark} />
      ),
    } : null;
  }, [client, sid, key]);
  return <TurnFilesContext.Provider value={value}>{children}</TurnFilesContext.Provider>;
}

/** The files of a turn that its answer does not name, under a rule that ends the answer. */
export function UnnamedFiles({ client, sid, attachments, answer }: {
  client?: GatewayClient;
  sid?: string;
  attachments: IterationAttachment[];
  answer: string;
}) {
  const files = turnFiles(attachments);
  if (!client || !sid || !files.length) return null;
  const named = mentionedFiles(files, answer);
  const rest = files.filter((file) => !named.has(file.name));
  if (!rest.length) return null;
  return (
    <FilesLine
      client={client}
      sid={sid}
      files={rest}
      label={named.size ? 'Also attached' : 'Attached'}
      className={answer ? 'mt-(--layout-md) border-t border-edge pt-(--layout-sm)' : 'mt-(--layout-sm)'}
    />
  );
}
