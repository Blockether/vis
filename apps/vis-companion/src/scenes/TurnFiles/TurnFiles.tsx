import { Fragment, useCallback, useMemo, type ReactNode } from 'react';
import { createPortal } from 'react-dom';

import { attachmentBytes } from '@/lib/artifacts';
import { useAttachmentDoc } from '@/lib/attachment-doc';
import type { GatewayClient } from '@/lib/gateway';
import { useStickyOverlay } from '@/lib/sticky-overlay';
import { type FileMention, mentionedFiles, type TurnFile, turnFiles, TurnFilesContext } from '@/lib/turn-files';
import type { IterationAttachment } from '@/lib/wire.generated';
import { DocOverlay } from '@/scenes/DocArtifact/DocArtifact';
import { FilePeekCard } from '@/scenes/FilePeek/FilePeek';
import { FileUrlLink } from '@/components/LinkedText/LinkedText';
import { overlayLayer } from '@/lib/ui/layers';
import { Tooltip } from '@/components/Tooltip/Tooltip';

type FileSource = { client: GatewayClient; sid: string };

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
      <Tooltip opensOnFocus content={<FilePeekCard client={client} sid={sid} file={file} at={at} />}>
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
