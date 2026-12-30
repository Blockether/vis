import { memo, type ReactNode, useCallback, useContext, useEffect, useMemo, useRef, useState } from 'react';
import { createPortal } from 'react-dom';
import { PreviewEdits, PreviewSession, previewEdits } from '@/lib/visualization-prompt';
import { fetchArtifact } from '@/lib/artifact-fetch';
import { ArtifactLinkContext } from '@/lib/artifact-links';
import {
  attachmentBytes,
  docKindLabel,
  isCodeMedia,
  isDocMedia,
  isMarkdownMedia,
  isMarkupMedia,
  isVisualization,
  isPdfMedia,
  isSubtitleMedia,
  isTableMedia,
  isTextMedia,
  isZipMedia,
} from '@/lib/artifacts';
import { openExternalUrl } from '@/lib/desktop';
import type { IterationAttachment } from '@/lib/wire.generated';
import { type DocumentChrome, MarkdownArtifact } from '@/components/MarkdownArtifact/MarkdownArtifact';
import { CodeArtifact } from '@/scenes/CodeArtifact/CodeArtifact';
import { PdfReader } from '@/components/PdfReader/PdfReader';
import { Visualization, VisualizationPreview } from '@/components/Visualization/Visualization';
import { TableDocument } from '@/components/TableDocument/TableDocument';
import { TextFrame } from '@/components/TextArtifact/TextArtifact';
import { ZipArchive } from '@/components/ZipArchive/ZipArchive';
import { ChevronIcon } from '@/components/Icons/Icons';
import { useFileActions } from '@/lib/file-actions';
import { Button } from '@/components/Button/Button';
import { DialogHeader } from '@/components/Dialog/Dialog';
import { Item } from '@/components/Item/Item';
import { overlayLayer } from '@/lib/ui/layers';
import { Text } from '@/components/Text/Text';
import { useStickyOverlay } from '@/lib/sticky-overlay';
import { useBackLayer } from '@/lib/edge-back';
import { docSandbox, withDocLinkBridge, docLinkHref, docErrorText, docAgentNote } from './doc-bridge';

function documentHeading(name: string, mime: string, note: string, size?: string) {
  if (isVisualization(name, mime)) return { title: 'Visualization' };
  return { title: name, subtitle: note || [docKindLabel(mime, name), size].filter(Boolean).join(', ') };
}

/**
 * AN OPENED DOCUMENT IS THE WHOLE SCREEN, and there is one of it.
 *
 * A note, a PDF, a diff and a data file are opened from the transcript by one
 * gesture, so they open on one screen: the band names the document, reports what
 * it IS under that name, and the way out is the band's own cell. The body under
 * it takes every remaining pixel and owns its own scrolling. A RUN is not one of
 * these — it opens in the app's dialog (`RunDialog`), standing over the chat
 * rather than replacing it.
 *
 * IT IS THE VIEWPORT-PINNED LAYER, NOT THE GLASS. It mounts where `Modal`
 * mounts (`overlayLayer`), `absolute` in the shell the keyboard driver pins, so
 * a raised keyboard cannot bury a field at its bottom edge. Escape is the way
 * out a keyboard has, and it is here rather than at a call site so every
 * document answers that key the same.
 */
export function OverlayScreen({
  title,
  subtitle,
  actions,
  onClose,
  children,
}: {
  title: string;
  /** What the band REPORTS about the artifact under its name. */
  subtitle?: ReactNode;
  /** The artifact's own verbs, as cells of this band before the ✕. */
  actions?: ReactNode;
  onClose: () => void;
  children: ReactNode;
}) {
  useEffect(() => {
    function onKey(event: KeyboardEvent) {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      onClose();
    }
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [onClose]);

  // A phone has no Escape, and its back is the same door: while this document is up,
  // back closes it rather than leaving the session standing underneath.
  useBackLayer(onClose);

  const { position } = overlayLayer();
  return (
    <div
      role="dialog"
      aria-modal="true"
      aria-label={title}
      className={`${position} inset-0 z-50 flex h-full min-h-0 min-w-0 flex-col overflow-hidden overscroll-contain bg-panel`}
    >
      <DialogHeader
        isCloseLeading
        isWindowTop
        className="pt-(--layout-safe-top)"
        title={title}
        isTitleTruncated
        subtitle={subtitle}
        actions={actions}
        closeLabel={`Close ${title}`}
        onClose={onClose}
      />
      <div className="relative flex min-h-0 min-w-0 flex-1 flex-col">{children}</div>
    </div>
  );
}

/** How long a page's note waits for a newer one before the app saves it. */
const DOC_NOTE_PAUSE_MS = 400;

async function readDocument(url: string): Promise<Blob> {
  return (await fetchArtifact(url)).blob();
}

/**
 * The artifact itself, quarantined: markup renders in its own opaque-origin
 * frame, with no gateway credential and no parent callback. It sends the app
 * three messages. A followed link opens only from this frame, only for a web or
 * mail URL and only while the reader's click is active. The page's first error
 * shows as text over the frame, so a blank page has a reason (#418). A note for
 * the model goes to `onAgentNote` after a short pause, so a page that writes it on
 * each key press sends only the last text. A note that waits when the frame
 * closes goes at once.
 */
export const DocFrame = memo(function DocFrame({
  url,
  mime,
  name,
  onAgentNote,
}: {
  url: string;
  mime: string;
  name: string;
  /** Save the page's note for the model. Without it, the page's notes go nowhere. */
  onAgentNote?: (text: string) => void;
}) {
  const frame = useRef<HTMLIFrameElement>(null);
  const markup = isMarkupMedia(mime);
  // A markup page is framed from its own copy that carries the link bridge.
  // The shared attachment URL stays as it is for every other view.
  const [bridged, setBridged] = useState<{ from: string; url: string } | null>(null);
  const [error, setError] = useState<{ from: string; text: string } | null>(null);
  useEffect(() => {
    if (!markup) return;
    let alive = true;
    let made = '';
    void (async () => {
      try {
        const page = await readDocument(url);
        const bytes = withDocLinkBridge(new Uint8Array(await page.arrayBuffer()));
        if (!alive) return;
        let type = page.type;
        if (!type) type = mime;
        made = URL.createObjectURL(new Blob([bytes as BlobPart], { type }));
        setBridged({ from: url, url: made });
      } catch {
        // Without the bridge the page still paints; only its links stay inside the frame.
        if (alive) setBridged({ from: url, url });
      }
    })();
    return () => {
      alive = false;
      if (made) URL.revokeObjectURL(made);
    };
  }, [markup, mime, url]);
  useEffect(() => {
    let note: string | null = null;
    let timer: ReturnType<typeof setTimeout> | undefined;
    const save = () => {
      clearTimeout(timer);
      timer = undefined;
      if (note === null) return;
      const text = note;
      note = null;
      onAgentNote?.(text);
    };
    const onMessage = (event: MessageEvent) => {
      const own = frame.current?.contentWindow;
      if (!own || event.source !== own) return;
      const next = markup && onAgentNote ? docAgentNote(event.data) : null;
      if (next !== null) {
        note = next;
        clearTimeout(timer);
        timer = setTimeout(save, DOC_NOTE_PAUSE_MS);
        return;
      }
      const text = docErrorText(event.data);
      if (text) {
        // The first error is the cause; the ones after it usually follow from it.
        setError((shown) => (shown?.from === url ? shown : { from: url, text }));
        return;
      }
      const href = docLinkHref(event.data);
      if (!href) return;
      // A page script without a click cannot open tabs or the system browser.
      if (navigator.userActivation && !navigator.userActivation.isActive) return;
      openExternalUrl(href);
    };
    window.addEventListener('message', onMessage);
    return () => {
      window.removeEventListener('message', onMessage);
      // The owner binds `onAgentNote` to the page on screen, so a waiting note goes to its own page.
      save();
    };
  }, [markup, onAgentNote, url]);
  const src = markup ? (bridged?.from === url ? bridged.url : undefined) : url;
  const fault = error?.from === url ? error.text : null;
  return (
    <>
      {fault ? (
        <p role="alert" className="break-words px-(--layout-sm) py-(--layout-xs) face-app type-document-badge text-footer-muted">
          This page reported an error: {fault}
        </p>
      ) : null}
      <iframe
        ref={frame}
        title={name}
        src={src}
        sandbox={docSandbox(mime)}
        referrerPolicy="no-referrer"
        loading="lazy"
        className="min-h-0 w-full flex-1 border-0 bg-input"
      />
    </>
  );
});

/** Reads the bytes of a document for a reader that works on the whole file. */
function BlobDocument({ url, children }: { url: string; children: (blob: Blob) => ReactNode }) {
  const [read, setRead] = useState<{ url: string; blob: Blob | null } | null>(null);
  useEffect(() => {
    let alive = true;
    readDocument(url).then(
      (blob) => { if (alive) setRead({ url, blob }); },
      () => { if (alive) setRead({ url, blob: null }); },
    );
    return () => { alive = false; };
  }, [url]);
  const current = read?.url === url ? read : null;
  if (current?.blob) return children(current.blob);
  return (
    <Text as="p" variant="description" className="px-(--layout-md) py-(--layout-lg) text-center">
      {current ? 'Cannot load this document.' : 'Loading…'}
    </Text>
  );
}

/** The artifact's own bytes: a file that the app reads itself, or a page in a frame. */
function DocBody({
  name,
  mime,
  url,
  failed,
  onAgentNote,
  onClose,
}: {
  name: string;
  mime: string;
  url: string | null;
  failed: boolean;
  onClose: () => void;
  onAgentNote?: (text: string) => void;
}) {
  if (failed || !url)
    return (
      <Text as="p" variant="description" className="px-(--layout-md) py-(--layout-lg) text-center">
        {failed ? 'Cannot load this document.' : 'Loading…'}
      </Text>
    );
  if (isVisualization(name, mime)) return <Visualization key={url} name="Visualization" source={name} url={url} fill onClose={onClose} />;
  if (isZipMedia(mime, name)) return (
    <div className="relative min-h-0 flex-1 overflow-y-auto px-(--layout-gutter) py-(--layout-section)">
      <BlobDocument url={url}>{(blob) => <ZipArchive blob={blob} name={name} />}</BlobDocument>
    </div>
  );
  if (isTableMedia(mime, name)) return (
    <BlobDocument url={url}>
      {(blob) => <TableDocument blob={blob} name={name} mediaType={mime} sizeLabel={attachmentBytes(blob.size)} />}
    </BlobDocument>
  );
  // A frame shows a page only. The browser blocks the bytes of any other file there.
  if (!isDocMedia(mime, name)) return (
    <Text as="p" variant="description" className="px-(--layout-md) py-(--layout-lg) text-center">
      The app cannot show this file. Save it to open it in another app.
    </Text>
  );
  // Code reads with line numbers, colours and line comments, as in the file panel.
  if (isCodeMedia(mime, name)) return <CodeArtifact source={url} name={name} chrome={({ body }) => <>{body}</>} />;
  // Markdown and plain text are read by the APP: an iframe would paint
  // `# Heading` as `# Heading`, the source instead of the document.
  return isTextMedia(mime, name) || isSubtitleMedia(mime, name) ? (
    <TextFrame url={url} mime={mime} name={name} fill />
  ) : (
    <DocFrame url={url} mime={mime} name={name} onAgentNote={onAgentNote} />
  );
}

/**
 * THE DOCUMENTS OF ONE STEP, in one stack.
 *
 * A card per file made every artifact its own framed box, so four files were four
 * frames with four edges and four kind chips down the transcript — the turn read
 * as a settings screen rather than as "this step wrote four documents". The stack
 * is the frame; a document is a ROW inside it, and the rows share one rule.
 *
 * The header is the group's own report — `4 documents · 31.4KB` — and it only
 * exists when there IS a group: one document is a single row with no header at
 * all, so the common turn pays nothing for the rarer one.
 *
 * A settled RUN is a row of this same stack: an artifact the reader opens,
 * under the rule the documents already share.
 */
export const DocStack = memo(function DocStack({
  summary,
  children,
}: {
  /** What the whole group is. Omitted for a lone document. */
  summary?: string;
  children: ReactNode;
}) {
  return (
    <div className="mt-(--layout-sm) min-w-0 border border-edge-strong bg-input">
      {summary ? (
        <p className="border-b border-edge-strong bg-panel px-(--layout-md) py-(--layout-xs) face-app type-document-badge text-footer-muted">
          {summary}
        </p>
      ) : null}
      <div className="divide-y divide-edge">{children}</div>
    </div>
  );
});

/**
 * An opened document owns the WHOLE viewport — full height and full width —
 * with nothing above it but its own caption row and the app's one X.
 */
function useDocumentLink(onClose: () => void) {
  const artifactLinks = useContext(ArtifactLinkContext);
  return artifactLinks
    ? (attachmentId: string) => {
        onClose();
        artifactLinks.open(attachmentId);
      }
    : undefined;
}

function DocumentVersions({ name, cuts, shownAt, onPick }: {
  name: string;
  cuts: IterationAttachment[];
  shownAt: number;
  onPick: (at: number) => void;
}) {
  return (
    <ul
      aria-label={`Versions of ${name}`}
      className="flex min-h-0 flex-1 flex-col gap-(--layout-gap) overflow-y-auto px-(--layout-gutter) py-(--layout-section)"
    >
      {cuts.map((cut, at) => (
        <li key={`${cut.iteration_id ?? 'iter'}-${cut.index}`}>
          <Item
            variant="outline"
            onClick={() => onPick(at)}
            aria-label={`Read v${cut.version ?? 1} of ${name}`}
            className="gap-(--layout-md)"
          >
            <span className="face-app type-document-caption emphasis-strong text-white">
              v{cut.version ?? 1}
            </span>
            <span className="min-w-0 flex-1 truncate face-app type-document-badge text-footer-muted">
              {attachmentBytes(cut.size)}
            </span>
            {at === shownAt || at === 0 ? (
              <span className="face-app type-document-badge text-accent-ink">
                {at === shownAt ? 'reading' : 'latest'}
              </span>
            ) : null}
          </Item>
        </li>
      ))}
    </ul>
  );
}

export const DocOverlay = memo(function DocOverlay({
  name,
  mime,
  sizeLabel,
  url,
  failed,
  versions,
  shownAt = 0,
  onPick,
  onClose,
  onAgentNote,
}: {
  name: string;
  mime: string;
  sizeLabel?: string;
  url: string | null;
  failed: boolean;
  /** Every cut of this name, newest first and the head included. */
  versions?: IterationAttachment[];
  /** Which cut is being read, an index into `versions`. */
  shownAt?: number;
  /** Read another cut; the owner fetches its bytes. */
  onPick?: (at: number) => void;
  onClose: () => void;
  /** Save an HTML page's note for the model; see `DocFrame`. */
  onAgentNote?: (text: string) => void;
}) {
  const openAttachment = useDocumentLink(onClose);
  // THE HISTORY OF A NAME BELONGS TO THE BAND, NOT TO THE TRANSCRIPT.
  //
  // A revised document is ONE row in the step (`collapseAttachmentVersions`), so
  // the thread behind it needs a door — and it is a cell of the band that already
  // names the document, one hairline from the way out. `v2 of 2`
  // opens the cuts and closes them again, so the transcript keeps its single row
  // and the chevron that has always opened it. A file written once has no thread
  // and no cell.
  const [isHistory, setHistory] = useState(false);
  const { cuts, shownLabel, versionCell } = versionControls({ versions, shownAt, sizeLabel, setHistory, isHistory, name });
  // The shown cut's original bytes, so a document read in the session leaves the
  // app exactly as one opened from the artifacts sheet does.
  const file = useFileActions(
    url && !failed
      ? { name, mediaType: mime, load: () => readDocument(url) }
      : null,
  );

  const chrome: DocumentChrome = ({ actions, note, body }) => (
    <OverlayScreen
      {...documentHeading(name, mime, note, shownLabel)}
      actions={
        <>
          {versionCell}
          {actions}
          {file.cells}
        </>
      }
      onClose={onClose}
    >
      {file.notice}
      {body}
    </OverlayScreen>
  );

  // The thread itself, in the document's own screen: newest first, each row the
  // cut it opens. Nothing is fetched until one is picked — the same rule the
  // gallery's `ArtifactVersions` follows.
  if (isHistory)
    return chrome({
      actions: null,
      note: `${cuts.length} versions`,
      body: (
        <DocumentVersions {...{ name, cuts, shownAt }} onPick={(at) => {
          onPick?.(at);
          setHistory(false);
        }} />
      ),
    });

  if (url && !failed) {
    if (isCodeMedia(mime, name)) {
      return <CodeArtifact source={url} name={name} chrome={chrome} onClose={onClose} />;
    }
    if (isTextMedia(mime, name)) {
      return (
        <MarkdownArtifact
          source={url}
          plain={!isMarkdownMedia(mime, name)}
          chrome={chrome}
          onOpenAttachment={openAttachment}
        />
      );
    }

    // A PDF is read the same way: the app rasterises the page so it fits, and the
    // band it hands up carries the pager.
    if (isPdfMedia(mime)) {
      return <PdfReader name={name} url={url} chrome={chrome} />;
    }
  }

  return chrome({
    actions: null,
    note: '',
    body: <DocBody onClose={onClose} name={name} mime={mime} url={url} failed={failed} onAgentNote={onAgentNote} />,
  });
});

export function PreviewScope({ revision, children }: { revision: string; children: ReactNode }) {
  const session = useContext(PreviewSession);
  const edits = useMemo(() => {
    if (!session) return previewEdits();
    const split = revision.lastIndexOf(':');
    const iteration = revision.slice(0, split);
    const index = Number(revision.slice(split + 1));
    return previewEdits(JSON.stringify([session.key, revision]), edits =>
      session.client.visualizationState(session.sid, iteration, index, edits));
  }, [session, revision]);
  return <PreviewEdits.Provider value={edits}>{children}</PreviewEdits.Provider>;
}

/**
 * ONE document in the transcript: a row of a {@link DocStack}, and the row IS the
 * verb — pressing anywhere on it throws the artifact over the whole screen.
 *
 * The screen's only verb used to be a chip at the far trailing edge, so nine
 * tenths of the card was dead paper a finger could land on for nothing. A row
 * that opens needs no `Open` beside it; the `›` says where the press goes.
 *
 * Only agent Visualize files get a bounded inline preview. User uploads
 * have no iteration history and always wait for a press.
 */
export const DocPreview = memo(function DocPreview({
  name,
  mime,
  sizeLabel,
  url,
  failed,
  versions,
  shownAt = 0,
  onPick,
  onNeeded,
  onAgentNote,
}: {
  name: string;
  mime: string;
  sizeLabel?: string;
  /** The artifact's object URL, or null while it is still being fetched. */
  url: string | null;
  failed: boolean;
  /** Every cut of this name, newest first — one entry for a file written once. */
  versions?: IterationAttachment[];
  /** Which cut the opened document is reading, an index into `versions`. */
  shownAt?: number;
  /** Read another cut; the owner fetches its bytes. */
  onPick?: (at: number) => void;
  /** Asked for the bytes — the parent starts the fetch. */
  onNeeded: () => void;
  /** Save an HTML page's note for the model; see `DocFrame`. */
  onAgentNote?: (text: string) => void;
}) {
  // Keyed by the document, not by this row: a turn settling re-mounts the row
  // under a different subtree, and an opened document must stay opened.
  const [opened, setOpened] = useStickyOverlay(`doc:${name}`);

  // A revised document stays ONE row; its newest version is a line under the
  // name, not a second row.
  const latest = versions?.[0];
  const revision = latest && (latest.version ?? 1) > 1 ? (latest.version ?? 1) : 0;

  useEffect(() => {
    onNeeded();
  }, [onNeeded]);

  const close = useCallback(() => setOpened(false), [setOpened]);
  const open = useCallback(() => setOpened(true), [setOpened]);

  const visual = latest?.iteration_id && isVisualization(name, mime);
  const shown = versions?.[shownAt] ?? latest;
  const revisionLine = revision ? `v${revision}` : '';

  const content = (
    <>
      {visual ? (
        <VisualizationPreview heightKey={shown && `${shown.iteration_id}:${shown.index ?? 0}`} retry={onNeeded} source={name} url={url} failed={failed} open={open} />
      ) : (
        <Item onClick={open} title={name} aria-label={`Open ${name}`}>
          <span className="shrink-0 border border-edge-strong px-(--layout-compact) type-document-badge text-warn">
            {docKindLabel(mime, name)}
          </span>
          <span className="flex min-w-0 flex-1 flex-col">
            <span className="truncate face-app type-document-badge text-muted">{name}</span>
            {revisionLine ? (
              <span className="truncate face-app type-document-badge text-footer-muted">{revisionLine}</span>
            ) : null}
          </span>
          {sizeLabel ? (
            <span className="shrink-0 face-app type-document-badge text-footer-muted">{sizeLabel}</span>
          ) : null}
          <ChevronIcon className="size-(--icon-mark) shrink-0 text-footer-muted opacity-(--secondary-opacity)" />
        </Item>
      )}
      {/* The opened document is a SCREEN, not a part of the transcript: it is
          portalled out of the turn, so the composer strip the session screen pins
          to the bottom cannot paint on top of it — into the viewport-pinned shell
          (`overlayLayer`), so a keyboard raised over it does not bury a field
          at its bottom edge. */}
      {opened &&
        createPortal(
          <DocOverlay
            name={name}
            mime={mime}
            sizeLabel={sizeLabel}
            url={url}
            failed={failed}
            versions={versions}
            shownAt={shownAt}
            onPick={onPick}
            onClose={close}
            onAgentNote={onAgentNote}
          />,
          overlayLayer().host,
        )}
    </>
  );
  const cut = versions?.[shownAt] ?? latest;
  if (!visual || !cut?.iteration_id) return content;
  const identity = cut.iteration_id + ':' + cut.index;
  return <PreviewScope key={identity} revision={identity}>{content}</PreviewScope>;
});

function versionControls({ versions, shownAt, sizeLabel, setHistory, isHistory, name }: {
  versions: IterationAttachment[] | undefined;
  shownAt: number;
  sizeLabel: string | undefined;
  setHistory: React.Dispatch<React.SetStateAction<boolean>>;
  isHistory: boolean;
  name: string;
}) {
  const cuts = versions ?? [];
  const shown = cuts[shownAt];
  const shownLabel = shown ? attachmentBytes(shown.size) : sizeLabel;
  const versionCell =
    cuts.length > 1 ? (
      <Button
        variant="band"
        onClick={() => setHistory((open) => !open)}
        aria-expanded={isHistory}
        aria-label={`Versions of ${name}`}
        title={`Versions of ${name}`}
      >
        v{shown?.version ?? 1} of {cuts.length}
      </Button>
    ) : null;
  return { cuts, shownLabel, versionCell };
}
