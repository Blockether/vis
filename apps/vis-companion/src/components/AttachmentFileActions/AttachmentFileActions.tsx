import { type ReactNode, useEffect, useRef, useState } from 'react';
import { Button } from '@/components/Button/Button';
import { downloadArtifact } from '@/lib/artifact-share';
import { ObjectUrl } from '@/lib/object-url';
import { PdfReader } from '@/components/PdfReader/PdfReader';

const MAX_PREVIEW_BYTES = 20 * 1024 * 1024;
const TEXT_PREVIEW_BYTES = 256 * 1024;
const RASTER_TYPES = new Set(['image/png', 'image/jpeg', 'image/gif', 'image/webp', 'image/avif', 'image/bmp']);
const TEXT_TYPES = new Set(['text/plain', 'text/markdown', 'text/csv', 'text/tab-separated-values', 'application/json']);

type ReadFile = (signal: AbortSignal) => Promise<Blob>;

function previewMedia(mediaType: string) {
  const mime = mediaType.split(';', 1)[0].trim().toLowerCase();
  if (TEXT_TYPES.has(mime) || mime === 'application/pdf' || RASTER_TYPES.has(mime)) return mime;
  return null;
}

/** Render only inert text, raster images and the PDF reader. Other types are download-only. */
export function AttachmentFileActions({ name, mediaType, size, read, preview, children }: {
  name: string;
  mediaType: string;
  size?: number;
  read: ReadFile;
  preview?: { open: boolean; toggle: () => void };
  children?: ReactNode;
}) {
  const mime = previewMedia(mediaType);
  const canPreview = mime && ((size ?? 0) <= MAX_PREVIEW_BYTES || TEXT_TYPES.has(mime));
  const [localOpen, setOpen] = useState(false);
  const open = preview?.open ?? localOpen;
  const [status, setStatus] = useState<'loading' | 'done' | 'error'>();
  const active = useRef<AbortController | null>(null);
  useEffect(() => () => active.current?.abort(), []);

  async function download() {
    if (active.current) return;
    const abort = new AbortController();
    active.current = abort;
    setStatus('loading');
    try {
      const blob = await read(abort.signal);
      if (!abort.signal.aborted) {
        downloadArtifact(blob.slice(0, blob.size, 'application/octet-stream'), name, 'Attachment');
        setStatus('done');
      }
    } catch {
      if (!abort.signal.aborted) setStatus('error');
    }
    active.current = null;
  }

  return (
    <>
      <div className="flex flex-wrap items-center gap-(--layout-sm)">
        <bdi className="min-w-32 flex-1 wrap-anywhere text-fg">{name}</bdi>
        <span className="ml-auto flex shrink-0 items-center gap-(--layout-sm)">
          {canPreview && (
            <Button variant="outline" aria-label={`${open ? 'Hide preview of' : 'Preview'} ${name}`} aria-expanded={open} onClick={preview?.toggle ?? (() => setOpen(!open))}>
              {open ? 'Hide preview' : 'Preview'}
            </Button>
          )}
          <Button variant="outline" aria-label={`Download ${name}`} disabled={status === 'loading'} onClick={() => void download()}>
            {status === 'loading' ? 'Downloading…' : 'Download'}
          </Button>
          {children}
        </span>
      </div>
      {status === 'error' && <p role="alert">Could not download this attachment. Try again.</p>}
      {status === 'done' && <span className="sr-only" role="status">Download requested.</span>}
      {open && canPreview && <AttachmentPreview {...{ read, mime, name }} />}
    </>
  );
}

type Preview = { kind: 'text'; value: string; truncated: boolean } | { kind: 'media'; url: string } | { kind: 'error' };

async function previewText(blob: Blob): Promise<Preview> {
  const value = await blob.slice(0, TEXT_PREVIEW_BYTES).text();
  return { kind: 'text', value, truncated: blob.size > TEXT_PREVIEW_BYTES };
}

function AttachmentPreview({ read, mime, name }: {
  read: ReadFile;
  mime: string;
  name: string;
}) {
  const [preview, setPreview] = useState<Preview>();
  useEffect(() => {
    const abort = new AbortController();
    let source: ObjectUrl | undefined;
    void read(abort.signal)
      .then((blob): Preview | Promise<Preview> => {
        abort.signal.throwIfAborted();
        if (TEXT_TYPES.has(mime)) return previewText(blob);
        if (blob.size > MAX_PREVIEW_BYTES) return { kind: 'error' };
        source = new ObjectUrl(blob.slice(0, blob.size, mime));
        return { kind: 'media', url: source.url };
      })
      .then((value) => { if (!abort.signal.aborted) setPreview(value); })
      .catch(() => { if (!abort.signal.aborted) setPreview({ kind: 'error' }); });
    return () => {
      abort.abort();
      source?.dispose();
    };
  }, [read, mime]);

  if (!preview) return <p role="status">Loading preview…</p>;
  if (preview.kind === 'error') return <p role="alert">Preview unavailable. Download to read the file.</p>;
  if (preview.kind === 'text') return (
    <>
      <pre className="whitespace-pre-wrap wrap-anywhere text-fg">{preview.value}</pre>
      {preview.truncated && <p>Preview truncated. Download to read the full file.</p>}
    </>
  );
  if (mime === 'application/pdf') return (
    <PdfReader name={name} url={preview.url} chrome={({ body }) => (
      <div className="relative flex h-[60vh] min-h-0 flex-col">{body}</div>
    )} />
  );
  return <img alt={name} src={preview.url} className="max-h-[60vh] max-w-full object-contain"
    onError={() => setPreview({ kind: 'error' })} />;
}
