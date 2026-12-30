import { useLayoutEffect, useRef, useState } from 'react';
import {
  attachmentsFromFiles, capturePhotoAttachment, pickDocumentAttachments, pickMediaAttachments,
  rejectionNotice, type AttachmentLimits, type PickAttachmentResult,
} from '@/lib/attachments';
import type { SpaceUpload } from '@/lib/wire.generated';
import type { ComposerAttachmentCommands } from '@/components/ComposerAttachmentPicker/ComposerAttachmentPicker';

const MAX_BYTES = 4 * 1024 * 1024;
const MAX_FILES = 4;
const mediaTypes = ['text/plain', 'image/png', 'image/jpeg', 'application/pdf'];
const nativePickers = { files: pickDocumentAttachments, media: pickMediaAttachments, camera: capturePhotoAttachment };

// Keep only the selected bytes. Picker IDs, object URLs and paths never enter the chat request.
export function useSpaceUploads(audience: string | undefined, locked: boolean, review: (audience: string) => void) {
  const [files, setFiles] = useState<SpaceUpload[]>([]);
  const [error, setError] = useState<string | null>(null);
  const [busy, setBusy] = useState(false);
  const picking = useRef<AbortController | null>(null);
  useLayoutEffect(() => () => picking.current?.abort(), [audience]);
  const disabled = !audience || locked || busy || files.length >= MAX_FILES;
  async function pick(read: (limits: AttachmentLimits) => Promise<PickAttachmentResult>) {
    if (!audience || disabled || picking.current) return;
    const request = new AbortController();
    picking.current = request;
    setBusy(true);
    setError(null);
    const remaining = MAX_BYTES - files.reduce((total, file) => total + atob(file.base64).length, 0);
    await read({ maxFiles: MAX_FILES - files.length, maxFileBytes: remaining, mediaTypes }).then(result => {
      if (request.signal.aborted) return;
      if (result.rejected.length) return setError(rejectionNotice(result.rejected));
      if (!result.attachments.length) return;
      if (result.attachments.reduce((sum, file) => sum + file.size, 0) > remaining) {
        return setError('Attachments can total up to 4 MiB.');
      }
      const names = new Set(files.map(file => file.filename));
      const next = [...files];
      for (const { filename, media_type, base64, size } of result.attachments) {
        if (!filename.trim() || filename.includes('\ufeff')) return setError('Choose a file with a visible name.');
        if (!size) return setError('Choose a non-empty file.');
        if (names.has(filename)) return setError('Choose files with different names.');
        names.add(filename);
        next.push({ filename, media_type, base64: base64.slice(base64.indexOf(',') + 1) });
      }
      review(audience);
      setFiles(next);
    }).catch((cause: unknown) => {
      if (!request.signal.aborted && !(cause instanceof DOMException && cause.name === 'AbortError')) setError('Could not attach the selected files.');
    }).finally(() => {
      picking.current = null;
      setBusy(false);
    });
  }
  const commands: ComposerAttachmentCommands = {
    addBrowserFiles: files => pick(limits => attachmentsFromFiles(files, limits)),
    pickNative: source => pick(nativePickers[source]),
  };
  function remove(file?: SpaceUpload) {
    setFiles(current => file ? current.filter(item => item !== file) : []);
    setError(null);
  }
  return { files, busy, error, remove, picker: { commands, disabled, accept: mediaTypes.join(',') } };
}
