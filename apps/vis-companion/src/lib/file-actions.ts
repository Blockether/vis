import { FileActionCells, FileActionNotice, type Press } from '@/components/FileActionCells/FileActionCells';
import { createElement, useState, type ReactNode } from 'react';
import { keepArchive, openSpreadsheet } from './artifact-open';
import { canShareArtifactFiles, downloadArtifact, shareArtifact } from './artifact-share';
import {
  fileHost,
  fileVerbs,
  saveArtifactAs,
  type FileKind,
  type FileVerb,
} from './artifact-save';
import { isXlsxMedia, isZipMedia } from './artifacts';

/** The original bytes that an opened artifact gives to the platform. */
export type ArtifactShareSource = {
  name: string;
  mediaType: string;
  load: () => Promise<Blob>;
  /** What the outcome and the share sheet call this file. */
  noun?: string;
};

/** What one verb does with the bytes. Resolves the sentence to announce. */
async function handOff(
  verb: FileVerb,
  blob: Blob,
  source: ArtifactShareSource,
  kind: FileKind,
): Promise<{ status: string }> {
  const noun = source.noun ?? 'Artifact';
  if (verb === 'Save…') {
    const file = await saveArtifactAs(blob, source.name);
    return { status: file ? `Saved to ${file.path}.` : '' };
  }
  if (verb === 'Open in app' || (verb === 'Download' && kind === 'workbook')) {
    return { status: await openSpreadsheet(blob, source.name, source.mediaType) };
  }
  if (verb === 'Save') return { status: await keepArchive(blob, source.name, source.mediaType) };
  if (verb === 'Download') return { status: downloadArtifact(blob, source.name, noun) };
  return {
    status: await shareArtifact(blob, source.name, source.mediaType, {
      dialogTitle: `Share ${noun.toLowerCase()}`,
      noun,
    }),
  };
}

function failure(verb: FileVerb, kind: FileKind, name: string, cause: unknown): string {
  if (verb === 'Save…') {
    const reason = cause instanceof Error ? cause.message : String(cause);
    return `Could not save ${name}: ${reason}. Choose another folder or try again.`;
  }
  if (kind === 'workbook') return 'Could not open workbook. Try again.';
  if (kind === 'archive') return 'Could not save archive. Try again.';
  return 'Could not share artifact.';
}

/**
 * The file cells of an opened artifact's band, and their outcome.
 *
 * The desktop offers `Save…` as the primary verb, as a PDF reader does, and the
 * share sheet beside it. A phone offers one Share. See `fileVerbs`.
 *
 * The outcome is never a header line of its own. A success is announced only; the
 * save panel, the share sheet or the download is its visible result. A failure
 * floats over the body, which must be the `relative` box that `notice` is
 * rendered in.
 */
export function useFileActions(source: ArtifactShareSource | null, closeMenu?: () => void): {
  cells: ReactNode;
  notice: ReactNode;
} {
  const [press, setPress] = useState<Press>(null);
  const [isBusy, setBusy] = useState(false);
  const [status, setStatus] = useState('');
  const [error, setError] = useState('');
  if (!source) return { cells: null, notice: null };
  const kind: FileKind = isXlsxMedia(source.mediaType, source.name)
    ? 'workbook'
    : isZipMedia(source.mediaType, source.name)
      ? 'archive'
      : 'file';
  const verbs = fileVerbs(fileHost(), kind, canShareArtifactFiles(source.name, source.mediaType));
  const run = (verb: FileVerb) => {
    closeMenu?.();
    setBusy(true);
    setPress({ verb, isFailed: false });
    setStatus('');
    setError('');
    void source
      .load()
      .then((blob) => handOff(verb, blob, source, kind))
      .then((done) => {
        setStatus(done.status);
        setPress(null);
      })
      .catch((cause: unknown) => {
        setError(failure(verb, kind, source.name, cause));
        setPress({ verb, isFailed: true });
      })
      .finally(() => setBusy(false));
  };
  return {
    cells: createElement(FileActionCells, { verbs, press, isBusy, inMenu: !!closeMenu, run }),
    notice: createElement(FileActionNotice, { status, error }),
  };
}
