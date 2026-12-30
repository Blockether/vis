import { useState } from 'react';
import { archiveOpenVerb, keepArchive } from '@/lib/artifact-open';
import { artifactShareVerb, shareArtifact } from '@/lib/artifact-share';
import { isZipMedia } from '@/lib/artifacts';
import { ArrowOutIcon, DownloadIcon, ShareIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';

/**
 * A file's share control, docked in its caption or row. A `<video>`'s own
 * controls offer no way to send a clip on, so one the model produced could be
 * watched and never shared. The bytes are asked for on each press, and the
 * outcome is said beside the button.
 */
export function MediaShareButton({
  name,
  mediaType = '',
  noun = 'File',
  load,
}: {
  name: string;
  mediaType?: string;
  /** What the outcome and the share sheet call this file, e.g. `Video`. */
  noun?: string;
  /** Resolves the file's original bytes. */
  load: () => Promise<Blob>;
}) {
  // Probed once: the share sheet cannot appear or disappear under a mounted file.
  const [archive] = useState(() => isZipMedia(mediaType, name));
  const [verb] = useState(() => (archive ? archiveOpenVerb() : artifactShareVerb(name, mediaType)));
  const [busy, setBusy] = useState(false);
  const [notice, setNotice] = useState('');
  const share = async () => {
    setBusy(true);
    setNotice('');
    try {
      const blob = await load();
      if (archive) setNotice(await keepArchive(blob, name, mediaType));
      else setNotice(await shareArtifact(blob, name, mediaType, {
        dialogTitle: `Share ${noun.toLowerCase()}`,
        noun,
      }));
    } catch {
      setNotice(archive ? 'Could not save archive. Try again.' : `Could not share ${noun.toLowerCase()}. Try again.`);
    }
    setBusy(false);
  };
  return (
    <>
      <span role="status" className="shrink-0 empty:hidden">
        {notice}
      </span>
      {/* The glyph sits on the name's inset, and its touch reach stays off the
          clip's own controls above the caption. */}
      <Button
        size="icon"
        variant="ghost"
        aria-label={`${verb} ${name}`}
        title={`${verb} ${name}`}
        disabled={busy}
        className="-my-(--layout-xs) after:top-0 after:translate-y-0"
        onClick={() => void share()}
      >
        {verb === 'Share' ? <ShareIcon /> : verb.startsWith('Show in') ? <ArrowOutIcon /> : <DownloadIcon />}
      </Button>
    </>
  );
}
