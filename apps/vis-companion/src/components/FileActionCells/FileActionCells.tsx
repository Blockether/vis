import { archiveOpenVerb, keepArchive } from '@/lib/artifact-open';
import { artifactShareVerb, shareArtifact } from '@/lib/artifact-share';
import { isZipMedia } from '@/lib/artifacts';
import { useState, type ReactNode } from 'react';
import { type FileVerb } from '@/lib/artifact-save';
import { ArrowOutIcon, CircleXIcon, DownloadIcon, ShareIcon } from '@/components/Icons/Icons';
import { DropdownMenuItem } from '@/components/DropdownMenu/DropdownMenu';
import { COMPACT_MENU } from '@/lib/ui/menu-sizes';
import { Button } from '@/components/Button/Button';
import { iconSize } from '@/lib/ui/classes';

/** The verb a running or failed press belongs to. */
export type Press = { verb: FileVerb; isFailed: boolean } | null;

function verbIcon(verb: FileVerb, className?: string): ReactNode {
  if (verb === 'Share') return <ShareIcon className={className} />;
  if (verb === 'Open in app') return <ArrowOutIcon className={className} />;
  return <DownloadIcon className={className} />;
}

type FileActions = {
  verbs: readonly FileVerb[];
  press: Press;
  isBusy: boolean;
  inMenu: boolean;
  run: (verb: FileVerb) => void;
};

export function FileActionCells(props: FileActions | ShareFile) {
  if ('load' in props) return <FileShare {...props} />;
  const { verbs, press, isBusy, inMenu, run } = props;
  const cells = verbs.map((verb) => {
    const isPressed = press?.verb === verb;
    const isFailed = isPressed && press.isFailed;
    const text = isFailed
      ? 'Try again'
      : isPressed && isBusy
        ? verb === 'Save…'
          ? 'Saving…'
          : `${verb.replace(/…$/u, '')}…`
        : verb;
    if (inMenu) {
      return (
        <DropdownMenuItem key={verb} size="sm" role="menuitem" className={COMPACT_MENU.item}
          disabled={isBusy} aria-busy={isPressed && isBusy} onSelect={() => run(verb)}>
          {verbIcon(verb)}
          {verb}
        </DropdownMenuItem>
      );
    }
    return (
      <Button key={verb} variant="ghost" size="icon"
        disabled={isBusy}
        aria-busy={isPressed && isBusy}
        title={text}
        aria-label={text}
        className={isFailed ? 'text-err-ink' : undefined}
        onClick={() => run(verb)}
      >
        {isFailed ? <CircleXIcon className={iconSize.action} /> : verbIcon(verb, iconSize.action)}
      </Button>
    );
  });
  if (inMenu) return <>{cells}</>;
  return <div className="flex shrink-0 items-center icon-row self-center px-(--layout-gutter)">{cells}</div>;
}

export function FileActionNotice({ status, error }: { status: string; error: string }) {
  return (
    <>
      <span role="status" className="sr-only">
        {status}
      </span>
      {error ? (
        <div
          role="alert"
          className="absolute inset-x-4 top-3 z-20 mx-auto max-w-lg border border-dialog-edge bg-warn-surface px-(--layout-md) py-(--layout-sm) text-center face-app type-media-badge text-answer-foreground shadow-float"
        >
          {error}
        </div>
      ) : null}
    </>
  );
}

type ShareFile = {
  name: string;
  mediaType?: string;
  /** What the outcome and the share sheet call this file, e.g. `Video`. */
  noun?: string;
  /** Resolves the file's original bytes. */
  load: () => Promise<Blob>;
};

function FileShare({
  name,
  mediaType = '',
  noun = 'File',
  load,
}: ShareFile) {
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
        {verbIcon(verb.startsWith('Show in') ? 'Open in app' : verb === 'Share' ? 'Share' : 'Download')}
      </Button>
    </>
  );
}
