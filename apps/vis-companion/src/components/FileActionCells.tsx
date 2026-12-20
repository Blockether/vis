import { type ReactNode } from 'react';
import { type FileVerb } from '../lib/artifact-save';
import { ArrowOutIcon, CircleXIcon, DownloadIcon, ShareIcon } from './icons';
import { Button } from '@/components/ui/button';

/** The verb a running or failed press belongs to. */
export type Press = { verb: FileVerb; isFailed: boolean } | null;

function verbIcon(verb: FileVerb): ReactNode {
  if (verb === 'Share') return <ShareIcon />;
  if (verb === 'Open in app') return <ArrowOutIcon />;
  return <DownloadIcon />;
}

export function FileActionCells({ verbs, press, isBusy, layout, run }: {
  verbs: readonly FileVerb[];
  press: Press;
  isBusy: boolean;
  layout: 'band' | 'icon';
  run: (verb: FileVerb) => void;
}) {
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
    return (
      <Button
        key={verb}
        variant={layout === 'icon' ? 'ghost' : 'band'}
        size={layout === 'icon' ? 'icon' : 'default'}
        disabled={isBusy}
        aria-busy={isPressed && isBusy}
        title={text}
        className={isFailed ? (layout === 'icon' ? 'text-err-ink' : 'bg-warn-surface') : undefined}
        onClick={() => run(verb)}
      >
        <span className="flex items-center gap-(--layout-gap)">
          {isFailed ? <CircleXIcon /> : verbIcon(verb)}
          <span className="sr-only">{text}</span>
        </span>
      </Button>
    );
  });
  return <>{cells}</>;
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
