import { type ReactNode } from 'react';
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

export function FileActionCells({ verbs, press, isBusy, inMenu, run }: {
  verbs: readonly FileVerb[];
  press: Press;
  isBusy: boolean;
  inMenu: boolean;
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
  return <div className="flex shrink-0 items-center gap-(--layout-icon-gap) self-center px-(--layout-gutter)">{cells}</div>;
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
