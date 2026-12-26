import { iconSize } from '@/components/ui/classes';
import { designLabel } from '../lib/paste';
import { inlineChip } from './ui/inline-chip-variants';
import { FileReferenceChip } from './FileReferenceChip';
import { Button } from './ui/button';
import { keepKeyboard } from '../lib/keyboard';
import { CloseIcon, ImageIcon, PasteIcon, ViewOptionsIcon } from './icons';

/** One composer marker that stands for staged content: a file, picture or long paste. */
export type ComposerMark = {
  /** The exact text of the marker in the composer, e.g. `[IMAGE #1]`. */
  token: string;
  /** The name the chip's buttons use, e.g. `photo.png` or `pasted block 1`. */
  name: string;
} & ({ kind: 'file' } | { kind: 'image'; id: string; src: string } | { kind: 'paste'; id: number });

/** What the chips do with the content they stand for. */
export type ComposerMarkCommands = {
  openPaste: (id: number) => void;
  removePaste: (id: number) => void;
  editAttachment: (id: string, edited: Blob) => void | Promise<void>;
  removeAttachment: (id: string) => void;
};

/**
 * A marker drawn in the message box, as it looks in a sent message: the label opens the
 * picture or the paste, × after the divider removes it. It sits in the text, so it is as wide as it looks.
 */
export function MarkChip({
  mark, commands, onView,
}: {
  mark: ComposerMark;
  commands: ComposerMarkCommands;
  onView: () => void;
}) {
  if (mark.kind === 'file') return <FileReferenceChip token={mark.token} path={mark.name} editing />;
  const design = designLabel(mark.token);
  const Icon = mark.kind === 'image' ? ImageIcon : design ? ViewOptionsIcon : PasteIcon;
  const label = mark.kind === 'image' ? mark.token.slice(1, -1).replace(/^IMAGE/, 'Image') : design ?? `Pasted #${mark.id}`;
  return (
    <span className={inlineChip({ editing: true, split: true })}>
      <Button variant="plain" nativeClick
        type="button"
        aria-label={mark.kind === 'image' ? `Open ${mark.name} full screen` : `Edit ${mark.name}`}
        title={mark.kind === 'image' ? 'Open and edit this picture' : design ?? 'Edit this paste'}
        onMouseDown={keepKeyboard}
        onClick={mark.kind === 'image' ? onView : () => commands.openPaste(mark.id)}
        className="inline-flex h-4 items-center gap-(--layout-xs) pl-(--layout-compact) pr-(--layout-sm) hover:text-dialog-foreground"
      >
        <Icon className="size-(--vis-icon-mark)" />
        {design ? <span className="max-w-[46vw] truncate">{label}</span> : label}
      </Button>
      <span aria-hidden="true" data-chip-divider className="h-3 w-px shrink-0 bg-code-duration/40" />
      <Button variant="plain" nativeClick
        type="button"
        aria-label={`Remove ${mark.name}`}
        title="Remove"
        onMouseDown={keepKeyboard}
        onClick={() => (mark.kind === 'image' ? commands.removeAttachment(mark.id) : commands.removePaste(mark.id))}
        className="inline-flex h-4 min-w-6 items-center justify-center text-dialog-hint hover:text-err-ink"
      >
        <CloseIcon className={iconSize.mark} />
      </Button>
    </span>
  );
}
