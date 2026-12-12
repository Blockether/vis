import { keepKeyboard } from '../lib/keyboard';
import { ImageIcon, PasteIcon } from './icons';

/** One composer marker that stands for staged content: a picture or a long paste. */
export type ComposerMark = {
  /** The exact text of the marker in the composer, e.g. `[IMAGE #1]`. */
  token: string;
  /** The name the chip's buttons use, e.g. `photo.png` or `pasted block 1`. */
  name: string;
} & ({ kind: 'image'; id: string; src: string } | { kind: 'paste'; id: number });

/** What the chips do with the content they stand for. */
export type ComposerMarkCommands = {
  openPaste: (id: number) => void;
  removePaste: (id: number) => void;
  editAttachment: (id: string, edited: Blob) => void | Promise<void>;
  removeAttachment: (id: string) => void;
};

/**
 * A marker drawn in the message box, as it looks in a sent message: the label opens the
 * picture or the paste, × removes it. It sits in the text, so it is as wide as it looks.
 */
export function MarkChip({
  mark, commands, onView,
}: {
  mark: ComposerMark;
  commands: ComposerMarkCommands;
  onView: () => void;
}) {
  const Icon = mark.kind === 'image' ? ImageIcon : PasteIcon;
  const label = mark.kind === 'image' ? mark.token.slice(1, -1).replace(/^IMAGE/, 'Image') : `Pasted #${mark.id}`;
  return (
    // One line of the box, border and all, so a line with a chip is no taller than one without.
    <span className="box-border inline-flex h-4 items-center whitespace-nowrap border border-field-edge bg-code align-top font-mono text-meta font-semibold leading-[14px] text-accent-ink">
      <button
        type="button"
        aria-label={mark.kind === 'image' ? `Open ${mark.name} full screen` : `Edit ${mark.name}`}
        title={mark.kind === 'image' ? 'Open and edit this picture' : 'Edit this paste'}
        onMouseDown={keepKeyboard}
        onClick={mark.kind === 'image' ? onView : () => commands.openPaste(mark.id)}
        className="inline-flex cursor-pointer items-center pl-1 hover:text-dialog-foreground"
      >
        <Icon className="mr-1 size-3 text-dialog-hint" />
        {label}
      </button>
      <button
        type="button"
        aria-label={`Remove ${mark.name}`}
        title="Remove"
        onMouseDown={keepKeyboard}
        onClick={() => (mark.kind === 'image' ? commands.removeAttachment(mark.id) : commands.removePaste(mark.id))}
        className="cursor-pointer px-1 text-dialog-hint hover:text-err"
      >
        ×
      </button>
    </span>
  );
}
