import { designLabel } from '@/lib/paste';
import { FileReferenceChip } from '@/components/FileReferenceChip';
import { Chip } from '@/components/Chip';
import { iconSize } from '@/lib/ui/classes';
import { keepKeyboard } from '@/lib/keyboard';
import { ImageIcon, PasteIcon, ViewOptionsIcon } from '@/components/Icons';

/** One composer marker that stands for staged content: a file, picture or long paste. */
export type ComposerMark = {
  /** The exact text of the marker in the composer, e.g. `[IMAGE:abcdefghijkl]`. */
  token: string;
  /** The name the chip's buttons use, e.g. `photo.png` or `pasted block`. */
  name: string;
} & ({ kind: 'file' } | { kind: 'image'; id: string; src: string } | { kind: 'paste'; id: string });

/** What the chips do with the content they stand for. */
export type ComposerMarkCommands = {
  openPaste: (id: string) => void;
  removePaste: (id: string) => void;
  editAttachment: (id: string, edited: Blob) => void | Promise<void>;
  removeAttachment: (id: string) => void;
};

/**
 * A marker drawn in the message box, as it looks in a sent message: the label opens the
 * picture or the paste. The cross removes it without taking the keyboard.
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
  const label = mark.kind === 'image' ? 'Image' : design ?? 'Pasted';
  return (
    <Chip
      size="inline"
      nativeClick
      leadingIcon={<Icon className={iconSize.chip} />}
      aria-label={mark.kind === 'image' ? `Open ${mark.name} full screen` : `Edit ${mark.name}`}
      title={mark.kind === 'image' ? 'Open and edit this picture' : design ?? 'Edit this paste'}
      onMouseDown={keepKeyboard}
      onClick={mark.kind === 'image' ? onView : () => commands.openPaste(mark.id)}
      removeLabel={`Remove ${mark.name}`}
      onRemove={() => (mark.kind === 'image' ? commands.removeAttachment(mark.id) : commands.removePaste(mark.id))}
    >
      <span className="block max-w-[46vw] truncate">{label}</span>
    </Chip>
  );
}
