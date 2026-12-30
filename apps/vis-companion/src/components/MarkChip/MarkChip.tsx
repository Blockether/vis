import { designLabel } from '@/lib/paste';
import { FileReferenceChip } from '@/components/FileReferenceChip/FileReferenceChip';
import { Button } from '@/components/Button/Button';
import { iconSize } from '@/lib/ui/classes';
import { keepKeyboard } from '@/lib/keyboard';
import { ImageIcon, PasteIcon, ViewOptionsIcon } from '@/components/Icons/Icons';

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
    <Button
      variant="info"
      size="inline"
      nativeClick
      leadingIcon={<Icon className={iconSize.chip} />}
      aria-label={mark.kind === 'image' ? `Open ${mark.name} full screen` : `Edit ${mark.name}`}
      title={mark.kind === 'image' ? 'Open and edit this picture' : design ?? 'Edit this paste'}
      onMouseDown={keepKeyboard}
      onClick={mark.kind === 'image' ? onView : () => commands.openPaste(mark.id)}
      trailingAction={{
        nativeClick: true,
        'aria-label': `Remove ${mark.name}`,
        title: 'Remove',
        onMouseDown: keepKeyboard,
        onClick: () => (mark.kind === 'image' ? commands.removeAttachment(mark.id) : commands.removePaste(mark.id)),
      }}
    >
      <span className="max-w-[46vw] truncate">{label}</span>
    </Button>
  );
}
