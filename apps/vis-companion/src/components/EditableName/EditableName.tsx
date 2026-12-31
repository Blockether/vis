import { Input } from '@/components/Input/Input';
import { forwardRef, useState, type InputHTMLAttributes } from 'react';
import { Button } from '@/components/Button/Button';
import { cn } from '@/lib/utils';

/**
 * The bare field underneath every name edited directly on a navigator face.
 *
 * It removes only browser furniture. The caller supplies the name's existing type face,
 * while `fit` says whether sibling ink must stay beside a word-sized field or the title owns
 * the whole track. This became shared when session titles joined header names: two hand-stripped
 * inputs would be two subtly different definitions of direct editing.
 */
export const EditableNameField = forwardRef<
  HTMLInputElement,
  Omit<InputHTMLAttributes<HTMLInputElement>, 'className'> & {
    face: string;
    fit?: 'content' | 'track';
  }
>(function EditableNameField({ face, fit = 'content', ...props }, ref) {
  return (
    <Input bare
      ref={ref}
      className={`${face} appearance-none border-0 bg-transparent p-0 focus:outline-none ${
        fit === 'track' ? 'min-w-0 w-full' : ''
      }`}
      {...props}
    />
  );
});

/**
 * A name that edits IN PLACE, and does not move when it does.
 *
 * The resting name and the field it becomes are the same box: the same class list,
 * and a field stripped of the browser defaults the FACE does not speak (`border-0`, no
 * ring, no native appearance) — paper and padding belong to the face, or a name that is
 * a coloured tag loses its colour the moment a caret arrives — sized by `size` in
 * CHARACTERS — the header is a mono
 * face, so one character is one column and the field is exactly as wide as the word it
 * replaced. Anything width-guessing (a `w-full` field, a measured span) shifts the
 * qualifier beside it the moment the caret arrives, which is the jump this exists to
 * refuse.
 *
 * Enter commits, Escape restores, and leaving commits too — a phone keyboard is
 * dismissed far more often than Enter is pressed.
 */
export function EditableName({
  value,
  label,
  face,
  onCommit,
}: {
  value: string;
  label: string;
  /**
   * The TYPE the name is set in — required, and spelled `face` rather than
   * `className` because it is not a call site positioning a control: this field
   * has to read as the heading it replaces, in the heading's own ink, or the
   * screen changes shape the moment a caret arrives.
   */
  face: string;
  onCommit: (name: string) => void;
}) {
  const [draft, setDraft] = useState<string | null>(null);
  if (draft === null)
    return (
      <Button
        variant="plain"
        nativeClick
        // The title keeps its text style when it becomes an input.
        type="button"
        aria-label={label}
        title={label}
        onClick={() => setDraft(value)}
        className={cn('text-left mouse:hover:text-accent-ink focus-visible:outline-none focus-visible:underline', face)}
      >
        {value}
      </Button>
    );
  const commit = () => {
    setDraft(null);
    if (draft.trim() !== value) onCommit(draft.trim());
  };
  return (
    <EditableNameField
      autoFocus
      aria-label={label}
      value={draft}
      size={Math.max(draft.length, 1)}
      onChange={(event) => setDraft(event.target.value)}
      onBlur={commit}
      onKeyDown={(event) => {
        if (event.key === 'Enter') commit();
        if (event.key === 'Escape') {
          event.preventDefault();
          setDraft(null);
        }
      }}
      face={face}
    />
  );
}
