import { forwardRef, useState, type ComponentPropsWithRef, type InputHTMLAttributes, type ReactNode } from 'react';
import type { VariantProps } from 'class-variance-authority';
import { cn } from '@/lib/utils';
import { VisibilityIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { Textarea } from '@/components/Textarea/Textarea';
import { inputVariants } from './input-variants';

type InputProps = Omit<InputHTMLAttributes<HTMLInputElement>, 'size'> & {
  icon?: ReactNode;
  action?: ReactNode;
  actionOutside?: boolean;
  inputClassName?: string;
  size?: NonNullable<VariantProps<typeof inputVariants>['size']> | number;
  htmlSize?: number;
};

// The wrapper extends short fields to the touch target and holds the icon and action.
// Placement classes apply to the wrapper. Use inputClassName to style the field.
type FieldProps =
  | (InputProps & { multiline?: false; ref?: ComponentPropsWithRef<'input'>['ref'] })
  | (ComponentPropsWithRef<typeof Textarea> & { multiline: true });

export function Input(field: FieldProps) {
  if (field.multiline) {
    const { multiline: _, ...props } = field;
    return <Textarea {...props} />;
  }
  return <SingleLineInput {...field} />;
}

function SingleLineInput(field: Extract<FieldProps, { multiline?: false }>) {
  const { ref, className, inputClassName, icon, action, actionOutside, size, htmlSize, multiline: _, ...props } = field;
  const [revealed, setRevealed] = useState(false);
  const secret = props.type === 'password';
  const visible = secret && revealed && !props.disabled;
  const toggleLabel = visible ? 'Hide value' : 'Show value';
  const trailing = secret ? (
    <Button
      type="button"
      size="icon"
      variant="ghost"
      aria-label={toggleLabel}
      title={toggleLabel}
      disabled={props.disabled}
      onClick={(event) => {
        event.currentTarget.focus({ preventScroll: true });
        setRevealed(!visible);
      }}
    >
      <VisibilityIcon shown={!visible} className="size-(--icon-action)" />
    </Button>
  ) : action;
  return (
    <span
      data-slot="input-wrapper"
      onBlurCapture={secret ? (event) => {
        if (!event.currentTarget.contains(event.relatedTarget)) setRevealed(false);
      } : undefined}
      className={cn("relative block w-full min-w-0 self-center before:absolute before:inset-x-0 before:bottom-full before:h-(--layout-input-reach) before:content-[''] after:absolute after:inset-x-0 after:top-full after:h-(--layout-input-reach) after:content-[''] mouse:before:content-none mouse:after:content-none", actionOutside && "flex items-center gap-(--layout-md)", className)}
      onPointerDown={(event) => {
        // Focus the input on presses in the outer strips. Keep native caret placement inside it.
        if (event.target === event.currentTarget) {
          event.preventDefault();
          event.currentTarget.querySelector('input')?.focus();
        }
      }}
    >
      <input
        ref={ref}
        data-slot="input"
        size={typeof size === 'number' ? size : htmlSize}
        className={cn(
          inputVariants({ size: typeof size === 'string' ? size : undefined, hasIcon: !!icon, hasAction: !!trailing && !actionOutside }),
          // Keep the password dots distinct. Keep the usual spacing for other text.
          secret && !visible && 'spacing-wordmark',
          inputClassName,
        )}
        {...props}
        type={visible ? 'text' : props.type}
      />
      {icon && (
        <span
          aria-hidden="true"
          className="pointer-events-none absolute inset-y-0 left-(--layout-field-inset) rail-icon my-auto text-dialog-hint"
        >
          {icon}
        </span>
      )}
      {trailing && (
        <span className={cn(
          'flex items-center text-white',
          actionOutside ? 'shrink-0' : 'absolute inset-y-0 right-0',
          secret && !actionOutside && 'w-(--layout-button) justify-center mouse:w-(--layout-action)',
        )}>{trailing}</span>
      )}
    </span>
  );
}

type CommitInputProps = Omit<InputHTMLAttributes<HTMLInputElement>, 'value' | 'onChange' | 'onBlur' | 'onKeyDown'> & {
  value: string;
  onCommit: (value: string) => void;
};

// Enter or loss of focus saves the value. Escape discards the unsaved text.
export const CommitInput = forwardRef<HTMLInputElement, CommitInputProps>(function CommitInput(
  { value, onCommit, size, ...props },
  ref,
) {
  const [pending, setPending] = useState<{ base: string; text: string }>();
  const draft = pending?.base === value ? pending.text : value;
  const commit = (input: HTMLInputElement) => {
    const next = input.value.trim();
    const valid = input.validity.valid && (!props.required || next !== '');
    setPending(undefined);
    if (valid && next !== value) onCommit(next);
  };
  return <Input {...props} ref={ref} data-slot="commit-input" htmlSize={size} value={draft}
    onChange={(event) => setPending({ base: value, text: event.currentTarget.value })}
    onBlur={(event) => commit(event.currentTarget)}
    onKeyDown={(event) => {
      if (event.nativeEvent.isComposing) return;
      if (event.key === 'Enter') {
        event.preventDefault();
        event.currentTarget.blur();
      } else if (event.key === 'Escape' && draft !== value) {
        event.preventDefault();
        setPending(undefined);
      }
    }}
  />;
});
CommitInput.displayName = 'CommitInput';
