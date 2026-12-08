import { forwardRef, useState, type InputHTMLAttributes, type ReactNode } from 'react';
import { fieldClass } from './classes';

export const Input = forwardRef<
  HTMLInputElement,
  InputHTMLAttributes<HTMLInputElement> & { icon?: ReactNode; action?: ReactNode; sizeMode?: 'compact' | 'form' }
>(function Input({ className = '', icon, action, sizeMode = 'compact', ...props }, ref) {
  // Keep password mask dots distinct without changing plain-text spacing.
  const masked = props.type === 'password' ? 'tracking-[0.15em]' : '';
  return (
    <span
      className={`relative block w-full min-w-0 self-center before:absolute before:inset-x-0 before:-top-1.5 before:h-1.5 before:content-[''] after:absolute after:inset-x-0 after:-bottom-1.5 after:h-1.5 after:content-[''] mouse:before:content-none mouse:after:content-none ${className}`}
      onPointerDown={(event) => {
        // Only the outer hit strips focus here; native text and action presses pass through.
        if (event.target === event.currentTarget) {
          event.preventDefault();
          event.currentTarget.querySelector('input')?.focus();
        }
      }}
    >
      <input
        ref={ref}
        className={`${fieldClass} py-0.5 ${sizeMode === 'form' ? 'h-11 text-base mouse:h-8 mouse:text-ui' : 'h-8 text-ui mouse:h-7'} ${icon ? 'pl-8 sm:pl-9' : 'pl-2.5 sm:pl-3'} ${action ? 'pr-10 mouse:pr-8 [&::-webkit-search-cancel-button]:hidden' : 'pr-2.5 sm:pr-3'} ${masked}`}
        {...props}
      />
      {icon && (
        <span
          aria-hidden="true"
          className="pointer-events-none absolute inset-y-0 left-2.5 flex items-center text-dialog-hint sm:left-3"
        >
          {icon}
        </span>
      )}
      {action && (
        <span className="absolute inset-y-0 right-0 flex items-center text-white">{action}</span>
      )}
    </span>
  );
});

/** Edit one saved value. Enter or blur saves; Escape discards the unsaved text. */
export function CommitInput({ value, onCommit, ...props }: Omit<InputHTMLAttributes<HTMLInputElement>, 'value' | 'onChange' | 'onBlur' | 'onKeyDown'> & {
  value: string;
  onCommit: (value: string) => void;
}) {
  const [pending, setPending] = useState<{ base: string; text: string }>();
  const draft = pending?.base === value ? pending.text : value;
  const commit = (input: HTMLInputElement) => {
    const next = input.value.trim();
    const valid = input.validity.valid && (!props.required || next !== '');
    setPending(undefined);
    if (valid && next !== value) onCommit(next);
  };
  return <Input {...props} sizeMode="form" value={draft}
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
}
