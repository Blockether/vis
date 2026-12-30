import type { ComponentPropsWithoutRef, ReactNode } from 'react';
import { keepKeyboard, keepKeyboardInside } from '@/lib/keyboard';
import { useHoldPress } from '@/lib/use-hold-press';
import { cn } from '@/lib/utils';
import { SendIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';

type DivProps = ComponentPropsWithoutRef<'div'>;

export function ConversationComposer({ className, onMouseDown, ...props }: DivProps) {
  return (
    <div
      {...props}
      data-composer-card
      className={cn('relative bg-input transition-colors sm:border sm:border-field-edge', className)}
      onMouseDown={(event) => {
        onMouseDown?.(event);
        if (!event.defaultPrevented) keepKeyboardInside(event);
      }}
    />
  );
}

// The screen supplies the draft editor; its editing and shortcuts belong to the conversation.
export function ConversationComposerBody({ editor, actions, children }: {
  editor: ReactNode;
  actions: ReactNode;
  children?: ReactNode;
}) {
  return (
    <div className="flex flex-col gap-(--layout-composer-gap) edge-inner py-(--layout-composer-padding)">
      {editor}
      {children}
      {actions}
    </div>
  );
}

export function ConversationComposerActions({ className, ...props }: DivProps) {
  return <div {...props} className={cn('composer-actions flex items-center icon-row', className)} />;
}

const BUTTON_TYPE = 'button';

type ComposerSendProps = {
  label: string;
  title?: string;
  disabled?: boolean;
  className?: string;
} & (
  | { type?: typeof BUTTON_TYPE; onSend: () => void; onHold?: () => void }
  | { type: 'submit'; onSend?: never; onHold?: never }
);

export function ConversationComposerSend({ type = BUTTON_TYPE, label, title, disabled, className, onSend, onHold }: ComposerSendProps) {
  const press = useHoldPress(() => onSend?.(), onHold);
  return (
    <Button
      type={type}
      variant="composer-send"
      nativeClick={type === 'submit'}
      className={cn('text-accent-ink enabled:hover:text-white disabled:text-muted', className)}
      onMouseDown={keepKeyboard}
      {...(type === BUTTON_TYPE ? press : {})}
      // Android opens a menu on a long press, which would cancel the hold.
      onContextMenu={type === BUTTON_TYPE ? (event) => event.preventDefault() : undefined}
      disabled={disabled}
      aria-label={label}
      title={title}
    >
      <SendIcon />
    </Button>
  );
}
