import type { VariantProps } from 'class-variance-authority';
import { forwardRef, type ComponentPropsWithoutRef, type CSSProperties } from 'react';
import { cn } from '@/lib/utils';
import { ButtonBase, Button } from '@/components/Button/Button';
import { toastFillVariants, toastTrackVariants, toastVariants } from './toast-variants';

type ToastProps = ComponentPropsWithoutRef<'div'> & VariantProps<typeof toastVariants> & {
  source?: string;
  onDismiss: () => void;
  /** The place of this notice in the queue, with the two page turns. */
  page?: { index: number; total: number; onPrevious: () => void; onNext: () => void };
  /** The full time on screen and the time left. */
  countdown?: { durationMs: number; remainingMs: number };
};

/**
 * The border shows the notice level. The close button stays at the end of the first row.
 * A rule stops at the end of the title, and the message stops after four lines.
 * The counter shows how many pages wait. The bottom bar shows the time left on this page.
 * A notice behind the current page keeps its time until it shows again.
 */
export const Toast = forwardRef<HTMLDivElement, ToastProps>(function Toast({
  variant,
  title,
  source,
  onDismiss,
  page,
  countdown,
  children,
  className,
  ...props
}, ref) {
  const isPaged = page !== undefined && page.total > 1;
  const isHeaded = Boolean(title || source);
  const close = <Button variant="close" aria-label="Dismiss" onClick={onDismiss} />;
  const turn = 'grid size-6 shrink-0 place-items-center text-muted hover:text-dialog-foreground';

  return (
    <div
      role="status"
      {...props}
      ref={ref}
      data-slot="toast"
      className={cn(toastVariants({ variant }), countdown && 'border-b-0', className)}
    >
      {isHeaded ? (
        <>
          <div className="mb-(--layout-xs) flex items-center gap-(--layout-xs)">
            <div className="min-w-0 flex-1 truncate border-b border-edge-strong">
              {title ? <span className="emphasis-strong">{title}</span> : null}
              {title && source ? <span className="text-muted"> · </span> : null}
              {source ? <span className="text-muted">{source}</span> : null}
            </div>
            {close}
          </div>
          <div className="line-clamp-4 pr-(--layout-sm) whitespace-pre-wrap">{children}</div>
        </>
      ) : (
        <div className="flex items-start gap-(--layout-xs)">
          <div className="line-clamp-4 min-w-0 flex-1 pt-(--layout-xs) whitespace-pre-wrap">{children}</div>
          {close}
        </div>
      )}
      {isPaged ? (
        // The pager lies above the reach of the close button.
        <div className="relative flex items-center justify-end text-muted figures-table">
          <ButtonBase type="button" aria-label="Previous notice" title="Previous notice" className={turn} onClick={page.onPrevious}>
            ‹
          </ButtonBase>
          <span aria-label={`Notice ${page.index + 1} of ${page.total}`}>
            {page.index + 1}/{page.total}
          </span>
          <ButtonBase type="button" aria-label="Next notice" title="Next notice" className={turn} onClick={page.onNext}>
            ›
          </ButtonBase>
        </div>
      ) : null}
      {countdown ? (
        <div aria-hidden="true" className={toastTrackVariants({ variant })} />
      ) : null}
      {countdown ? (
        <div
          key={countdown.remainingMs}
          aria-hidden="true"
          className={toastFillVariants({ variant })}
          style={
            {
              '--toast-left': String(Math.min(1, countdown.remainingMs / countdown.durationMs)),
              animationDuration: `${countdown.remainingMs}ms`,
            } as CSSProperties
          }
        />
      ) : null}
    </div>
  );
});
Toast.displayName = 'Toast';
