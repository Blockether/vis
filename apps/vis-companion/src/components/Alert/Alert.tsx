import type { VariantProps } from 'class-variance-authority';
import { forwardRef, type ComponentPropsWithoutRef, type ReactNode } from 'react';
import { cn } from '@/lib/utils';
import { alertVariants } from './alert-variants';
import { Button } from '@/components/Button/Button';

type AlertProps = Omit<ComponentPropsWithoutRef<'div'>, 'title'> & VariantProps<typeof alertVariants> & {
  title?: ReactNode;
  dismiss?: { label: string; onClick: () => void };
};

// Use a short message on its own or add a title band. The band keeps the
// title above the detail and puts the close control at its trailing edge.
export const Alert = forwardRef<HTMLDivElement, AlertProps>(function Alert({
  variant,
  title,
  dismiss,
  role = 'status',
  children,
  className,
  ...props
}, ref) {
  const isTitled = title !== undefined;
  const layout = isTitled ? 'flex min-h-(--layout-alert) items-stretch p-0' : dismiss ? 'flex items-center gap-(--layout-gap) py-(--layout-xs) pr-(--layout-xs) pl-(--layout-md)' : 'px-(--layout-md) py-(--layout-sm)';

  return (
    <div {...props} ref={ref} data-slot="alert" role={role} className={cn(alertVariants({ variant }), layout, className)}>
      {isTitled ? (
        <>
          <div className="min-w-0 flex-1 px-(--layout-md) py-(--layout-xs)">
            <div className="block type-title emphasis-strong">{title}</div>
            <div className="block truncate type-body text-footer-strong">{children}</div>
          </div>
          {dismiss ? <Button variant="close" size="band" aria-label={dismiss.label} onClick={dismiss.onClick} /> : null}
        </>
      ) : dismiss ? (
        <>
          <div className="min-w-0 flex-1 py-(--layout-xs)">{children}</div>
          <Button variant="close" aria-label={dismiss.label} onClick={dismiss.onClick} />
        </>
      ) : (
        children
      )}
    </div>
  );
});
Alert.displayName = 'Alert';
