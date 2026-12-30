import { useId, type ReactNode } from 'react';

export function ViewSection({ label, description, icon, children }: {
  label?: string; description?: string; icon?: ReactNode; children: ReactNode;
}) {
  const heading = useId();
  return (
    <section aria-labelledby={label ? heading : undefined} className="min-w-0 space-y-(--layout-md) rounded-none border border-edge-strong bg-panel px-(--layout-lg) py-(--layout-md)">
      {(label || icon || description) && (
        <header className="space-y-(--layout-hairline)">
          {label ? <h3 id={heading} className="flex items-center gap-(--layout-gap) type-copy emphasis-heading text-white">{icon}{label}</h3> : icon}
          {description && <p className="type-detail text-dialog-hint">{description}</p>}
        </header>
      )}
      {children}
    </section>
  );
}
