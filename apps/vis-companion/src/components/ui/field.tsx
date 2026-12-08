import type { ReactNode } from 'react';

/** Label one field with its visible name. */
export function Field({ label, children }: { label: ReactNode; children: ReactNode }) {
  return (
    <label className="flex min-w-0 flex-col items-start gap-1 font-mono text-meta font-medium text-dialog-hint">
      <span>{label}</span>
      {children}
    </label>
  );
}
