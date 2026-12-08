import type { ReactNode } from 'react';
import { CloseButton } from './button';

/**
 * A SHORT STATE MESSAGE, with one optional title band and one way out.
 *
 * Plain banners remain compact prose. A titled banner owns its two-line hierarchy and
 * padding here, while its dismiss control becomes the trailing band cell: no call site
 * can strand the close mark inside spare left/right padding or put the detail back beside
 * the title. `neutral` is for information that is neither success, warning nor failure.
 */
export function Banner({
  kind,
  title,
  dismiss,
  role = 'status',
  children,
}: {
  kind: 'neutral' | 'ok' | 'warn' | 'err';
  role?: 'status' | 'alert';
  title?: ReactNode;
  dismiss?: { label: string; onClick: () => void };
  children: ReactNode;
}) {
  const colors = {
    neutral: 'border-edge-strong bg-level-project text-footer-strong',
    ok: 'border-ok/50 bg-ok/10 text-footer-strong',
    warn: 'border-warn-strong/60 bg-warn-surface text-warn',
    err: 'border-err/50 bg-err/10 text-err',
  }[kind];
  const isTitled = title !== undefined;

  return (
    <div
      className={`border font-mono text-body [overflow-wrap:anywhere] ${colors} ${
        isTitled ? 'flex min-h-12 items-stretch p-0' : dismiss ? 'flex items-center gap-2 py-1 pr-1 pl-3' : 'px-3 py-2'
      }`}
      role={role}
    >
      {isTitled ? (
        <>
          <div className="min-w-0 flex-1 px-3 py-1">
            <div className="block text-title font-bold">{title}</div>
            <div className="block truncate text-body text-footer-strong">{children}</div>
          </div>
          {dismiss ? <CloseButton isBand label={dismiss.label} onClick={dismiss.onClick} /> : null}
        </>
      ) : dismiss ? (
        <>
          <div className="min-w-0 flex-1 py-1">{children}</div>
          <CloseButton label={dismiss.label} onClick={dismiss.onClick} />
        </>
      ) : (
        children
      )}
    </div>
  );
}
