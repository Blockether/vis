import { AlertIcon, LoadingIcon } from '@/components/Icons/Icons';
import type { SaveStatus } from '@/lib/ui/use-save-status';

const feedback = {
  dirty: { message: 'Unsaved', ink: 'text-warn' },
  saving: { message: 'Saving…', ink: 'text-warn' },
  saved: { message: 'Saved', ink: 'text-ok' },
  error: { message: 'Not saved', ink: 'text-err' },
};

export function SaveIndicator({ status = 'idle', label }: {
  status?: SaveStatus;
  label: string;
}) {
  if (status === 'idle') return null;
  const { message, ink } = feedback[status];
  if (status === 'saved') {
    return <span role="status" aria-label={`${label}: ${message}`} className="sr-only">{message}</span>;
  }
  return (
    <span role="status" aria-label={`${label}: ${message}`} title={message} data-save-status={status}
      className={`inline-flex shrink-0 items-center justify-center align-middle ml-(--layout-xs) size-(--icon-row) ${ink}`}>
      {status === 'saving' ? <LoadingIcon className="size-(--icon-row)" />
        : status === 'error' ? <AlertIcon className="size-(--icon-row)" />
        : <span aria-hidden="true" className="size-(--status-mark-size) bg-current" />}
    </span>
  );
}
