import { AlertIcon, LoadingIcon } from '../icons';
import type { SaveStatus } from './use-save-status';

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
      className={`inline-flex shrink-0 items-center justify-center align-middle ml-(--layout-xs) size-(--vis-icon-row) ${ink}`}>
      {status === 'saving' ? <LoadingIcon className="size-(--vis-icon-row)" />
        : status === 'error' ? <AlertIcon className="size-(--vis-icon-row)" />
        : <span aria-hidden="true" className="size-(--vis-status-mark-size) bg-current" />}
    </span>
  );
}
