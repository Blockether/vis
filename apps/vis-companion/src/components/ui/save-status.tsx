import { AlertIcon, AppIcon, LoadingIcon } from '../icons';
import type { SaveStatus } from './use-save-status';

const feedback = {
  dirty: { message: 'Unsaved', ink: 'text-warn' },
  saving: { message: 'Saving…', ink: 'text-warn' },
  saved: { message: 'Saved', ink: 'text-ok' },
  error: { message: 'Not saved', ink: 'text-err' },
};

export function SaveIndicator({ status = 'idle', label, text = false, icon = !text }: {
  status?: SaveStatus;
  label: string;
  text?: boolean;
  icon?: boolean;
}) {
  if (status === 'idle') return null;
  const { message, ink } = feedback[status];
  return (
    <span role="status" aria-label={`${label}: ${message}`} title={message} data-save-status={status}
      className={`inline-flex shrink-0 items-center justify-center align-middle ${ink} ${text ? 'face-app type-settings-detail gap-(--layout-xs)' : 'ml-(--layout-xs) size-3.5'}`}>
      {icon && (status === 'saving' ? <LoadingIcon className="size-3.5" />
        : status === 'saved' ? <AppIcon name="cloud" className="size-3.5" />
        : status === 'error' ? <AlertIcon className="size-3.5" />
        : <span aria-hidden="true" className="size-1.5 bg-current" />)}
      {text && message}
    </span>
  );
}
