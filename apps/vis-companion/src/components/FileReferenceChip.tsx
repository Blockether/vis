import { useOpenPath } from '../lib/open-path';
import { keepKeyboard } from '../lib/keyboard';
import { FileTypeIcon } from './icons';
import { Button } from './ui/button';

export function FileReferenceChip({ path, token, editing = false }: { path: string; token: string; editing?: boolean }) {
  const openPath = useOpenPath();
  const label = path.split('/').at(-1) || path;
  const props = {
    title: path,
    'data-file-reference': token,
    className: `inline-flex max-w-full items-center gap-1 whitespace-nowrap border border-field-edge bg-code px-1 font-mono text-meta font-semibold text-accent-ink ${editing ? 'h-4 align-top leading-[14px]' : 'align-baseline leading-[12px]'}`,
  };
  const content = (
    <>
      <FileTypeIcon path={path} className={editing ? 'size-2.5 text-link' : 'size-3 text-link'} />
      <span className="max-w-[30ch] truncate">{label}</span>
    </>
  );
  if (!openPath) return <span {...props}>{content}</span>;
  return (
    <Button {...props} variant="plain" nativeClick type="button" aria-label={`Open ${path}`}
      onMouseDown={keepKeyboard} onClick={() => openPath(path)}>
      {content}
    </Button>
  );
}
