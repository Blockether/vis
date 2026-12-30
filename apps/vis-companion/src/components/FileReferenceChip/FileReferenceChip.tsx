import { inlineChip } from '@/lib/ui/inline-chip-variants';
import { useOpenPath } from '@/lib/open-path';
import { keepKeyboard } from '@/lib/keyboard';
import { FileTypeIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';

export function FileReferenceChip({ path, token, editing = false }: { path: string; token: string; editing?: boolean }) {
  const openPath = useOpenPath();
  const label = path.split('/').at(-1) || path;
  const props = {
    title: path,
    'data-file-reference': token,
    className: inlineChip({ editing }),
  };
  const content = (
    <>
      <FileTypeIcon path={path} className="size-(--icon-chip)" />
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
