/**
 * THE FILES THAT THE READER OPENED, BESIDE THE TRANSCRIPT.
 *
 * On a wide screen a press on a path opens the file here, in a tab, instead of in a
 * sheet over the transcript. The reader keeps the conversation in view and can step
 * between the files. A press on an open file moves its tab to the new line.
 */

import { useState, type KeyboardEvent as ReactKeyboardEvent } from 'react';

import type { GatewayClient } from '../lib/gateway';
import type { OpenFile } from '../lib/open-files';
import { homeifyPath } from '../lib/path';
import { fileName, useSessionFile } from '../lib/session-file';
import { FileBody } from './FileView';
import { ArrowOutIcon, FileTypeIcon } from './icons';
import { Button, CloseButton } from '@/components/ui/button';
import { CopyButton } from '@/components/ui/copy-button';
import { cn } from '@/lib/utils';

/** The folder of a path, with its closing slash, and its name. */
function splitPath(path: string): [string, string] {
  const slash = path.lastIndexOf('/');
  return slash < 0 ? ['', path] : [path.slice(0, slash + 1), path.slice(slash + 1)];
}

function OpenFileView({ client, sid, file }: { client: GatewayClient; sid: string; file: OpenFile }) {
  const read = useSessionFile(client, sid, file.path, file.line);
  const [isOpening, setIsOpening] = useState(false);
  // The home folder shows as `~`, as in the TUI. Copy keeps the full path.
  const [folder, name] = splitPath(homeifyPath(file.path));
  const openThere = () => {
    setIsOpening(true);
    read.setFailure(null);
    void client
      .openPath(sid, file.path)
      .catch((cause: unknown) => read.setFailure((cause as Error).message))
      .finally(() => setIsOpening(false));
  };
  return (
    <>
      <div className="flex min-h-9 shrink-0 items-center gap-2 border-b border-edge pl-3 font-mono text-meta mouse:min-h-8">
        {/* The folder gives way first, so the name stays readable in a narrow panel. */}
        <p className="flex min-w-0 flex-1 items-baseline" title={homeifyPath(file.path)}>
          <span className="min-w-0 truncate text-dialog-hint [direction:rtl]">
            <bdi>{folder}</bdi>
          </span>
          <span className="shrink-0 font-semibold text-white">{name}</span>
          {file.line !== undefined && <span className="ml-2 shrink-0 tabular-nums text-accent-ink">L{file.line}</span>}
        </p>
        <CopyButton value={file.path} label="Copy path" />
        <Button variant="band" size="icon" title="Open in editor" aria-label="Open in editor" disabled={isOpening} onClick={openThere}>
          <ArrowOutIcon />
        </Button>
      </div>
      <div className="min-h-0 flex-1 overflow-auto overscroll-contain bg-code py-1 font-mono text-chip">
        <FileBody client={client} path={file.path} line={file.line} read={read} />
      </div>
    </>
  );
}

/** The panel of open files: one tab for each file, and the file of the chosen tab. */
export function FilePanel({
  client,
  sid,
  files,
  active,
  onSelect,
  onCloseFile,
  onClose,
}: {
  client: GatewayClient;
  sid: string;
  files: OpenFile[];
  active: string | null;
  onSelect: (path: string) => void;
  onCloseFile: (path: string) => void;
  onClose: () => void;
}) {
  const shown = files.find((file) => file.path === active) ?? files[0];
  const selectByKey = (event: ReactKeyboardEvent<HTMLDivElement>) => {
    const step = event.key === 'ArrowRight' ? 1 : event.key === 'ArrowLeft' ? -1 : 0;
    if (step === 0 || !shown) return;
    event.preventDefault();
    const at = files.indexOf(shown);
    const next = files[(at + step + files.length) % files.length].path;
    onSelect(next);
    event.currentTarget.querySelector<HTMLElement>(`[data-file-tab="${CSS.escape(next)}"]`)?.focus();
  };
  return (
    <aside aria-label="Files" className="flex h-full min-h-0 min-w-0 flex-col bg-panel">
      {/* The height of the session header beside it: its rule continues the header's line. */}
      <div className="box-content flex min-h-13 shrink-0 items-stretch border-b border-edge-strong pr-[max(0.75rem,env(safe-area-inset-right))]">
        <div role="tablist" aria-label="Open files" className="flex min-w-0 flex-1 items-stretch overflow-x-auto" onKeyDown={selectByKey}>
          {files.map((file) => {
            const isSelected = file === shown;
            const name = fileName(file.path);
            return (
              <div
                key={file.path}
                className={cn(
                  'group flex max-w-56 shrink-0 items-center border-r border-edge',
                  isSelected ? 'bg-code text-white' : 'text-dialog-hint hover:text-white',
                )}
              >
                <Button
                  variant="plain"
                  role="tab"
                  data-file-tab={file.path}
                  aria-selected={isSelected}
                  tabIndex={isSelected ? 0 : -1}
                  title={homeifyPath(file.path)}
                  className="flex h-full min-w-0 items-center gap-1.5 pl-3 font-mono text-meta focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-accent"
                  onClick={() => onSelect(file.path)}
                >
                  <FileTypeIcon path={file.path} />
                  <span className="min-w-0 truncate">{name}</span>
                </Button>
                <CloseButton
                  size="sm"
                  aria-label={`Close ${name}`}
                  className={cn('mx-1', !isSelected && 'mouse:opacity-0 mouse:group-hover:opacity-100 mouse:focus-visible:opacity-100')}
                  onClick={() => onCloseFile(file.path)}
                />
              </div>
            );
          })}
        </div>
        <CloseButton aria-label="Close files" size="band" onClick={onClose} />
      </div>
      {shown && (
        <div role="tabpanel" aria-label={fileName(shown.path)} className="flex min-h-0 flex-1 flex-col">
          <OpenFileView key={`${shown.path}:${shown.line ?? ''}`} client={client} sid={sid} file={shown} />
        </div>
      )}
    </aside>
  );
}
