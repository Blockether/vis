/**
 * THE FILES THAT THE READER OPENED, BESIDE THE TRANSCRIPT.
 *
 * On a wide screen a press on a path opens the file here, in a tab, instead of in a
 * sheet over the transcript. The reader keeps the conversation in view and can step
 * between the files. A press on an open file moves its tab to the new line.
 */

import { useState, type ReactNode, type KeyboardEvent as ReactKeyboardEvent } from "react";

import type { GatewayClient } from "../lib/gateway";
import { fileCommentsPrompt, type FileComment } from "../lib/file-comments";
import type { OpenFile } from "../lib/open-files";
import { homeifyPath } from "../lib/path";
import { fileName, useSessionFile, type SessionFileRead } from "../lib/session-file";
import { FileBody, type LineComments } from "./FileView";
import { FileTypeIcon } from "./icons";
import { OpenInMenu } from "./OpenInMenu";
import { Button, CloseButton } from "@/components/ui/button";
import { ToggleGroup, ToggleGroupItem } from "./ui/toggle-group";
import { isMarkdownMedia } from "../lib/artifacts";
import { cn } from "@/lib/utils";

/** The folder of a path, with its closing slash, and its name. */
function splitPath(path: string): [string, string] {
  const slash = path.lastIndexOf("/");
  return slash < 0
    ? ["", path]
    : [path.slice(0, slash + 1), path.slice(slash + 1)];
}

/**
 * The row above a file: its folder and name, the line, Preview and Open in. The side
 * panel and the phone sheet share it, so a file looks the same in both.
 */
function FilePathBar({
  client,
  sid,
  path,
  line,
  onFailure,
  onClose,
  children,
}: {
  client: GatewayClient;
  sid: string;
  path: string;
  line?: number;
  onFailure: (failure: string | null) => void;
  /** A close control at the end, for a sheet without its own band. */
  onClose?: () => void;
  children?: ReactNode;
}) {
  // The home folder shows as `~`, as in the TUI.
  const [folder, name] = splitPath(homeifyPath(path));
  return (
    <div className={cn("flex min-h-8 shrink-0 items-center gap-2 border-b border-edge pl-3 font-mono text-chip mouse:min-h-7", onClose ? "pr-0" : "pr-2")}>
      <div className="flex min-w-0 flex-1 items-center gap-1">
        <p className="flex min-w-0 items-baseline" title={homeifyPath(path)}>
          <span className="min-w-0 truncate text-dialog-hint [direction:rtl]">
            <bdi>{folder}</bdi>
          </span>
          {onClose && <span className="truncate font-semibold text-white">{name}</span>}
          {line !== undefined && (
            <span className="ml-2 shrink-0 tabular-nums text-accent-ink">
              L{line}
            </span>
          )}
        </p>
        {children}
      </div>
      <OpenInMenu
        client={client}
        sid={sid}
        path={path}
        line={line}
        onFailure={onFailure}
      />
      {onClose && (
        <CloseButton
          size="sm"
          aria-label={`Close ${name}`}
          onClick={onClose}
        />
      )}
    </div>
  );
}

function OpenFileView({
  client,
  sid,
  file,
  notes,
}: {
  client: GatewayClient;
  sid: string;
  file: OpenFile;
  notes: LineComments;
}) {
  const read = useSessionFile(client, sid, file.path, file.line);
  return <SessionFileView client={client} sid={sid} file={file} read={read} notes={notes} />;
}

export function SessionFileView({
  client,
  sid,
  file,
  read,
  notes,
  onClose,
}: {
  client: GatewayClient;
  sid: string;
  file: OpenFile;
  read: SessionFileRead;
  notes?: LineComments;
  onClose?: () => void;
}) {
  const [preview, setPreview] = useState(false);
  const markdown = read.file?.kind === "text" && read.file.lines.length > 0 && isMarkdownMedia(undefined, file.path);
  return (
    <>
      <FilePathBar
        onClose={onClose}
        client={client}
        sid={sid}
        path={file.path}
        line={file.line}
        onFailure={read.setFailure}
      >
        {markdown && (
          <ToggleGroup type="single" variant="compact" aria-label="Markdown view"
            className="ml-auto h-5 [&>button]:relative [&>button]:px-1.5 [&>button]:after:absolute [&>button]:after:-inset-y-1.5 [&>button]:after:inset-x-0 mouse:[&>button]:px-2"
            value={preview ? "preview" : "source"} onValueChange={(mode) => setPreview(mode === "preview")}>
            <ToggleGroupItem value="source">Source</ToggleGroupItem>
            <ToggleGroupItem value="preview">Preview</ToggleGroupItem>
          </ToggleGroup>
        )}
      </FilePathBar>
      <div className={cn("min-h-0 flex-1 overflow-auto overscroll-contain", preview ? "bg-panel" : "bg-code py-1 font-mono text-chip")}>
        <FileBody
          client={client}
          path={file.path}
          line={file.line}
          read={read}
          preview={preview}
          notes={notes}
        />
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
  comments = [],
  onAddComment,
  onDropComment,
  onPrompt,
}: {
  client: GatewayClient;
  sid: string;
  files: OpenFile[];
  active: string | null;
  onSelect: (path: string) => void;
  onCloseFile: (path: string) => void;
  onClose: () => void;
  /** The comments of the reader on lines of the open files. */
  comments?: readonly FileComment[];
  onAddComment?: (comment: Omit<FileComment, "id">) => void;
  onDropComment?: (id: string) => void;
  /** Put one prompt with every comment into the composer. */
  onPrompt?: (text: string) => void;
}) {
  const shown = files.find((file) => file.path === active) ?? files[0];
  const counts = new Map<string, number>();
  for (const comment of comments)
    counts.set(comment.path, (counts.get(comment.path) ?? 0) + 1);
  const selectByKey = (event: ReactKeyboardEvent<HTMLDivElement>) => {
    const step =
      event.key === "ArrowRight" ? 1 : event.key === "ArrowLeft" ? -1 : 0;
    if (step === 0 || !shown) return;
    event.preventDefault();
    const at = files.indexOf(shown);
    const next = files[(at + step + files.length) % files.length].path;
    onSelect(next);
    event.currentTarget
      .querySelector<HTMLElement>(`[data-file-tab="${CSS.escape(next)}"]`)
      ?.focus();
  };
  return (
    <aside
      aria-label="Files"
      className="flex h-full min-h-0 min-w-0 flex-col border-t border-edge-strong bg-panel"
    >
      {/* A low bar: the file gets the room. */}
      <div className="flex min-h-9 shrink-0 items-stretch border-b border-edge-strong pr-[max(0.25rem,env(safe-area-inset-right))] mouse:min-h-8">
        <div
          role="tablist"
          aria-label="Open files"
          className="flex min-w-0 flex-1 items-stretch overflow-x-auto"
          onKeyDown={selectByKey}
        >
          {files.map((file) => {
            const isSelected = file === shown;
            const name = fileName(file.path);
            return (
              <div
                key={file.path}
                className={cn(
                  "group flex max-w-56 shrink-0 items-center border-r border-edge",
                  isSelected
                    ? "bg-code text-white"
                    : "text-dialog-hint hover:text-white",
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
                  {counts.get(file.path) ? (
                    <span
                      className="shrink-0 tabular-nums text-accent-ink"
                      aria-label={`${counts.get(file.path)} comments`}
                    >
                      {counts.get(file.path)}
                    </span>
                  ) : null}
                </Button>
                <CloseButton
                  size="sm"
                  aria-label={`Close ${name}`}
                  className={cn(
                    "mx-1",
                    !isSelected &&
                      "mouse:opacity-0 mouse:group-hover:opacity-100 mouse:focus-visible:opacity-100",
                  )}
                  onClick={() => onCloseFile(file.path)}
                />
              </div>
            );
          })}
        </div>
        {files.length > 1 && (
          <CloseButton
            aria-label="Close files"
            size="sm"
            className="self-center"
            onClick={onClose}
          />
        )}
      </div>
      {shown && (
        <div
          role="tabpanel"
          aria-label={fileName(shown.path)}
          className="flex min-h-0 flex-1 flex-col"
        >
          <OpenFileView
            key={`${shown.path}:${shown.line ?? ""}`}
            client={client}
            sid={sid}
            file={shown}
            notes={{
              comments: comments.filter(
                (comment) => comment.path === shown.path,
              ),
              onAdd: onAddComment ?? (() => {}),
              onDrop: onDropComment ?? (() => {}),
            }}
          />
        </div>
      )}
      {/* The comments wait at the foot, so the tabs keep the bar. */}
      {onPrompt && comments.length > 0 && (
        <div className="flex min-h-9 shrink-0 items-center gap-3 border-t border-edge-strong pl-3 pr-[max(0.75rem,env(safe-area-inset-right))] pb-[env(safe-area-inset-bottom)] mouse:min-h-8">
          <p className="min-w-0 flex-1 truncate font-mono text-meta text-dialog-hint">
            {comments.length === 1
              ? "1 comment"
              : `${comments.length} comments`}
          </p>
          <Button
            variant="default"
            size="inline"
            title="Put every comment into the message box"
            onClick={() => onPrompt(fileCommentsPrompt(comments))}
          >
            Prepare prompt
          </Button>
        </div>
      )}
    </aside>
  );
}
