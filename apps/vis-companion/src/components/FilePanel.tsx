/**
 * THE FILES THAT THE READER OPENED, BESIDE THE TRANSCRIPT.
 *
 * On a wide screen a press on a path opens the file here, in a tab, instead of in a
 * sheet over the transcript. The reader keeps the conversation in view and can step
 * between the files. A press on an open file moves its tab to the new line.
 */

import { createPortal } from "react-dom";
import { useLayoutEffect, useRef, useState, type ReactNode, type KeyboardEvent as ReactKeyboardEvent } from "react";

import type { GatewayClient } from "../lib/gateway";
import { fileCommentsPrompt, type FileComment } from "../lib/file-comments";
import type { OpenFile } from "../lib/open-files";
import { homeifyPath } from "../lib/path";
import { fileName, useSessionFile, type SessionFileRead } from "../lib/session-file";
import { FileBody, type LineComments } from "./FileView";
import { DropdownMenu } from "./ui/dropdown-menu";
import { ChevronIcon, FileTypeIcon, VisibilityIcon } from "./icons";
import { OpenInMenu } from "./OpenInMenu";
import { Button, CloseButton } from "@/components/ui/button";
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
 * The row above a file: Preview, the path, the line and Open in. The side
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
  if (!onClose && !folder && line === undefined) return null;
  return (
    <div className={cn(
      "flex min-h-8 shrink-0 items-center gap-(--layout-gap) border-b border-edge face-app type-badge mouse:min-h-7",
      onClose && children ? "pl-0" : "pl-(--layout-md)",
      onClose ? "pr-0" : "pr-(--layout-sm)",
    )}>
      <div className="flex min-w-0 flex-1 items-center gap-(--layout-xs)">
        {children}
        <p className="flex min-w-0 items-baseline" title={homeifyPath(path)}>
          <span className="min-w-0 truncate text-dialog-hint [direction:rtl]">
            <bdi>{folder}</bdi>
          </span>
          {onClose && <span className="truncate emphasis-heading text-white">{name}</span>}
          {line !== undefined && (
            <span className="ml-(--layout-sm) shrink-0 figures-table text-accent-ink">
              L{line}
            </span>
          )}
        </p>
      </div>
      {onClose && <OpenInMenu client={client} sid={sid} path={path} line={line} onFailure={onFailure} />}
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
  previewSlot,
  openerSlot,
  notes,
}: {
  client: GatewayClient;
  sid: string;
  file: OpenFile;
  previewSlot: HTMLElement | null;
  openerSlot: HTMLElement | null;
  notes: LineComments;
}) {
  const read = useSessionFile(client, sid, file.path, file.line);
  return (
    <>
      {openerSlot && createPortal(
        <OpenInMenu compact client={client} sid={sid} path={file.path} line={file.line} onFailure={read.setFailure} />,
        openerSlot,
      )}
      <SessionFileView client={client} sid={sid} file={file} read={read} previewSlot={previewSlot} notes={notes} />
    </>
  );
}

function previewFormat(read: SessionFileRead, file: OpenFile) {
  const text = read.file?.kind === "text" && read.file.lines.length ? read.file : null;
  return text && isMarkdownMedia(undefined, file.path) ? "Markdown"
    : text && !text.is_truncated && text.first_line === 1 && /\.html?$/i.test(file.path) ? "HTML"
    : null;
}

export function SessionFileView({
  client,
  sid,
  file,
  read,
  previewSlot,
  notes,
  onClose,
}: {
  client: GatewayClient;
  sid: string;
  file: OpenFile;
  read: SessionFileRead;
  previewSlot?: HTMLElement | null;
  notes?: LineComments;
  onClose?: () => void;
}) {
  const [preview, setPreview] = useState(false);
  const format = previewFormat(read, file);
  const toggle = format && (
    <Button
      variant="plain"
      data-keep-draft=""
      aria-label={`${format} preview`}
      aria-pressed={preview}
      title={preview ? "Show source" : "Show preview"}
      className="grid size-8 shrink-0 place-items-center text-dialog-hint hover:text-white aria-pressed:text-accent-ink mouse:size-7"
      onClick={() => setPreview(!preview)}
    >
      <VisibilityIcon shown={preview} className={onClose ? undefined : "size-3"} />
    </Button>
  );
  return (
    <>
      {previewSlot && createPortal(toggle, previewSlot)}
      <FilePathBar
        onClose={onClose}
        client={client}
        sid={sid}
        path={file.path}
        line={file.line}
        onFailure={read.setFailure}
      >
        {onClose && toggle}
      </FilePathBar>
      <div className={cn("min-h-0 flex-1 overflow-auto overscroll-contain", preview ? "bg-panel" : "bg-code py-(--layout-xs) face-app type-badge")}>
        <FileBody
          client={client}
          path={file.path}
          line={file.line}
          read={read}
          preview={preview ? format : null}
          notes={notes}
        />
      </div>
    </>
  );
}

function commentCounts(comments: readonly FileComment[]) {
  const counts = new Map<string, number>();
  for (const comment of comments)
    counts.set(comment.path, (counts.get(comment.path) ?? 0) + 1);
  return counts;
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
  const [openerSlot, setOpenerSlot] = useState<HTMLDivElement | null>(null);
  const [previewSlot, setPreviewSlot] = useState<HTMLDivElement | null>(null);
  const shown = files.find((file) => file.path === active) ?? files[0];
  const leftArrow = useRef<HTMLButtonElement>(null);
  const rightArrow = useRef<HTMLButtonElement>(null);
  const tabStrip = useRef<HTMLDivElement>(null);
  const [edges, setEdges] = useState({ left: false, right: false });
  const overflow = Object.values(edges).some(Boolean);
  const thumb = useRef<HTMLDivElement>(null);
  function measureTabs() {
    const strip = tabStrip.current;
    if (!strip) return;
    const { scrollLeft, scrollWidth, clientWidth } = strip;
    const available = clientWidth + (leftArrow.current?.offsetWidth ?? 0) + (rightArrow.current?.offsetWidth ?? 0);
    const aligned = scrollWidth <= available;
    const left = !aligned && scrollLeft > 0.5;
    const right = !aligned && scrollLeft + clientWidth < scrollWidth - 0.5;
    setEdges((old) => old.left === left && old.right === right ? old : { left, right });
    if (thumb.current && scrollWidth) {
      thumb.current.style.width = `${100 * clientWidth / scrollWidth}%`;
      thumb.current.style.left = `${100 * scrollLeft / scrollWidth}%`;
    }
  }
  function tabArrow(back: boolean) {
    if (!overflow) return null;
    const label = back ? "Scroll tabs left" : "Scroll tabs right";
    function scroll() {
      const strip = tabStrip.current!;
      const bounds = strip.getBoundingClientRect();
      const tabs = Array.from(strip.children);
      if (back) tabs.reverse();
      for (const tab of tabs) {
        const rect = tab.getBoundingClientRect();
        const delta = back ? rect.left - bounds.left : rect.right - bounds.right;
        if (back ? delta < -0.5 : delta > 0.5) {
          strip.scrollLeft += delta;
          break;
        }
      }
    }
    return (
      <Button variant="plain" ref={back ? leftArrow : rightArrow} aria-label={label} title={label}
        disabled={back ? !edges.left : !edges.right} onClick={scroll}
        className="grid w-8 shrink-0 place-items-center text-dialog-hint hover:text-white disabled:opacity-30 mouse:w-7">
        <ChevronIcon back={back} className="size-3.5" />
      </Button>
    );
  }
  const selectedTab = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    const strip = tabStrip.current;
    const tab = selectedTab.current;
    if (!strip || !tab) return;
    const reveal = () => {
      const bounds = strip.getBoundingClientRect();
      const rect = tab.getBoundingClientRect();
      if (rect.left < bounds.left) strip.scrollLeft += rect.left - bounds.left;
      else if (rect.right > bounds.right) strip.scrollLeft += rect.right - bounds.right;
      measureTabs();
    };
    reveal();
    if (typeof ResizeObserver === "undefined") return;
    const observer = new ResizeObserver(reveal);
    observer.observe(strip);
    for (const child of strip.children) observer.observe(child);
    return () => observer.disconnect();
  }, [shown?.path, files.length, overflow]);

  useLayoutEffect(() => {
    const strip = tabStrip.current;
    if (!strip) return;
    const wheel = (event: WheelEvent) => {
      if (event.ctrlKey || event.shiftKey || event.deltaX || !event.deltaY) return;
      const unit = event.deltaMode === 1 ? 16 : event.deltaMode === 2 ? strip.clientWidth : 1;
      const before = strip.scrollLeft;
      strip.scrollLeft += event.deltaY * unit;
      if (strip.scrollLeft !== before) event.preventDefault();
    };
    strip.addEventListener("wheel", wheel, { passive: false });
    return () => strip.removeEventListener("wheel", wheel);
  }, []);

  const counts = commentCounts(comments);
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
      <div className="flex min-h-9 shrink-0 items-stretch border-b border-edge-strong pr-(--layout-safe-right-xs) mouse:min-h-8">
        {tabArrow(true)}
        <div className="relative min-w-0 flex-1">
          <div
            ref={tabStrip}
            onScroll={measureTabs}
            role="tablist"
            aria-label="Open files"
            className="absolute inset-0 flex items-stretch overflow-x-auto"
            onKeyDown={selectByKey}
          >
            {files.map((file) => {
              const isSelected = file === shown;
              const name = fileName(file.path);
              return (
                <div
                  key={file.path}
                  ref={isSelected ? selectedTab : null}
                  className={cn(
                    "group flex max-w-44 shrink-0 items-center border-r border-edge",
                    isSelected
                      ? "bg-code text-white shadow-[inset_0_3px_var(--color-accent)]"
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
                    className="flex h-full min-w-0 items-center gap-(--layout-xs) pl-(--layout-sm) face-app type-caption focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-accent"
                    onClick={() => onSelect(file.path)}
                  >
                    <FileTypeIcon path={file.path} className="size-3" />
                    <span className="min-w-0 truncate">{name}</span>
                    {counts.get(file.path) ? (
                      <span
                        className="shrink-0 figures-table text-accent-ink"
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
                      !isSelected &&
                        "mouse:opacity-0 mouse:group-hover:opacity-100 mouse:focus-visible:opacity-100",
                    )}
                    onClick={() => onCloseFile(file.path)}
                  />
                </div>
              );
            })}
          </div>
          {edges.left && <div className="pointer-events-none absolute inset-y-0 left-0 w-5 bg-linear-to-r from-panel" />}
          {edges.right && <div className="pointer-events-none absolute inset-y-0 right-0 w-5 bg-linear-to-l from-panel" />}
          {overflow && <div ref={thumb} className="pointer-events-none absolute bottom-0 h-0.5 bg-dialog-hint/40" />}
        </div>
        {tabArrow(false)}
        {files.length > 1 && (
          <DropdownMenu variant="band" label="List open files" align="end"
            className="w-8 shrink-0 text-dialog-hint mouse:w-7"
            icon={<ChevronIcon open className="size-3" />}
            items={files.map((file) => ({
              id: file.path,
              label: files.some((other) => other !== file && fileName(other.path) === fileName(file.path))
                ? homeifyPath(file.path) : fileName(file.path),
              icon: <FileTypeIcon path={file.path} />,
              checked: file === shown,
            }))}
            onSelect={onSelect}
          />
        )}
        <div ref={setPreviewSlot} className="flex shrink-0 items-center empty:hidden" />
        <div ref={setOpenerSlot} className="flex shrink-0 items-center empty:hidden" />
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
            previewSlot={previewSlot}
            openerSlot={openerSlot}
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
        <div className="flex min-h-9 shrink-0 items-center gap-(--layout-md) border-t border-edge-strong pl-(--layout-md) pr-(--layout-safe-right-md) pb-(--layout-safe-bottom) mouse:min-h-8">
          <p className="min-w-0 flex-1 truncate face-app type-caption text-dialog-hint">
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
