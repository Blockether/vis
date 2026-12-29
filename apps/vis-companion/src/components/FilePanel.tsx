/**
 * THE FILES THAT THE READER OPENED, BESIDE THE TRANSCRIPT.
 *
 * On a wide screen a press on a path opens the file here, in a tab, instead of in a
 * sheet over the transcript. The reader keeps the conversation in view and can step
 * between the files. A press on an open file moves its tab to the new line.
 */

import { useLayoutEffect, useRef, useState, type ReactNode, type KeyboardEvent as ReactKeyboardEvent } from "react";

import type { GatewayClient } from "../lib/gateway";
import { fileCommentsPrompt, type FileComment } from "../lib/file-comments";
import type { OpenFile } from "../lib/open-files";
import { useVisitState } from "../lib/review-memory";
import { homeifyPath } from "../lib/path";
import { fileName, useSessionFile, type SessionFileRead } from "../lib/session-file";
import { FileBody, type LineComments } from "./FileView";
import { DropdownMenu } from "./ui/dropdown-menu";
import { Closable } from "./ui/closable";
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
  if (!onClose && !folder) return null;
  return (
    <div className="edge-start edge-end flex min-h-8 shrink-0 items-center icon-row border-b border-edge face-app type-caption mouse:min-h-7">
      <div className="flex min-w-0 flex-1 items-center icon-row">
        {children}
        <p className="flex min-w-0 items-baseline" title={homeifyPath(path)}>
          <span className="min-w-0 truncate text-dialog-hint [direction:rtl]">
            <bdi>{folder}</bdi>
          </span>
          {onClose && <span className="truncate emphasis-heading text-white">{name}</span>}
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

function previewKind(path: string) {
  return isMarkdownMedia(undefined, path) ? "Markdown" : /\.html?$/i.test(path) ? "HTML" : null;
}

function previewFormat(read: SessionFileRead, file: OpenFile) {
  const text = read.file;
  if (text?.kind !== "text" || !text.lines.length) return null;
  const kind = previewKind(file.path);
  return kind === "HTML" && (text.is_truncated || text.first_line !== 1) ? null : kind;
}

function useFilePreview(client: GatewayClient, sid: string, path: string) {
  return useVisitState(
    previewKind(path) ? JSON.stringify([client.base, sid, "file-preview", path]) : null,
    false,
  );
}

function PreviewButton({ client, sid, path, format, onSelect, phone = false, disabled = false }: {
  client: GatewayClient;
  sid: string;
  path: string;
  format: "Markdown" | "HTML";
  onSelect?: (path: string) => void;
  phone?: boolean;
  disabled?: boolean;
}) {
  const [preview, setPreview] = useFilePreview(client, sid, path);
  return (
    <Button
      variant={phone ? "ghost" : "plain"}
      size={phone ? "icon" : undefined}
      data-keep-draft=""
      aria-label={onSelect ? `${format} preview for ${path}` : `${format} preview`}
      aria-pressed={preview}
      disabled={disabled}
      title={preview ? "Show source" : "Show preview"}
      className={phone ? "aria-pressed:text-accent-ink" : cn(
        "flex w-9 shrink-0 items-center justify-center hover:opacity-80 mouse:w-5",
        !onSelect && "text-accent-foreground",
      )}
      onClick={() => {
        setPreview(!preview);
        onSelect?.(path);
      }}
    >
      <VisibilityIcon shown={preview} className={phone ? undefined : "size-(--vis-icon-chip)"} />
    </Button>
  );
}

/** Images and the file tree can resize the document and its viewport independently. */
function useFileScroll(key: string, ready: boolean) {
  const ref = useRef<HTMLDivElement>(null);
  const [saved, save] = useVisitState<number | null>(key, null);
  useLayoutEffect(() => {
    const box = ref.current;
    if (!box || !ready) return;
    // Capture the last scroll before removing the file tree changes the viewport.
    let top = saved ?? box.scrollTop;
    let observer: ResizeObserver | undefined;
    const restore = () => { box.scrollTop = top; };
    if (saved !== null) restore();
    const article = box.querySelector("article");
    if (top > 0 && typeof ResizeObserver !== "undefined") {
      observer = new ResizeObserver(restore);
      observer.observe(box);
      if (article) observer.observe(article);
    }
    const stop = () => {
      observer?.disconnect();
      observer = undefined;
    };
    const remember = () => {
      if (!observer) top = box.scrollTop;
    };
    box.addEventListener("scroll", remember);
    box.addEventListener("wheel", stop, { passive: true });
    box.addEventListener("pointerdown", stop);
    box.addEventListener("keydown", stop);
    box.addEventListener("touchstart", stop, { passive: true });
    return () => {
      stop();
      box.removeEventListener("scroll", remember);
      box.removeEventListener("wheel", stop);
      box.removeEventListener("pointerdown", stop);
      box.removeEventListener("keydown", stop);
      box.removeEventListener("touchstart", stop);
      save(top);
    };
  }, [ready, saved, save]);
  return ref;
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
  const format = previewFormat(read, file);
  const [enabled] = useFilePreview(client, sid, file.path);
  const preview = enabled && format;
  const scroll = useFileScroll(
    JSON.stringify([client.base, sid, "file-scroll", file.path, file.line, preview || "source"]),
    !!read.file,
  );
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
        {onClose && format && <PreviewButton phone client={client} sid={sid} path={file.path} format={format} />}
      </FilePathBar>
      <div ref={scroll} className={cn("min-h-0 flex-1 overflow-auto overscroll-contain", preview ? "bg-panel" : "bg-code py-(--layout-xs) face-code type-trace-detail")}>
        <FileBody
          sid={sid}
          client={client}
          path={file.path}
          line={file.line}
          read={read}
          preview={preview || null}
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
  const read = useSessionFile(client, sid, shown?.path ?? "", shown?.line);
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
      <Button variant="ghost" size="icon" ref={back ? leftArrow : rightArrow} aria-label={label} title={label}
        disabled={back ? !edges.left : !edges.right} onClick={scroll}
        className={cn("disabled:opacity-30", back ? "ml-(--layout-edge)" : "narrow-glyph")}>
        <ChevronIcon back={back} className="size-(--vis-icon-action)" />
      </Button>
    );
  }
  const selectedTab = useRef<HTMLSpanElement>(null);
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
      className="flex h-full min-h-0 min-w-0 flex-col bg-panel"
    >
      {/* A low bar: the file gets the room. */}
      <div className="flex min-h-9 shrink-0 items-center icon-row shadow-[inset_0_1px_var(--color-edge-strong),inset_0_-1px_var(--color-edge-strong)] edge-end mouse:min-h-6">
        {tabArrow(true)}
        <div className="relative min-w-0 flex-1 self-stretch">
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
              const format = previewKind(file.path);
              return (
                <Closable
                  key={file.path}
                  ref={isSelected ? selectedTab : null}
                  face="tab"
                  icon={<FileTypeIcon path={file.path} />}
                  label={name}
                  selected={isSelected}
                  action={format && (
                    <PreviewButton client={client} sid={sid} path={file.path} format={format}
                      disabled={isSelected && !previewFormat(read, file)}
                      onSelect={isSelected ? undefined : onSelect} />
                  )}
                  open={{
                    ...{ "data-file-tab": file.path },
                    className: format ? "mouse:pr-0" : undefined,
                    title: homeifyPath(file.path),
                    onClick: () => onSelect(file.path),
                  }}
                  close={{ "aria-label": `Close ${name}`, onClick: () => onCloseFile(file.path) }}
                />
              );
            })}
          </div>
          {edges.left && <div className="pointer-events-none absolute inset-y-px left-0 w-5 bg-linear-to-r from-panel" />}
          {edges.right && <div className="pointer-events-none absolute inset-y-px right-0 w-5 bg-linear-to-l from-panel" />}
          {overflow && <div ref={thumb} className="pointer-events-none absolute bottom-0 h-0.5 bg-dialog-hint/40" />}
        </div>
        {tabArrow(false)}
        {files.length > 1 && overflow && (
          <DropdownMenu label="List open files" align="end"
            className="narrow-glyph text-dialog-hint"
            icon={<ChevronIcon open className="size-(--vis-icon-action)" />}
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
        {shown && <OpenInMenu key={shown.path} compact client={client} sid={sid} path={shown.path} line={shown.line} onFailure={read.setFailure} />}
        {files.length > 1 && <span data-close-rule aria-hidden="true" className="h-3 w-px shrink-0 bg-dialog-hint/40" />}
        {files.length > 1 && (
          <CloseButton
            aria-label="Close files"
            size="sm"
            className="narrow-glyph self-center"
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
          <SessionFileView
            key={`${shown.path}:${shown.line ?? ""}`}
            client={client}
            sid={sid}
            file={shown}
            read={read}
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
        <div className="flex min-h-9 shrink-0 items-center gap-(--layout-md) border-t border-edge-strong edge-start edge-end pb-(--layout-safe-bottom) mouse:min-h-8">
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
