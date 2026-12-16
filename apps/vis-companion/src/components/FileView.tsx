import {
  Fragment,
  useCallback,
  useMemo,
  useState,
  useEffect,
} from "react";

import type { GatewayClient } from "../lib/gateway";
import { mediaStreamSrc } from "../lib/media-stream";
import {
  CODE_DEFAULT_CLASS,
  highlightSegments,
  languageOfPath,
  type SyntaxSegment,
} from "../lib/syntax";
import { fileName, type SessionFileRead } from "../lib/session-file";
import type { FileMedia, FileWindow, TranscriptionSegment } from "../lib/types";
import { commentLines, type FileComment } from "../lib/file-comments";
import { Markdown } from "./ChatContent";
import { MediaRecording, mediaMeta, RecordingPlayer } from "./Media";
import { Button } from "@/components/ui/button";
import { Textarea } from "@/components/ui/textarea";
import { Alert } from "@/components/ui/alert";
import { Spinner } from "@/components/ui/spinner";
import { Text } from "@/components/ui/text";

/** Split highlighted segments into one list for each line. */
function segmentLines(segments: SyntaxSegment[]): SyntaxSegment[][] {
  const lines: SyntaxSegment[][] = [[]];
  for (const segment of segments) {
    const parts = segment.text.split("\n");
    parts.forEach((text, at) => {
      if (at > 0) lines.push([]);
      if (text)
        lines[lines.length - 1].push({ text, className: segment.className });
    });
  }
  return lines;
}

/** What the reader can do with the lines: mark some and comment on them. */
export type LineComments = {
  comments: readonly FileComment[];
  onAdd: (comment: Omit<FileComment, "id">) => void;
  onDrop: (id: string) => void;
};

/** A comment under the lines it is about. */
function CommentNote({
  comment,
  onDrop,
}: {
  comment: FileComment;
  onDrop: (id: string) => void;
}) {
  return (
    // The same block as a thread in Review.
    <div className="px-2 py-2">
      <section
        data-comment={comment.id}
        aria-label={`Comment on ${commentLines(comment)}`}
        className="comment-panel space-y-2"
      >
        <div className="min-w-0">
          <span className="block font-mono text-ui text-dialog-hint">
            {commentLines(comment)} · in the prompt
          </span>
          <p className="whitespace-pre-wrap font-mono text-body text-dialog-foreground [overflow-wrap:anywhere]">
            {comment.body}
          </p>
        </div>
        <Button
          variant="outline"
          size="sm"
          aria-label={`Remove the comment on ${commentLines(comment)}`}
          onClick={() => onDrop(comment.id)}
        >
          Remove
        </Button>
      </section>
    </div>
  );
}

/** The field for a new comment on the marked lines. */
function CommentForm({
  lines,
  onSave,
  onCancel,
}: {
  lines: string;
  onSave: (body: string) => void;
  onCancel: () => void;
}) {
  const [body, setBody] = useState("");
  const save = () => {
    if (body.trim()) onSave(body.trim());
  };
  return (
    <div className="comment-panel m-2 space-y-2">
      <Textarea
        autoFocus
        rows={3}
        aria-label={`Comment on ${lines}`}
        placeholder="Add a comment…"
        value={body}
        className="min-h-0 px-2.5 py-1 font-mono text-body"
        onChange={(event) => setBody(event.target.value)}
        onKeyDown={(event) => {
          if (event.key === "Escape") onCancel();
          if (event.key === "Enter" && (event.metaKey || event.ctrlKey)) {
            event.preventDefault();
            save();
          }
        }}
      />
      <div className="flex flex-wrap items-center gap-2">
        <span className="flex-1 font-mono text-chip text-dialog-hint">
          ⌘/Ctrl Enter to save
        </span>
        <Button variant="outline" onClick={onCancel}>
          Cancel
        </Button>
        <Button
          variant="default"
          disabled={!body.trim()}
          onClick={save}
        >
          Comment
        </Button>
      </div>
    </div>
  );
}

/**
 * The lines of a text file with numbers and code colours. The line that the press
 * named is marked and scrolled into view. With `notes`, a click anywhere marks
 * a line, dragging or Shift-clicking marks a range, and the reader writes a comment on it.
 */
export function FileLines({
  file,
  path,
  line,
  notes,
}: {
  file: FileWindow;
  path: string;
  line?: number;
  notes?: LineComments;
}) {
  const language = languageOfPath(path);
  const rows = useMemo(
    () =>
      language
        ? segmentLines(highlightSegments(file.lines.join("\n"), language))
        : file.lines.map((text) => [{ text, className: CODE_DEFAULT_CLASS }]),
    [file.lines, language],
  );
  const [marked, setMarked] = useState<{
    from: number;
    start: number;
    end: number;
  } | null>(null);
  const [drag, setDrag] = useState<{ from: number; to: number } | null>(null);
  const dragging = drag !== null;
  useEffect(() => {
    if (!dragging) return;
    function finish() {
      setDrag(null);
    }
    window.addEventListener("mouseup", finish);
    window.addEventListener("blur", finish);
    return () => {
      window.removeEventListener("mouseup", finish);
      window.removeEventListener("blur", finish);
    };
  }, [dragging]);
  const width = String(file.first_line + file.lines.length - 1).length;
  // The window is built around the anchor, so the anchor is where the view opens.
  const standAt = useCallback((element: HTMLDivElement | null) => {
    element?.scrollIntoView?.({ block: "center" });
  }, []);
  const mark = (number: number, isRange: boolean) =>
    setMarked((current) =>
      isRange && current
        ? {
            from: current.from,
            start: Math.min(current.from, number),
            end: Math.max(current.from, number),
          }
        : { from: number, start: number, end: number },
    );
  const numberClass =
    "mr-3 shrink-0 select-none border-r border-edge pr-2 pl-3 text-right tabular-nums";
  return (
    <code className="block min-w-0 text-code-foreground [tab-size:2]">
      {rows.map((segments, at) => {
        const number = file.first_line + at;
        const isAnchor = line !== undefined && number === file.line;
        const isMarked =
          marked !== null && number >= marked.start && number <= marked.end;
        const isCommented =
          notes?.comments.some(
            (comment) => number >= comment.start && number <= comment.end,
          ) ?? false;
        const numberColour =
          isMarked || isAnchor
            ? "text-accent-ink"
            : isCommented
              ? "text-white"
              : "text-code-duration";
        return (
          <Fragment key={number}>
            <div
              ref={isAnchor ? standAt : undefined}
              onMouseDown={(event) => {
                if (!notes || event.button !== 0 || event.altKey || event.ctrlKey || event.metaKey) return;
                if (event.shiftKey) event.preventDefault();
                setDrag({ from: event.shiftKey && marked ? marked.from : number, to: number });
              }}
              onMouseEnter={() => {
                if (!drag || drag.to === number) return;
                window.getSelection()?.removeAllRanges();
                setDrag({ from: drag.from, to: number });
                setMarked({ from: drag.from, start: Math.min(drag.from, number), end: Math.max(drag.from, number) });
              }}
              onClick={(event) => {
                if (!notes || event.altKey || event.ctrlKey || event.metaKey) return;
                if (event.detail && !window.getSelection()?.isCollapsed) return;
                mark(number, event.shiftKey);
              }}
              data-line={number}
              data-anchor={isAnchor ? "true" : undefined}
              data-marked={isMarked ? "true" : undefined}
              className={`group/line flex pr-3 ${notes ? "cursor-pointer hover:bg-accent/10" : ""} ${isMarked ? "bg-accent/25" : isAnchor ? "bg-accent/15" : isCommented ? "bg-accent/8" : ""}`}
            >
              {notes ? (
                <Button
                  variant="plain"
                  nativeClick
                  title="Comment on this line. Shift marks a range."
                  aria-label={`Mark line ${number}`}
                  aria-pressed={isMarked}
                  className={`${numberClass} ${numberColour} flex items-start justify-end hover:text-accent-ink focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-accent`}
                  style={{ width: `calc(${width}ch + 1.25rem + 1px)` }}
                >
                  {number}
                </Button>
              ) : (
                <span
                  aria-hidden="true"
                  className={`${numberClass} ${numberColour}`}
                  style={{ width: `calc(${width}ch + 1.25rem + 1px)` }}
                >
                  {number}
                </span>
              )}
              <span className="min-w-0 whitespace-pre-wrap [overflow-wrap:anywhere]">
                {segments.length === 0
                  ? " "
                  : segments.map((segment, index) =>
                      segment.className === CODE_DEFAULT_CLASS ? (
                        segment.text
                      ) : (
                        <span key={index} className={segment.className}>
                          {segment.text}
                        </span>
                      ),
                    )}
              </span>
            </div>
            {notes?.comments
              .filter((comment) => comment.end === number)
              .map((comment) => (
                <CommentNote
                  key={comment.id}
                  comment={comment}
                  onDrop={notes.onDrop}
                />
              ))}
            {notes && (!drag || drag.from === drag.to) && marked?.end === number && (
              <CommentForm
                key={`${marked.start}-${marked.end}`}
                lines={commentLines(marked)}
                onCancel={() => setMarked(null)}
                onSave={(body) => {
                  notes.onAdd({
                    path,
                    start: marked.start,
                    end: marked.end,
                    body,
                    quote: file.lines.slice(
                      marked.start - file.first_line,
                      marked.end - file.first_line + 1,
                    ),
                  });
                  setMarked(null);
                }}
              />
            )}
          </Fragment>
        );
      })}
    </code>
  );
}

// Some Chrome builds divide a sandboxed viewport by the emulated pixel ratio.
// Measure a separate empty frame so the file cannot choose its own scale.
function HtmlPreview({ name, source }: { name: string; source: string }) {
  const [scale, setScale] = useState(1);
  useEffect(() => {
    const ratio = window.devicePixelRatio;
    if (!(ratio > 1)) return;
    const probe = document.createElement("iframe");
    probe.setAttribute("aria-hidden", "true");
    probe.tabIndex = -1;
    probe.setAttribute("sandbox", "allow-scripts");
    probe.style.cssText = "position:fixed;top:0;left:0;opacity:0;pointer-events:none;width:300px;height:30px;border:0";
    probe.srcdoc = '<script>new ResizeObserver(()=>{if(innerWidth)parent.postMessage({previewWidth:innerWidth}, "*")}).observe(document.documentElement)</script>';
    const measure = (event: MessageEvent) => {
      if (!probe.contentWindow || event.source !== probe.contentWindow) return;
      if (Math.abs(event.data?.previewWidth - 300 / ratio) < 1) setScale(ratio);
      probe.remove();
    };
    window.addEventListener("message", measure);
    document.body.append(probe);
    return () => {
      window.removeEventListener("message", measure);
      probe.remove();
    };
  }, []);
  const size = `${100 * scale}%`;
  const crop = `${100 - 100 / scale}%`;
  return (
    <iframe
      title={name}
      className="block size-full border-0 bg-white"
      data-scaled-preview={scale !== 1 || undefined}
      style={scale === 1 ? undefined : { width: size, height: size, clipPath: `inset(0 ${crop} ${crop} 0)` }}
      sandbox="allow-scripts"
      referrerPolicy="no-referrer"
      srcDoc={source}
    />
  );
}

/**
 * What a read of a session file shows: the text with code colours, a picture, a
 * player, or a sentence that says why there is nothing to show.
 */
export function FileBody({
  client,
  path,
  line,
  read,
  notes,
  preview,
}: {
  client: GatewayClient;
  preview: "Markdown" | "HTML" | null;
  path: string;
  line?: number;
  read: SessionFileRead;
  notes?: LineComments;
}) {
  const { file, picture, failure, mediaFailed } = read;
  const name = fileName(path);
  if (failure)
    return (
      <div className="p-3">
        <Alert variant="destructive">{failure}</Alert>
      </div>
    );
  if (file === null)
    return (
      <p className="flex items-center gap-2 p-3 text-dialog-hint">
        <Spinner /> Reading {name}…
      </p>
    );
  if (picture)
    return (
      <div className="grid place-items-center p-3">
        <img
          src={picture}
          alt={name}
          className="max-h-[80vh] max-w-full object-contain"
        />
      </div>
    );
  if (file.kind === "media")
    return (
      <div className="p-3 font-sans">
        <MediaPreview
          key={file.content_url}
          file={file}
          name={name}
          src={mediaStreamSrc(client.gatewayUrl(file.content_url))}
          onError={() => mediaFailed(file)}
        />
      </div>
    );
  // A binary file, or a kind that a newer gateway sends and this Companion does not
  // know. The answer has come, so the view must not keep reading.
  if (file.kind !== "text")
    return (
      <Text as="p" variant="description" className="px-3 py-4 text-center">
        No preview for this file type. Open the file in the editor on the
        machine that ran the step.
      </Text>
    );
  if (file.lines.length === 0)
    return (
      <Text as="p" variant="description" className="px-3 py-4 text-center">
        Empty file.
      </Text>
    );
  return (
    <>
      <div hidden={!!preview}>
        <FileLines file={file} path={path} line={line} notes={notes} />
      </div>
      {preview === "HTML" && (
        <HtmlPreview name={name} source={file.lines.join("\n")} />
      )}
      {preview === "Markdown" && (
        <article className="w-full max-w-none px-4 py-6 [font-family:system-ui,sans-serif] text-base leading-relaxed text-foreground
          [&_h1]:mb-5 [&_h1]:border-0 [&_h1]:text-2xl [&_h2]:mt-8 [&_h2]:pb-2 [&_h2]:text-xl [&_h3]:mt-6 [&_h3]:text-lg
          [&_p]:my-4 [&_p]:text-left [&_p]:hyphens-none [&_li]:my-1 [&_pre]:font-mono [&_code]:font-mono
          [&_code.bg-result-path]:rounded-sm [&_code.bg-result-path]:bg-hover [&_code.bg-result-path]:px-1 [&_code.bg-result-path]:text-[0.875em] [&_code.bg-result-path]:text-fg">
          <Markdown>{file.lines.join("\n")}</Markdown>
        </article>
      )}
      {file.is_truncated ? (
        <Text as="p" variant="description" className="px-3 py-2">
          Partial preview of a long file. Open it on its machine to read the rest.
        </Text>
      ) : null}
    </>
  );
}

/**
 * A recording in the player of the app, or a video in the player of the platform. The
 * element loads `src` by itself, so it streams the file with range requests and can seek
 * without the whole file. A long recording never becomes one Blob in memory (#449). An
 * attachment that the session database does not keep plays here too (#450).
 */
export function MediaPreview({
  file,
  name,
  src,
  onError,
  transcription,
  transcriptionSegments,
  transcriptionStatus,
}: {
  file: FileMedia;
  name: string;
  src: string;
  onError: () => void;
  /** The words of a recording, when the gateway read them; see `MediaRecording`. */
  transcription?: string;
  transcriptionSegments?: TranscriptionSegment[];
  transcriptionStatus?: string;
}) {
  const meta = mediaMeta({
    filename: name,
    media_type: file.media_type,
    size: file.size_bytes,
  });
  if (file.media_type.startsWith("video/"))
    return (
      <figure className="min-w-0">
        <video
          src={src}
          controls
          playsInline
          preload="metadata"
          aria-label={name}
          className="max-h-[70vh] w-full bg-code"
          onError={onError}
        />
        <figcaption className="mt-1 font-mono text-chip uppercase tracking-wider text-footer-muted">
          {meta}
        </figcaption>
      </figure>
    );
  return (
    <MediaRecording
      name={name}
      meta={meta}
      transcription={transcription}
      transcriptionSegments={transcriptionSegments}
      transcriptionStatus={transcriptionStatus}
    >
      <RecordingPlayer src={src} onError={onError} />
    </MediaRecording>
  );
}
