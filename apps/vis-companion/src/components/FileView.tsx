import { useCallback, useMemo } from 'react';

import type { GatewayClient } from '../lib/gateway';
import { mediaStreamSrc } from '../lib/media-stream';
import { CODE_DEFAULT_CLASS, highlightSegments, languageOfPath, type SyntaxSegment } from '../lib/syntax';
import { fileName, type SessionFileRead } from '../lib/session-file';
import type { FileMedia, FileWindow, TranscriptionSegment } from '../lib/types';
import { MediaRecording, mediaMeta, RecordingPlayer } from './Media';
import { Alert } from '@/components/ui/alert';
import { Spinner } from '@/components/ui/spinner';
import { Text } from '@/components/ui/text';

/** Split highlighted segments into one list for each line. */
function segmentLines(segments: SyntaxSegment[]): SyntaxSegment[][] {
  const lines: SyntaxSegment[][] = [[]];
  for (const segment of segments) {
    const parts = segment.text.split('\n');
    parts.forEach((text, at) => {
      if (at > 0) lines.push([]);
      if (text) lines[lines.length - 1].push({ text, className: segment.className });
    });
  }
  return lines;
}

/**
 * The lines of a text file with numbers and code colours. The line that the press
 * named is marked and scrolled into view.
 */
export function FileLines({ file, path, line }: { file: FileWindow; path: string; line?: number }) {
  const language = languageOfPath(path);
  const rows = useMemo(
    () => (language ? segmentLines(highlightSegments(file.lines.join('\n'), language)) : file.lines.map((text) => [{ text, className: CODE_DEFAULT_CLASS }])),
    [file.lines, language],
  );
  const width = String(file.first_line + file.lines.length - 1).length;
  // The window is built around the anchor, so the anchor is where the view opens.
  const standAt = useCallback((element: HTMLDivElement | null) => {
    element?.scrollIntoView?.({ block: 'center' });
  }, []);
  return (
    <code className="block min-w-0 text-code-foreground [tab-size:2]">
      {rows.map((segments, at) => {
        const number = file.first_line + at;
        const isAnchor = line !== undefined && number === file.line;
        return (
          <div
            key={number}
            ref={isAnchor ? standAt : undefined}
            data-line={number}
            data-anchor={isAnchor ? 'true' : undefined}
            className={`flex pr-3 ${isAnchor ? 'bg-accent/15' : ''}`}
          >
            <span
              aria-hidden="true"
              className={`mr-3 shrink-0 select-none border-r border-edge pr-2 pl-3 text-right tabular-nums ${isAnchor ? 'text-accent-ink' : 'text-code-duration'}`}
              style={{ width: `calc(${width}ch + 1.25rem + 1px)` }}
            >
              {number}
            </span>
            <span className="min-w-0 whitespace-pre-wrap [overflow-wrap:anywhere]">
              {segments.length === 0
                ? ' '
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
        );
      })}
    </code>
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
}: {
  client: GatewayClient;
  path: string;
  line?: number;
  read: SessionFileRead;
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
        <img src={picture} alt={name} className="max-h-[80vh] max-w-full object-contain" />
      </div>
    );
  if (file.kind === 'media')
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
  if (file.kind !== 'text')
    return (
      <Text as="p" variant="description" className="px-3 py-4 text-center">
        No preview for this file type. Open the file in the editor on the machine that ran the step.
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
      <FileLines file={file} path={path} line={line} />
      {file.is_truncated ? (
        <Text as="p" variant="description" className="px-3 py-2">
          Partial preview. Open the file in the editor to read the rest.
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
  const meta = mediaMeta({ filename: name, media_type: file.media_type, size: file.size_bytes });
  if (file.media_type.startsWith('video/'))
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
