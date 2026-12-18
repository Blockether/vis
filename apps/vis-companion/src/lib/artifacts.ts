/**
 * WHAT A SESSION PRODUCED, as one list.
 *
 * The gateway never ships bytes with a transcript: every figure, clip, PDF and
 * recorded file arrives as an `IterationAttachment` descriptor nested three deep
 * (turn → iteration → attachments). Painted where it was made, that is exactly
 * right; asked "show me that chart again", it is a scroll hunt through forty
 * turns.
 *
 * This module is the flattening, and it is the ONE place the app decides what
 * KIND of thing an attachment is. The classification used to live twice — the
 * transcript's private `attachmentIs*` helpers in `ChatContent`, the document
 * predicates in `DocArtifact` — so a new document media type had to be taught to
 * two components that disagree in the meantime.
 *
 * Nothing here touches React or the DOM: it is descriptors in, descriptors out,
 * which is why the whole vocabulary is testable without rendering a session.
 */

import schema from '../../../../contract/schema/diff.json';
import { candidateMediaType, isVideoMediaType } from './attachments';
import { fileTypeOf } from './file-types';
import { APP_ATTACHMENT_MEDIA } from './live-view';
import { MCP_APP_MEDIA } from './mcp-app';
import type {
  IterationAttachment,
  SessionArtifactRow,
  TranscriptionSegment,
  TranscriptTurn,
} from './types';

/** Media types that ride the transcript as a document, never as model input. */
const FRAME_MEDIA = new Set(['application/pdf', 'text/html', 'application/xhtml+xml']);

const TABLE_MEDIA = new Set(['text/csv', 'text/tab-separated-values']);

// Subtitles are read as a timed transcript, not as plain text.
const SUBTITLE_MEDIA = new Set(['text/vtt', 'application/x-subrip', 'text/srt', 'application/x-srt']);
const SUBTITLE_EXTENSIONS = new Set(['vtt', 'srt']);

// Markdown and plain text are documents the app READS ITSELF. An iframe would
// paint a `.md` artifact as its own source — hashes, pipes and all — so these
// media types are routed to `TextArtifact` instead of to a sandboxed frame.
const TEXT_MEDIA = new Set([
  'text/markdown',
  'text/x-markdown',
  'text/plain',
  'text/x-web-markdown',
]);

// The MIME is the gateway's guess and it is often `application/octet-stream`:
// what the human NAMED the file is the better evidence of what it is.
const MARKDOWN_EXTENSIONS = new Set(['md', 'markdown', 'mdown', 'mkd']);
const TEXT_EXTENSIONS = new Set([...MARKDOWN_EXTENSIONS, 'txt', 'text', 'log']);

export const XLSX_MEDIA = 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet';

function baseMedia(mime: string | undefined): string {
  return (mime ?? '').split(';')[0].trim().toLowerCase();
}

function extensionOf(filename: string | undefined): string {
  const name = (filename ?? '').trim().toLowerCase();
  const dot = name.lastIndexOf('.');
  return dot > 0 ? name.slice(dot + 1) : '';
}

/** Workbooks leave the app as files, never as an iframe or a text table. */
export function isXlsxMedia(mime: string | undefined, filename?: string): boolean {
  return baseMedia(mime) === XLSX_MEDIA || extensionOf(filename) === 'xlsx';
}

const ZIP_MEDIA = new Set(['application/zip', 'application/x-zip-compressed', 'application/x-zip']);
const ARCHIVE_MEDIA = new Set([
  ...ZIP_MEDIA,
  'application/gzip',
  'application/x-gzip',
  'application/x-tar',
  'application/x-7z-compressed',
  'application/vnd.rar',
  'application/x-rar-compressed',
]);
const ARCHIVE_EXTENSIONS = new Set(['zip', 'gz', 'tgz', 'tar', '7z', 'rar']);
// Office documents and JAR or APK packages are ZIP containers with their own readers.
const ZIP_CONTAINER_EXTENSIONS = new Set(['xlsx', 'docx', 'pptx', 'odt', 'ods', 'odp', 'epub', 'jar', 'apk']);

/** A ZIP archive: the app lists and opens its entries itself. */
export function isZipMedia(mime: string | undefined, filename?: string): boolean {
  const extension = extensionOf(filename);
  if (extension === 'zip') return true;
  if (ZIP_CONTAINER_EXTENSIONS.has(extension)) return false;
  return ZIP_MEDIA.has(baseMedia(mime));
}

/** Any archive: it leaves the app as a file that the file manager shows. */
export function isArchiveMedia(mime: string | undefined, filename?: string): boolean {
  const extension = extensionOf(filename);
  if (ARCHIVE_EXTENSIONS.has(extension)) return true;
  if (ZIP_CONTAINER_EXTENSIONS.has(extension)) return false;
  return ARCHIVE_MEDIA.has(baseMedia(mime));
}

/** Markdown: rendered as prose, not shown as source. */
export function isMarkdownMedia(mime: string | undefined, filename?: string): boolean {
  const media = baseMedia(mime);
  if (media === 'text/markdown' || media === 'text/x-markdown') return true;
  if (media && media !== 'text/plain' && media !== 'application/octet-stream') return false;
  return MARKDOWN_EXTENSIONS.has(extensionOf(filename));
}

/** Tabular text the app renders as a sortable data grid. */
export function isTableMedia(mime: string | undefined, filename?: string): boolean {
  const media = baseMedia(mime);
  if (TABLE_MEDIA.has(media)) return true;
  if (media && media !== 'application/octet-stream' && media !== 'text/plain') return false;
  return new Set(['csv', 'tsv']).has(extensionOf(filename));
}

/** Subtitles (WebVTT or SRT): the app shows them as a timed transcript. */
export function isSubtitleMedia(mime: string | undefined, filename?: string): boolean {
  const media = baseMedia(mime);
  if (SUBTITLE_MEDIA.has(media)) return true;
  if (media && media !== 'application/octet-stream' && media !== 'text/plain') return false;
  return SUBTITLE_EXTENSIONS.has(extensionOf(filename));
}

// Words that say only "some bytes" or "some text": the file's name decides then.
const VAGUE_MEDIA = new Set(['', 'application/octet-stream', 'binary/octet-stream', 'text/plain']);

/**
 * Source code: a name whose extension `contract/schema/media.json` gives a Prism
 * language. Markdown, a page, a table and subtitles keep their own readers.
 */
export function isCodeMedia(mime: string | undefined, filename?: string): boolean {
  const type = fileTypeOf(filename);
  if (!type?.language || type.language === 'markdown') return false;
  if (FRAME_MEDIA.has(type.media) || type.media.startsWith('image/')) return false;
  const media = baseMedia(mime);
  return VAGUE_MEDIA.has(media) || media === type.media || media.startsWith('text/');
}

/** Text the app renders itself — markdown as prose, anything else verbatim. */
export function isTextMedia(mime: string | undefined, filename?: string): boolean {
  if (isSubtitleMedia(mime, filename)) return false;
  if (TEXT_MEDIA.has(baseMedia(mime))) return true;
  if (isMarkdownMedia(mime, filename)) return true;
  const media = baseMedia(mime);
  if (media && media !== 'application/octet-stream') return false;
  return TEXT_EXTENSIONS.has(extensionOf(filename));
}

export function isDocMedia(mime: string | undefined, filename?: string): boolean {
  if (isXlsxMedia(mime, filename)) return false;
  return (
    isDiffMedia(mime) ||
    FRAME_MEDIA.has(baseMedia(mime)) ||
    isTableMedia(mime, filename) ||
    isSubtitleMedia(mime, filename) ||
    isCodeMedia(mime, filename) ||
    isTextMedia(mime, filename)
  );
}

export const DIFF_MEDIA = schema.$defs.attachment.contentMediaType;

export function isDiffMedia(mime: string | undefined): boolean {
  return baseMedia(mime) === DIFF_MEDIA;
}

export function isPdfMedia(mime: string | undefined): boolean {
  return baseMedia(mime) === 'application/pdf';
}

export function isVisualization(name: string | undefined, mime: string | undefined): boolean {
  return !!name?.endsWith('.visualize.html') && baseMedia(mime) === 'text/html';
}

/** A page that the app frames as markup: HTML or XHTML, not a PDF. */
export function isMarkupMedia(mime: string | undefined): boolean {
  const media = baseMedia(mime);
  return media === 'text/html' || media === 'application/xhtml+xml';
}

/** The chip beside the name: what KIND of document this is. */
export function docKindLabel(mime: string | undefined, filename?: string): string {
  if (isDiffMedia(mime)) return 'DIFF';
  if (isPdfMedia(mime)) return 'PDF';
  if (isTableMedia(mime, filename))
    return extensionOf(filename) === 'tsv' || baseMedia(mime) === 'text/tab-separated-values'
      ? 'TSV'
      : 'CSV';
  if (isSubtitleMedia(mime, filename))
    return extensionOf(filename) === 'srt' || /srt|subrip/.test(baseMedia(mime)) ? 'SRT' : 'VTT';
  if (isMarkdownMedia(mime, filename)) return 'MD';
  if (isCodeMedia(mime, filename)) return extensionOf(filename).toUpperCase().slice(0, 6);
  if (isTextMedia(mime, filename)) return 'TXT';
  if (isDocMedia(mime, filename)) return 'HTML';
  return 'DOC';
}

export function attachmentIsImage(attachment: IterationAttachment): boolean {
  const media = attachment.media_type ?? '';
  return media ? media.startsWith('image/') : attachment.kind === 'image';
}

export function attachmentIsVideo(attachment: IterationAttachment): boolean {
  // `attach` can store a clip as generic bytes. Use the same fallback as the picker.
  const name = attachment.filename?.trim() ?? '';
  return isVideoMediaType(candidateMediaType(extensionOf(name) ? name : '', attachment.media_type));
}

// A RECORDING is what the human asked to HEAR — a voice memo, a dictation, a clip
// of a call. It has no frame to paint, so nothing here tries to give it one.
export function attachmentIsAudio(attachment: IterationAttachment): boolean {
  const media = baseMedia(attachment.media_type);
  return media.startsWith('audio/') ||
    ((!media || media === 'application/octet-stream') && extensionOf(attachment.filename) === 'wav');
}
// A PDF, an HTML page or a written note is a DOCUMENT: `attach` clamps it to
// `audience: "user"`, so its bytes never reach the model and the app owes the
// human a reader for them instead of one more line in the recorded-files row.
export function attachmentIsDoc(attachment: IterationAttachment): boolean {
  if (attachmentIsApp(attachment) || attachmentIsMcpApp(attachment)) return false;
  if (isXlsxMedia(attachment.media_type, attachment.filename)) return false;
  return (
    isDocMedia(attachment.media_type, attachment.filename) ||
    attachment.kind === 'doc' ||
    attachment.kind === 'diff'
  );
}

/**
 * A file that `attach` kept on the gateway machine instead of in the session database,
 * because it was larger than the attachment limit (#450). Its bytes are only on disk, so
 * the app never downloads them whole into a Blob or the attachment cache: a recording or
 * a clip streams from the gateway with seek, and another file shows a card that opens
 * the file preview.
 */
export function attachmentIsReference(attachment: Partial<IterationAttachment>): boolean {
  return (
    attachment.storage === 'reference' && typeof attachment.path === 'string' && attachment.path !== ''
  );
}

/**
 * How a reference shows: `stream` plays in a media element that reads the file from the
 * gateway with Range requests, and `card` names the file and opens its preview on a press.
 */
export function referenceShape(attachment: IterationAttachment): 'stream' | 'card' {
  return attachmentIsAudio(attachment) || attachmentIsVideo(attachment) ? 'stream' : 'card';
}

/**
 * The settled record of a live view — a run that SHOWED its work, sealed under
 * the media type the engine files it with. It is not a file the app can only
 * name: the picture the run ended on is in it, and its log is still readable a
 * page at a time from the gateway.
 */
export const LIVE_ARTIFACT_MEDIA = 'application/vnd.vis.live+ndjson';

export function attachmentIsLive(attachment: Partial<IterationAttachment>): boolean {
  return baseMedia(attachment.media_type) === LIVE_ARTIFACT_MEDIA;
}

/**
 * Whether an attachment belongs in the artifact gallery at all.
 *
 * A settled run does not. The transcript already keeps it where it happened — the
 * row that says what ran and opens its record (`LiveRunRow`) — so the gallery
 * listing it again was one thing in two places, under the filename the engine
 * sealed it with rather than the name of the run. The rail carries what a turn
 * PRODUCED; what the turn DID stays in the transcript.
 */
export function attachmentIsArtifact(attachment: Partial<IterationAttachment>): boolean {
  return !attachmentIsLive(attachment) && !attachmentIsApp(attachment) && !attachmentIsMcpApp(attachment);
}

/** An app attachment: its row opens the live app, not a file (`APP_ATTACHMENT_MEDIA`). */
export function attachmentIsApp(attachment: Partial<IterationAttachment>): boolean {
  return baseMedia(attachment.media_type) === APP_ATTACHMENT_MEDIA;
}

/** An MCP App that a tool call opened: it renders in place (`MCP_APP_MEDIA`). */
export function attachmentIsMcpApp(attachment: Partial<IterationAttachment>): boolean {
  return baseMedia(attachment.media_type) === MCP_APP_MEDIA;
}

// A still, a clip and a recording belong to the SAME rail: each is something the
// user asked to SEE or HEAR, so each plays where it was made. Everything else is
// a recorded file.
export function attachmentIsPlayable(attachment: IterationAttachment): boolean {
  return (
    attachmentIsImage(attachment) || attachmentIsVideo(attachment) || attachmentIsAudio(attachment)
  );
}

export function attachmentBytes(bytes?: number): string {
  if (typeof bytes !== 'number' || !Number.isFinite(bytes) || bytes < 0) return '';
  if (bytes < 1024) return `${bytes}B`;
  if (bytes < 1024 * 1024) return `${(bytes / 1024).toFixed(1)}KB`;
  return `${(bytes / 1024 / 1024).toFixed(1)}MB`;
}

/**
 * The five things an artifact can BE, in the order of how much the app can do
 * with one: a picture it can zoom and draw on, a clip it can play, a recording it
 * can play but never show, a document it can read in a sandboxed frame, and a
 * file it can only name. A settled run is none of them — see
 * [[attachmentIsArtifact]] — because the transcript is where a run belongs.
 */
export type ArtifactKind = 'image' | 'video' | 'audio' | 'doc' | 'file';

export function artifactKind(attachment: IterationAttachment): ArtifactKind {
  if (isXlsxMedia(attachment.media_type, attachment.filename)) return 'file';
  if (attachmentIsImage(attachment)) return 'image';
  if (attachmentIsVideo(attachment)) return 'video';
  if (attachmentIsAudio(attachment)) return 'audio';
  if (attachmentIsDoc(attachment)) return 'doc';
  return 'file';
}

/**
 * `PNG`, `MP4`, `CSV` — one word for the format. The FILENAME is asked first
 * because it is what the human named the thing: an artifact written as
 * `coverage.json` is served as `application/json` and reads better as `JSON`
 * than as its subtype, and a generic `application/octet-stream` carries no word
 * at all.
 */
export function artifactMedia(attachment: Partial<IterationAttachment>): string {
  if (isXlsxMedia(attachment.media_type, attachment.filename)) return 'XLSX';
  const extension = (attachment.filename ?? '').split('.').pop() ?? '';
  if (extension && /^[a-z0-9]{1,5}$/i.test(extension)) return extension.toUpperCase();
  const subtype = (attachment.media_type ?? '').split(';')[0].split('/').pop()?.split('+').pop();
  return (subtype || 'FILE').toUpperCase();
}

/** One produced artifact, flattened out of the turn that made it. */
export interface SessionArtifact {
  /** Stable across re-renders: the iteration owns the index. */
  key: string;
  /** Stable wire id named by an assistant's `attachment://…` link. */
  attachmentId?: string;
  kind: ArtifactKind;
  name: string;
  media: string;
  mediaType: string;
  size?: number;
  sizeLabel: string;
  /** Which turn produced it, counted from the start of the session. */
  turn: number;
  iterationId: string;
  index: number;
  /** Which cut of this NAME it is, 1-based; 1 when the row carries no version. */
  version: number;
  /**
   * What a RECORDING says, when the gateway's speech engine could read it. Carried
   * on the row so the sheet can offer the words under the player without fetching a
   * single audio byte.
   */
  transcription?: string;
  /**
   * WHY there are no words, when there are none — the gateway's own
   * `transcription_status`. The sheet says "transcribing…" rather than showing a
   * player with nothing under it.
   */
  transcriptionStatus?: string;
  /**
   * The same words as TIMED LINES, when the engine could place them — what lets the
   * sheet's player light the line being spoken and seek to a line that is pressed.
   */
  transcriptionSegments?: TranscriptionSegment[];
  /**
   * Every cut of this artifact, NEWEST FIRST and including this one — present
   * only on a collapsed list (`collapseArtifactVersions`). The primary view is
   * always the head; the rest is the history behind it.
   */
  versions?: SessionArtifact[];
  /**
   * The path on the gateway machine of a file that the session database does not keep
   * (`attachmentIsReference`). The sheet streams or opens it there and never downloads it.
   */
  path?: string;
}

/**
 * Every artifact the held transcript knows about, NEWEST FIRST — the order the
 * question "what did it just make?" is asked in.
 *
 * `earlier` is `client.transcriptWindow(sid).offset`: the turns that exist on
 * the gateway before the window we hold. A turn has no ordinal of its own, so
 * the count only means "turn 6" when the pages before it are added back.
 */
function toArtifact(
  attachment: IterationAttachment,
  where: { turn: number; iterationId: string },
): SessionArtifact {
  const index = attachment.index ?? 0;
  return {
    key: `${where.iterationId}:${index}`,
    attachmentId: attachment.attachment_id,
    kind: artifactKind(attachment),
    name: attachment.filename || 'attachment',
    media: artifactMedia(attachment),
    mediaType: attachment.media_type ?? '',
    size: attachment.size,
    sizeLabel: attachmentBytes(attachment.size),
    turn: where.turn,
    iterationId: where.iterationId,
    index,
    version: attachment.version ?? 1,
    transcription: attachment.transcription,
    transcriptionStatus: attachment.transcription_status,
    transcriptionSegments: attachment.transcription_segments,
    path: attachmentIsReference(attachment) ? attachment.path : undefined,
  };
}

export function collectArtifacts(turns: TranscriptTurn[], earlier = 0): SessionArtifact[] {
  const list: SessionArtifact[] = [];
  turns.forEach((turn, position) => {
    const ordinal = earlier + position + 1;
    for (const iteration of turn.iterations ?? []) {
      const iterationId = iteration.id ?? '';
      for (const attachment of iteration.attachments ?? []) {
        if (!attachmentIsArtifact(attachment)) continue;
        list.push(toArtifact(attachment, { turn: ordinal, iterationId }));
      }
    }
  });
  return list.reverse();
}

/**
 * THE WHOLE SESSION'S ARTIFACTS, NOT ONLY THE PAGE ON SCREEN.
 *
 * `GET /v1/sessions/:sid/artifacts` answers every artifact the session ever
 * produced, oldest first, each row stamped with the `turn` that made it. The
 * transcript is fetched newest-page-first, so [[collectArtifacts]] alone can
 * only list what the reader already scrolled back to — the gallery of a long
 * session opened nearly empty and filled in as the reader paged upward.
 *
 * A row the transcript also holds is preferred anyway — that copy is already
 * folded with any revision saved on this screen — see [[mergeArtifacts]].
 */
export function artifactsFromIndex(rows: SessionArtifactRow[]): SessionArtifact[] {
  return rows
    .filter(attachmentIsArtifact)
    .map((row) =>
      toArtifact(row, {
        turn: row.turn ?? 0,
        iterationId: row.iteration_id ?? '',
      }),
    )
    .reverse();
}

/**
 * The session-wide index UNDER the turns we actually hold: an artifact the
 * transcript carries wins, because that copy is already folded with any
 * revision saved on this screen. Newest first, by the turn that produced it.
 */
export function mergeArtifacts(
  held: SessionArtifact[],
  indexed: SessionArtifact[],
): SessionArtifact[] {
  const seen = new Set(held.map((entry) => entry.key));
  const list = held.concat(indexed.filter((entry) => !seen.has(entry.key)));
  return list.sort((a, b) => b.turn - a.turn);
}

/**
 * ONE ROW PER ARTIFACT, NOT PER FILE WRITTEN.
 *
 * Work is continuous: a chart redrawn six times is one artifact with six cuts,
 * not six strangers that happen to share a name. The engine already says so —
 * re-attaching a filename bumps `version` — so the gallery collapses a flat
 * newest-first list into one entry per NAME, keeps the newest as the entry
 * itself, and hangs the whole thread off `versions` (newest first, the head
 * included) for the dropdown to open.
 *
 * Everything else about the entry stays the LATEST cut's: its size, its turn,
 * its bytes. An artifact with a single cut is unchanged apart from carrying a
 * one-element `versions`, so nothing downstream needs to ask which case it is.
 */
export function collapseArtifactVersions(list: SessionArtifact[]): SessionArtifact[] {
  const threads = new Map<string, SessionArtifact[]>();
  for (const entry of list) {
    const thread = threads.get(entry.name);
    if (thread) thread.push(entry);
    else threads.set(entry.name, [entry]);
  }
  return [...threads.values()].map((thread) => {
    const versions = [...thread].sort((a, b) => b.version - a.version);
    return { ...versions[0], versions };
  });
}

/** Resolve a prose attachment link, including a non-latest cut in a version thread. */
export function findArtifactByAttachmentId(
  list: SessionArtifact[],
  attachmentId: string,
): SessionArtifact | null {
  for (const artifact of list) {
    if (artifact.attachmentId === attachmentId) return artifact;
    for (const version of artifact.versions ?? []) {
      if (version.attachmentId === attachmentId) return version;
    }
  }
  return null;
}

/**
 * THE SAME THREADS, ON THE TRANSCRIPT'S OWN DESCRIPTORS.
 *
 * [[collapseArtifactVersions]] is the gallery's collapse, over the whole
 * session's [[SessionArtifact]] rows. A step's attachment rail holds raw
 * [[IterationAttachment]] descriptors and used to paint a row PER CUT, so a note
 * the human commented on and saved — the same filename, filed as the next
 * version of the same iteration — arrived as a SECOND row under the same name.
 *
 * One thread per NAME, newest cut first and the head included, threads in the
 * order their name first appears. The head is the row; the rest is the history
 * behind it.
 */
export function collapseAttachmentVersions(list: IterationAttachment[]): IterationAttachment[][] {
  const threads = new Map<string, IterationAttachment[]>();
  for (const entry of list) {
    const name = entry.filename || 'attachment';
    const thread = threads.get(name);
    if (thread) thread.push(entry);
    else threads.set(name, [entry]);
  }
  return [...threads.values()].map((thread) =>
    [...thread].sort((a, b) => (b.version ?? 1) - (a.version ?? 1)),
  );
}

/**
 * The kind filter. `All` lists every kind rather than skipping the check, so a
 * kind that is added to `ArtifactKind` and forgotten here disappears from the
 * sheet loudly instead of only from one chip.
 */
export const ARTIFACT_FILTERS: { label: string; kinds: ArtifactKind[] }[] = [
  { label: 'All', kinds: ['image', 'video', 'audio', 'doc', 'file'] },
  { label: 'Pictures', kinds: ['image', 'video'] },
  { label: 'Recordings', kinds: ['audio'] },
  { label: 'Documents', kinds: ['doc'] },
  { label: 'Files', kinds: ['file'] },
];

/** How much of it there is, added up. Empty when nothing declared a size. */
export function artifactTotalLabel(list: SessionArtifact[]): string {
  const known = list.filter((entry) => typeof entry.size === 'number');
  if (!known.length) return '';
  return attachmentBytes(known.reduce((sum, entry) => sum + (entry.size ?? 0), 0));
}

/**
 * HOW MUCH OF A GALLERY IS FETCHED AT ONCE — paging by NUMBER and by SIZE.
 *
 * Every tile that reaches the screen asks the gateway for its bytes, so an
 * iteration that produced forty figures, or a session sheet with two hundred
 * artifacts in it, is forty or two hundred downloads started in one tick — on
 * whatever connection the phone happens to have. Counting tiles alone is not
 * enough either: six 4K screenshots are not six thumbnails.
 *
 * So a page ends at whichever bound comes first, and "show more" buys exactly
 * one more page of both. The first item is ALWAYS shown, however big it is: a
 * budget that can hide the only artifact there is would be a broken screen
 * rather than a thrifty one.
 */
export interface AttachmentPageLimits {
  /** How many artifacts one page may paint. */
  items: number;
  /** How many of their bytes one page may pull. */
  bytes: number;
}

/** In the transcript, under the tool call that made them: full-width pictures. */
export const RAIL_PAGE: AttachmentPageLimits = {
  items: 6,
  bytes: 8 * 1024 * 1024,
};

/** In the artifacts sheet: a grid of thumbnails, so more of them fit a page. */
export const SHEET_PAGE: AttachmentPageLimits = {
  items: 12,
  bytes: 16 * 1024 * 1024,
};

export interface AttachmentPage<T> {
  /** What is painted — and therefore what is downloaded. */
  shown: T[];
  /** What is not, yet. */
  rest: T[];
  restBytes: number;
  /** `18 more · 24.1MB` — what the control that reveals them says, or ''. */
  restLabel: string;
}

/** One page of `items`, per [[AttachmentPageLimits]]; `pages` counts reveals. */
export function pageBySize<T>(
  items: T[],
  sizeOf: (item: T) => number | undefined,
  pages: number,
  limits: AttachmentPageLimits,
): AttachmentPage<T> {
  const reveals = Math.max(1, Math.floor(pages) || 1);
  const maxItems = Math.max(1, limits.items * reveals);
  const maxBytes = limits.bytes * reveals;
  const size = (item: T) => Math.max(0, sizeOf(item) ?? 0);
  let bytes = 0;
  let at = 0;
  while (at < items.length && at < maxItems) {
    const next = size(items[at]);
    if (at > 0 && bytes + next > maxBytes) break;
    bytes += next;
    at += 1;
  }
  const rest = items.slice(at);
  const restBytes = rest.reduce((sum, item) => sum + size(item), 0);
  const weight = restBytes > 0 ? attachmentBytes(restBytes) : '';
  return {
    shown: items.slice(0, at),
    rest,
    restBytes,
    restLabel: rest.length ? `${rest.length} more${weight ? ` · ${weight}` : ''}` : '',
  };
}
