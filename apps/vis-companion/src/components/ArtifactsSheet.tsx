/**
 * THE ARTIFACTS SHEET — the session's own output, indexed.
 *
 * A session's most valuable product is scattered down the transcript in whatever
 * tool call happened to make it, so "show me that chart again" is a scroll hunt
 * through forty turns. The session header's `⋯` answers that instead: one row that
 * COUNTS what this session produced, and one surface that opens each one in the
 * viewer that can already read it.
 *
 * Three rules the design has to keep, and each is falsifiable on screen:
 *
 *   * A session that produced NOTHING pays nothing. The header's menu offers the
 *     Artifacts row only once there is one — no dead control, no gallery that opens
 *     onto "No artifacts yet".
 *   * A photo grid is not the only shape. Documents and recorded files have no
 *     picture and do not pretend to: a doc wears a page with its kind, and a file
 *     wears its extension. Every tile opens because every original can now leave
 *     through the system share sheet, even when the app has no reader for it.
 *   * Provenance is data. `PNG · 214KB · turn 6` is what makes an artifact
 *     citable, and it is the same sentence a screen reader gets, because a
 *     thumbnail has no text in it.
 *
 * Layering: `sm:` decides how many columns there is ROOM for; only `mouse:`
 * shrinks a hit box, so an iPad keeps 44px targets at desktop width.
 */

import { useCallback, useContext, useEffect, useMemo, useRef, useState, type ReactNode } from 'react';
import { createPortal } from 'react-dom';
import {
  ARTIFACT_FILTERS,
  docKindLabel,
  isCodeMedia,
  isMarkdownMedia,
  isDiffMedia,
  isPdfMedia,
  isSubtitleMedia,
  isTableMedia,
  isTextMedia,
  isVisualization,
  isXlsxMedia,
  isZipMedia,
  pageBySize,
  SHEET_PAGE,
  type SessionArtifact,
} from '../lib/artifacts';
import { ArtifactLinkContext } from '../lib/artifact-links';
import type { GatewayClient } from '../lib/gateway';
import { spreadsheetOpenVerb } from '../lib/artifact-open';
import { useBackLayer } from '../lib/edge-back';
import { DataTable, parseCsv } from './DataTable';
import { DocFrame, PreviewScope } from './DocArtifact';
import { Visualization } from './Visualization';
import { ImageViewer } from './ImageViewer';
import { MarkdownArtifact } from './MarkdownArtifact';
import { CodeArtifact } from './CodeArtifact';
import { DiffArtifact } from './DiffArtifact';
import { ClipVideo, clockTime, MediaRecording, RecordingPlayer, useFileActions } from './Media';
import { PdfReader } from './PdfArtifact';
import { parseSubtitles } from '../lib/subtitles';
import { readArtifactText, TextFrame } from './TextArtifact';
import { AlertIcon, DotsIcon, MicIcon, PlayIcon } from './icons';
import { ZipArchive } from './ZipArchive';
import { ReferenceAttachment } from './ReferenceAttachment';
import { Button, LoadMore } from '@/components/ui/button';
import { DialogHeader } from '@/components/ui/dialog';
import { Item } from '@/components/ui/item';
import { overlayLayer } from '@/components/ui/layers';
import { Text } from '@/components/ui/text';
import { Toggle } from '@/components/ui/toggle';

// Use the full cell width so long artifact names truncate inside it.
const ARTIFACT_TILE_CLASS =
  'flex min-h-11 w-full min-w-0 flex-col border border-field-edge bg-panel text-left group/artifact transition-colors focus-visible:outline-2 focus-visible:outline-accent';

/**
 * Two documents produced by the same turn have to stay distinguishable at a
 * glance, and neither owns a colour of its own — so one is picked from the
 * machine palette by NAME. Stable across renders because it is a pure function
 * of the artifact, not a counter.
 */
const ARTIFACT_HUES = [
  'bg-machine-violet',
  'bg-machine-teal',
  'bg-machine-orange',
  'bg-machine-aqua',
  'bg-machine-indigo',
  'bg-machine-rose',
  'bg-machine-azure',
  'bg-machine-brass',
  'bg-machine-coral',
  'bg-machine-olive',
];

export function artifactHue(key: string): string {
  let hash = 0;
  for (let at = 0; at < key.length; at += 1) hash = (hash * 31 + key.charCodeAt(at)) >>> 0;
  return ARTIFACT_HUES[hash % ARTIFACT_HUES.length];
}

/**
 * `v3 · PNG · 214KB · turn 6` — the line that makes an artifact citable.
 *
 * The version LEADS, because on a collapsed tile the first question is which cut
 * of the artifact is on screen. A single-cut artifact says nothing: `v1` on
 * everything would be noise on a session that never re-attached anything.
 */
function Meta({ artifact }: { artifact: SessionArtifact }) {
  return (
    <span className="block truncate face-app type-document-badge text-dialog-hint">
      {[
        artifact.version > 1 ? `v${artifact.version}` : '',
        artifact.media,
        artifact.sizeLabel,
        `turn ${artifact.turn}`,
      ]
        .filter(Boolean)
        .join(' · ')}
    </span>
  );
}

/**
 * What a screen reader is told about a tile. A thumbnail is a picture with no
 * text in it, so the name, the kind, the size and the turn that produced it are
 * the only things that make the control announceable — and they are exactly the
 * provenance the sighted meta line already carries.
 */
export function describeArtifact(artifact: SessionArtifact): string {
  return [
    artifact.name,
    artifact.version > 1 ? `version ${artifact.version}` : '',
    artifact.media,
    artifact.sizeLabel,
    `produced in turn ${artifact.turn}`,
  ]
    .filter(Boolean)
    .join(', ');
}

/**
 * The bytes, on demand. Identical contract to the transcript's own tiles: the
 * client's object-URL cache is bounded and REVOKES what it evicts, so a URL is
 * only safe while the thing that painted it holds a retain — released on
 * unmount, which is what keeps the bound meaningful for everything off screen.
 */
function useArtifactSource(
  client: GatewayClient,
  sid: string,
  artifact: SessionArtifact,
  enabled: boolean,
) {
  const { iterationId, index } = artifact;
  type Source = { url: string; blob: Blob; iterationId: string; index: number };
  const request = useMemo(() => ({ client, sid, iterationId, index, enabled }), [client, sid, iterationId, index, enabled]);
  const [result, setResult] = useState<{ request: typeof request; source: Source | null } | null>(null);
  const source = result?.request === request ? result.source : null;
  const failed = result?.request === request && result.source === null;
  useEffect(() => {
    const { client, sid, iterationId, index, enabled } = request;
    if (!enabled || !iterationId || !sid) return;
    let alive = true;
    const release = client.retainAttachment(sid, iterationId, index);
    Promise.all([
      client.attachmentUrl(sid, iterationId, index),
      client.attachmentBlob(sid, iterationId, index),
    ])
      .then(([url, blob]) => {
        if (alive) setResult({ request, source: { url, blob, iterationId, index } });
      })
      .catch(() => {
        if (alive) setResult({ request, source: null });
      });
    return () => {
      alive = false;
      release();
    };
  }, [request]);
  return {
    url: source?.url ?? null,
    blob: source?.blob ?? null,
    failed,
    // The cut of the bytes: just after a switch, it can still be the cut before.
    shownIteration: source?.iterationId ?? '',
    shownIndex: source?.index ?? 0,
  };
}

/**
 * A DOCUMENT SHOWS ITSELF TOO — AS A DOCUMENT, NEVER AS ITS SOURCE.
 *
 * A note's tile used to be five grey bars — a drawing of a page, identical on every
 * document in the session, so the only thing telling two notes apart was the filename
 * under them. A written artifact is text the app already reads itself, so the tile
 * reads the head of it and paints the document's own first lines.
 *
 * MARKDOWN IS PAINTED, NOT QUOTED. `## Plan`, `- [ ] ship`, `**bold**` and
 * `[a note](https://example.com)` spend a third of a 96px box on punctuation nobody
 * reads at 9px, so the peek came out as a smudge of hashes, asterisks and URLs. The
 * head is PARSED into what each line IS — a heading, a point in a list, a quotation,
 * a line of code — and the tile inks that with the app's own weight and one bullet
 * column, exactly as the reader one tap away does. Plain text has no markup to spend,
 * so a `.log` stays verbatim in mono.
 *
 * Only a WRITTEN note and only a small one: a PDF has no cheap raster, and a 40 MB log
 * is not worth a download for a 96px box — both keep the plate. The bytes come through
 * the same retained object URL the picture tiles use, and the sheet's own paging is
 * what bounds how many are fetched at once.
 */
const PREVIEW_LIMIT = 512_000;
// The budget is ARITHMETIC, not taste: `text-chip` is a 14px rhythm and the box is
// 96px (`h-24`) less its own 12px of padding, so seven lines are 98px — six land whole
// and the seventh is the one the fade dissolves, which is what says "there is more of
// this". Eight lines overflowed by a line and a half, and the fade ate the fifth.
const PREVIEW_LINES = 7;

/** One line of a peek: WHAT it is, so the tile can paint it the way the reader does. */
export type PreviewLine = {
  kind: 'heading' | 'bullet' | 'quote' | 'code' | 'text';
  text: string;
  /** A list's own column: `•`, `1.`, or a task's state. */
  mark?: string;
};

/** The head of a file, verbatim, blank lines dropped. */
export function previewLines(text: string, limit = PREVIEW_LINES): string[] {
  const lines: string[] = [];
  for (const line of text.split('\n')) {
    const trimmed = line.trimEnd();
    if (trimmed.trim() === '') continue;
    lines.push(trimmed);
    if (lines.length === limit) break;
  }
  return lines;
}

/** Everything markdown spells with punctuation, spent: the WORDS are the peek. */
function inlineText(line: string): string {
  return line
    .replace(/!\[([^\]]*)\]\([^)]*\)/g, '$1')
    .replace(/\[([^\]]+)\]\([^)]*\)/g, '$1')
    .replace(/<[^>]*>/g, '')
    .replace(/`+/g, '')
    .replace(/\*\*|__|~~/g, '')
    .replace(/(^|[\s([])[*_]([^*_]+)[*_]/g, '$1$2')
    .replace(/\s+/g, ' ')
    .trim();
}

/**
 * The head of a markdown note, read as the lines it is made of.
 *
 * This is NOT a second renderer — `ChatContent`'s `Markdown` is the app's one, and it
 * gets the whole document one tap away. Nothing renders in 96px; what a peek needs is
 * the single question "what is this line", answered cheaply, so the paint can give a
 * title its weight and a list its column. Front matter, rules, fences and a table's
 * hairline are the file's plumbing and are dropped — a tile has three lines to make
 * two notes distinguishable, and none of them is `---`.
 */
export function previewBlocks(text: string, limit = PREVIEW_LINES): PreviewLine[] {
  const out: PreviewLine[] = [];
  const lines = text.split('\n');
  let front = lines[0]?.trim() === '---';
  let fenced = false;
  for (let at = front ? 1 : 0; at < lines.length && out.length < limit; at += 1) {
    const line = lines[at].trim();
    if (front) {
      if (line === '---' || line === '...') front = false;
      continue;
    }
    if (/^(```|~~~)/.test(line)) {
      fenced = !fenced;
      continue;
    }
    if (fenced) {
      if (line) out.push({ kind: 'code', text: line });
      continue;
    }
    if (!line) continue;
    if (/^([-*_=])\1{2,}$/.test(line)) continue;
    if (/^\|?[\s:|-]*\|[\s:|-]*$/.test(line) && line.includes('-')) continue;
    const heading = /^(#{1,6})\s+(.*)$/.exec(line);
    if (heading) {
      const words = inlineText(heading[2].replace(/\s+#+$/, ''));
      if (words) out.push({ kind: 'heading', text: words });
      continue;
    }
    const quote = /^>\s?(.*)$/.exec(line);
    if (quote) {
      const words = inlineText(quote[1]);
      if (words) out.push({ kind: 'quote', text: words });
      continue;
    }
    const bullet = /^([-*+]|\d+[.)])\s+(.*)$/.exec(line);
    if (bullet) {
      const task = /^\[([ xX])\]\s*(.*)$/.exec(bullet[2]);
      const words = inlineText(task ? task[2] : bullet[2]);
      let mark = '•';
      if (task) mark = task[1] === ' ' ? '○' : '✓';
      else if (/^\d/.test(bullet[1])) mark = bullet[1];
      if (words) out.push({ kind: 'bullet', text: words, mark });
      continue;
    }
    if (line.startsWith('|')) {
      const cells = line
        .split('|')
        .map((cell) => inlineText(cell))
        .filter(Boolean);
      if (cells.length) out.push({ kind: 'text', text: cells.join(' · ') });
      continue;
    }
    const words = inlineText(line);
    if (words) out.push({ kind: 'text', text: words });
  }
  return out;
}

/** The note's text, once its bytes are in hand. A failure simply peeks at nothing. */
function useArtifactPreview(source: Blob | null, enabled: boolean): string {
  const [text, setText] = useState('');
  useEffect(() => {
    if (!enabled || !source) return;
    let alive = true;
    readArtifactText(source)
      .then((next) => {
        if (alive) setText(next);
      })
      .catch(() => {
        if (alive) setText('');
      });
    return () => {
      alive = false;
    };
  }, [source, enabled]);
  return text;
}

/** How each kind of line is inked: the reader's own emphasis, at a ninth of the size. */
const PEEK_TONE: Record<PreviewLine['kind'], string> = {
  heading: 'emphasis-strong text-white',
  bullet: '',
  quote: 'border-l border-edge-strong pl-(--layout-xs)',
  code: 'face-app',
  text: '',
};

/**
 * THE HEAD OF A DOCUMENT, PAINTED AS A DOCUMENT.
 *
 * ONE RHYTHM: every line is `text-chip`'s 14px, so the count of them and the height of
 * the box are the same arithmetic and nothing is sliced through its letters.
 *
 * A list gets a COLUMN — the mark is its own cell and the words truncate beside it, so
 * three bullets read as three bullets instead of as ragged text with dashes in it. The
 * whole peek starts on the caption's leading edge (`px-2`), so the first letter of the
 * document sits exactly above the first letter of its name.
 *
 * The fade belongs to the BOX, not to this text: a gradient measured against the lines
 * reaches zero somewhere past the cut, so the bottom row is guillotined at whatever
 * opacity it happened to have (71% at 390px), and a note SHORTER than the box fades a
 * line that nothing was going to clip.
 */
function Peek({
  lines,
  plain,
  reserve,
}: {
  lines: PreviewLine[];
  plain: boolean;
  /** A control floats over the tile's top corner; the title stops before it. */
  reserve: boolean;
}) {
  return (
    <span
      aria-hidden="true"
      className={`block type-document-badge text-dialog-hint ${plain ? 'face-app' : ''}`}
    >
      {lines.map((line, at) => {
        // The `⋯` is 32px in the same corner the first line starts filling, and a
        // truncated title running UNDER a button reads as a rendering bug. Only the
        // line the control actually covers gives up the width.
        const clear = at === 0 && reserve ? 'pr-(--layout-row)' : '';
        return line.mark ? (
          <span key={at} className={`flex gap-(--layout-xs) ${clear}`}>
            <span className="shrink-0">{line.mark}</span>
            <span className="min-w-0 flex-1 truncate">{line.text}</span>
          </span>
        ) : (
          <span key={at} className={`block truncate ${PEEK_TONE[line.kind]} ${clear}`}>
            {line.text}
          </span>
        );
      })}
    </span>
  );
}

/**
 * The thumbnail. A picture shows ITSELF — this is the one place in the app where
 * a produced figure is browsable without its turn around it, so a generic icon
 * would defeat the whole surface. A clip opens on its first frame for the same
 * reason. A document and a file have no cheap raster, and each says what it is
 * instead of faking one.
 */
function thumbnailLines(artifact: SessionArtifact, head: string, subtitles: boolean): PreviewLine[] {
  // Markdown is parsed into what its lines ARE; anything else is text and stays
  // verbatim — the same split the reader makes on the same two files.
  const plain = !isMarkdownMedia(artifact.mediaType, artifact.name);
  // Subtitles peek as their cues, `0:05 Maya: Welcome…`, not as timing lines.
  return subtitles
    ? parseSubtitles(head)
        .slice(0, PREVIEW_LINES)
        .map((cue): PreviewLine => ({
          kind: 'code',
          text: `${clockTime(cue.start)} ${cue.speaker ? `${cue.speaker}: ` : ''}${cue.text}`,
        }))
    : plain
      ? previewLines(head).map((text): PreviewLine => ({ kind: 'code', text }))
      : previewBlocks(head);
}

function DocumentThumbnail({ artifact, head, table, box, hasHistory, subtitles }: {
  artifact: SessionArtifact;
  head: string;
  table: boolean;
  box: string;
  hasHistory: boolean;
  subtitles: boolean;
}) {
  const preview = thumbnailLines(artifact, head, subtitles);
  if (table && head) {
    const rows = parseCsv(head).slice(0, 5);
    const columns = Math.min(4, Math.max(0, ...rows.map((row) => row.length)));
    if (rows.length && columns) {
      return (
        <span
          aria-hidden="true"
          className={`block overflow-hidden bg-panel-2 px-(--layout-compact) py-(--layout-compact) face-app type-document-badge text-dialog-hint [mask-image:linear-gradient(to_bottom,black_85%,transparent)] ${box}`}
        >
          {rows.map((row, rowAt) => (
            <span
              key={rowAt}
              className={`flex min-w-0 border-b ${
                rowAt === 0 ? 'border-edge-strong emphasis-strong text-white' : 'border-edge'
              }`}
            >
              {Array.from({ length: columns }, (_, columnAt) => (
                <span
                  key={columnAt}
                  className="min-w-0 flex-1 truncate border-r border-edge px-(--layout-xs) py-(--layout-hairline) last:border-r-0"
                >
                  {row[columnAt] ?? ''}
                </span>
              ))}
            </span>
          ))}
        </span>
      );
    }
  }
  // The note itself, clipped by the box rather than summarised: a page continues
  // past the bottom of a thumbnail exactly as it does in the reader. It DISSOLVES
  // there rather than being guillotined — a row of letters sliced through the middle
  // reads as a broken box, while a fade reads as "there is more of this". The gradient
  // is measured against the BOX, so it reaches zero exactly ON the cut whatever the
  // note is: a page that overflows dissolves into the edge, and a four-line note fades
  // empty paper, which is no fade at all.
  //
  // A document that shows itself wears NO kind chip: the meta line under the tile
  // already says `MD · 1.9KB · turn 1`, and the chip was printed on top of the last
  // line the fade had left legible — a label over the thing it labels.
  if (preview.length) {
    return (
      <span
        className={`block overflow-hidden bg-panel-2 px-(--layout-sm) py-(--layout-compact) [mask-image:linear-gradient(to_bottom,black_80%,transparent)] ${box}`}
      >
        <Peek lines={preview} plain={!isMarkdownMedia(artifact.mediaType, artifact.name)} reserve={hasHistory} />
      </span>
    );
  }
  // Nothing to read yet, or nothing this app can read: the plate, hued by name. Its
  // ink starts on the caption's own leading edge, so a grid of tiles has ONE left
  // margin instead of one for pictures, one for plates and one for peeks.
  return (
    <span
      className={`relative flex flex-col justify-center gap-(--layout-xs) overflow-hidden bg-panel-2 px-(--layout-sm) ${box}`}
    >
      <span className={`h-1 w-2/3 ${artifactHue(artifact.key)}`} />
      <span className="h-0.5 w-full bg-dialog-hint/50" />
      <span className="h-0.5 w-full bg-dialog-hint/50" />
      <span className="h-0.5 w-4/5 bg-dialog-hint/50" />
      <span className="h-0.5 w-full bg-dialog-hint/50" />
      <span className="h-0.5 w-1/2 bg-dialog-hint/50" />
      <span className="absolute right-1 bottom-1 bg-ink/80 px-(--layout-xs) face-app type-document-badge text-white">
        {docKindLabel(artifact.mediaType, artifact.name)}
      </span>
    </span>
  );
}

function previewKinds(artifact: SessionArtifact) {
  const table = isTableMedia(artifact.mediaType, artifact.name);
  const subtitles = isSubtitleMedia(artifact.mediaType, artifact.name);
  const previewable =
    artifact.kind === 'doc' &&
    (table || subtitles || isTextMedia(artifact.mediaType, artifact.name)) &&
    typeof artifact.size === 'number' &&
    artifact.size <= PREVIEW_LIMIT;
  return { table, subtitles, previewable };
}

function ImageThumbnail({ box, url, failed }: { box: string; url: string | null; failed: boolean }) {
  return (
    <span className={`block overflow-hidden bg-code ${box}`}>
      {url && !failed ? (
        <img
          src={url}
          alt=""
          loading="lazy"
          decoding="async"
          className="h-full w-full object-cover"
        />
      ) : (
        <span
          aria-hidden="true"
          className={`grid h-full w-full place-items-center text-dialog-hint ${
            failed ? '' : 'animate-pulse motion-reduce:animate-none'
          }`}
        >
          {failed ? <AlertIcon className="size-5" /> : null}
        </span>
      )}
    </span>
  );
}

function Thumb({
  client,
  sid,
  artifact,
  hasHistory,
}: {
  client: GatewayClient;
  sid: string;
  artifact: SessionArtifact;
  hasHistory: boolean;
}) {
  const box = 'h-24 sm:h-28 shrink-0 border-b border-edge';
  const { table, subtitles, previewable } = previewKinds(artifact);
  // A file that the session database does not keep is never downloaded for a
  // thumbnail (#450): it wears the plate of its kind.
  const reference = Boolean(artifact.path);
  const { url, blob, failed } = useArtifactSource(
    client,
    sid,
    artifact,
    !reference && (artifact.kind === 'image' || artifact.kind === 'video' || previewable),
  );
  const head = useArtifactPreview(blob, previewable);

  if (artifact.kind === 'image' && !reference) return <ImageThumbnail {...{ box, url, failed }} />;

  if (artifact.kind === 'doc') {
    return <DocumentThumbnail {...{ artifact, head, table, box, hasHistory, subtitles }} />;
  }

  // A recording has no frame to show: the mark says what it IS, and the row's
  // own name says which one.
  if (artifact.kind === 'audio') {
    return (
      <span
        className={`grid place-items-center bg-code text-dialog-hint ${box}`}
        aria-hidden="true"
      >
        <MicIcon className="size-7" />
      </span>
    );
  }

  if (artifact.kind === 'video' && !reference) {
    // The frame is the clip's own first one (see `ClipVideo`), and the mark in
    // its corner says it plays. Until the bytes arrive, and when they never do,
    // the plate carries the mark alone.
    return (
      <span
        className={`relative grid place-items-center overflow-hidden bg-code text-dialog-hint ${box}`}
        aria-hidden="true"
      >
        {url && !failed ? (
          <>
            <ClipVideo
              src={url}
              muted
              className="pointer-events-none absolute inset-0 h-full w-full object-cover"
            />
            <span className="absolute right-1 bottom-1 grid place-items-center bg-dialog-title p-(--layout-hairline) text-dialog-title-foreground">
              <PlayIcon className="size-3" />
            </span>
          </>
        ) : (
          <PlayIcon className="size-7" />
        )}
      </span>
    );
  }

  // A recorded file has no reader and no cheap raster, but it is still a FILE:
  // it wears the same plate a document does, greyed, with its own format word in
  // the corner. A `≡` in a beige box stood for every kind at once and therefore
  // said nothing — the extension is the only part a human actually reads.
  return (
    <span
      className={`relative flex flex-col justify-center gap-(--layout-xs) overflow-hidden bg-code px-(--layout-sm) ${box}`}
    >
      <span className="h-0.5 w-full bg-dialog-hint/25" />
      <span className="h-0.5 w-4/5 bg-dialog-hint/25" />
      <span className="h-0.5 w-full bg-dialog-hint/25" />
      <span className="h-0.5 w-1/2 bg-dialog-hint/25" />
      <span className="absolute right-1 bottom-1 bg-dialog-title px-(--layout-xs) face-app type-document-badge text-dialog-title-foreground">
        {artifact.media || 'FILE'}
      </span>
    </span>
  );
}

/** Show the preview above the file name and provenance. */
function Tile({
  client,
  sid,
  artifact,
  onOpen,
  onVersions,
}: {
  client: GatewayClient;
  sid: string;
  artifact: SessionArtifact;
  onOpen: (artifact: SessionArtifact) => void;
  onVersions: (artifact: SessionArtifact) => void;
}) {
  const versions = artifact.versions ?? [];
  const body = (
    <>
      <Thumb client={client} sid={sid} artifact={artifact} hasHistory={versions.length > 1} />
      <span className="min-w-0 px-(--layout-sm) py-(--layout-compact)">
        <span className="block truncate face-app type-document-caption emphasis-strong text-white mouse:group-hover/artifact:text-accent-ink">
          {artifact.name}
        </span>
        <Meta artifact={artifact} />
      </span>
    </>
  );
  // Use two sibling buttons so the version action does not open the tile.
  // Position the wrapper so the version button stays relative for its touch target.
  const dots = versions.length > 1 && (
    <span className="absolute top-1 right-1 block">
      <Button
        aria-label={`Show ${versions.length} versions of ${artifact.name}`}
        variant="overlay"
        size="icon-roomy"
        aria-haspopup="menu"
        onClick={() => onVersions(artifact)}
      >
        <DotsIcon className="size-3" />
      </Button>
    </span>
  );
  return (
    <div className="relative min-w-0">
      <Button
        variant="plain"
        nativeClick
        className={ARTIFACT_TILE_CLASS}
        onClick={() => onOpen(artifact)}
        aria-label={`Open ${describeArtifact(artifact)}`}
      >
        {body}
      </Button>
      {dots}
    </div>
  );
}

/**
 * The kind filter: a count per chip (a chip with nothing behind it is drawn
 * disabled rather than hidden — a strip that changes shape per session is a strip
 * you have to re-read every time).
 *
 * IT NO LONGER CARRIES THE WAY OUT. This strip is paper, so the one ✕ standing on
 * it inherited paper — the only way out in the app that read as a white button,
 * while every other opened surface leaves by a light mark on the dialog band. The
 * sheet now wears that band like the artifact it opens does, and the ✕ goes back to
 * inheriting the ink of the band it stands on rather than bringing paper of its own.
 */
function FilterStrip({
  list,
  active,
  onPick,
}: {
  list: SessionArtifact[];
  active: string;
  onPick: (label: string) => void;
}) {
  return (
    <div className="flex min-h-9 shrink-0 items-stretch border-b border-edge-strong bg-panel px-(--layout-gutter) mouse:min-h-8">
      <div
        role="group"
        aria-label="Filter artifacts by kind"
        tabIndex={0}
        className="flex min-w-0 flex-1 items-center gap-(--layout-gap) overflow-x-auto py-(--layout-compact)"
      >
        {ARTIFACT_FILTERS.map((filter) => {
          const count = list.filter((entry) => filter.kinds.includes(entry.kind)).length;
          const on = filter.label === active;
          return (
            <Toggle
              key={filter.label}
              pressed={on}
              onClick={() => onPick(filter.label)}
              disabled={!count}
              aria-label={`${filter.label}, ${count} artifacts`}
            >
              <span aria-hidden="true">{filter.label}</span>
              <span aria-hidden="true" className={on ? 'text-accent-foreground/70' : ''}>
                {count}
              </span>
            </Toggle>
          );
        })}
      </div>
    </div>
  );
}

/**
 * The chrome a clip or a document is read inside. A picture brings its own.
 *
 * AN OPENED ARTIFACT IS THE WHOLE SCREEN. The overlay is the sheet's own box, so
 * the body under the header takes every remaining pixel and hands them to the
 * artifact: `fill` gives the child the box (it owns its own scrolling and its
 * own padding), while a list of rows keeps the padded scroller. A document that
 * sizes itself to `60vh` inside a padded scroller is a page floating in a
 * letterbox with the app's paper above and below it.
 *
 * The way out is the header band's own, and it NAMES the artifact (`Close chart.png`)
 * exactly as a document opened beside it does. That same mark used to be called
 * "Back to artifacts", so one sheet had two names for one gesture.
 */
function DetailOverlay({
  name,
  subtitle,
  actions,
  share,
  onClose,
  fill = false,
  children,
}: {
  name: string;
  /** What the band should REPORT about the artifact under its name. */
  subtitle?: ReactNode;
  /** The artifact's own verbs, as cells at the end of this band. */
  actions?: ReactNode;
  /** The retained original file offered to the platform share sheet. */
  share?: { blob: Blob; name: string; mediaType: string };
  onClose: () => void;
  /** The child fills the body and scrolls itself. */
  fill?: boolean;
  children: ReactNode;
}) {
  // The cells follow the host: Save… and Share on the desktop, one Share on a phone,
  // a download in a browser. Their outcome never takes a header line; see `useFileActions`.
  const file = useFileActions(
    share
      ? { name: share.name, mediaType: share.mediaType, load: async () => share.blob }
      : null,
  );
  return (
    <div
      role="dialog"
      aria-modal="true"
      aria-label={name}
      className="absolute inset-0 z-40 flex flex-col bg-ink"
    >
      <DialogHeader
        isUnderNotch
        isWindowTop
        isStacked
        isCloseLeading
        title={name}
        isTitleTruncated
        subtitle={subtitle}
        actions={
          file.cells || actions ? (
            <>
              {actions}
              {file.cells}
            </>
          ) : undefined
        }
        closeLabel={`Close ${name}`}
        onClose={onClose}
      />
      <div
        className={
          fill
            ? 'relative flex min-h-0 min-w-0 flex-1 flex-col'
            : 'relative min-h-0 flex-1 overflow-y-auto px-(--layout-gutter) py-(--layout-section)'
        }
      >
        {file.notice}
        {children}
      </div>
    </div>
  );
}

/** Read raw CSV/TSV bytes into the same table block used in the transcript. */
function TableDetail({ blob, artifact }: { blob: Blob; artifact: SessionArtifact }) {
  const [body, setBody] = useState<string | null>(null);
  useEffect(() => {
    let alive = true;
    blob.text()
      .then((csv) => {
        if (!alive) return;
        const grid = parseCsv(csv);
        const cols = grid.reduce((widest, row) => Math.max(widest, row.length), 0);
        const rows = Math.max(0, grid.length - 1);
        setBody(
          [
            `[Table: ${artifact.name} ${rows} rows × ${cols} cols, ${artifact.sizeLabel}]`,
            artifact.name,
            artifact.mediaType,
            `${cols}x${rows}`,
            artifact.sizeLabel,
            csv,
          ].join('\n'),
        );
      })
      .catch(() => {
        if (alive) setBody('');
      });
    return () => {
      alive = false;
    };
  }, [blob, artifact]);

  if (!body)
    return (
      <Text as="p" variant="description" className="px-(--layout-md) py-(--layout-lg) text-center">
        {body === null ? 'Loading…' : 'Cannot read this table.'}
      </Text>
    );
  return <DataTable body={body} compact fill />;
}

function mediaDetail({ artifact, url, blob, onClose }: {
  artifact: SessionArtifact;
  url: string;
  blob: Blob;
  onClose: () => void;
}) {
  const share = { blob, name: artifact.name, mediaType: artifact.mediaType };
  if (isXlsxMedia(artifact.mediaType, artifact.name)) {
    return (
      <DetailOverlay name={artifact.name} share={share} onClose={onClose}>
        <Text as="p" variant="description" className="py-(--layout-lg) text-center">
          {spreadsheetOpenVerb() === 'Download'
            ? 'Download the workbook. Open it in a spreadsheet app.'
            : 'Open the workbook in a spreadsheet app.'}
        </Text>
      </DetailOverlay>
    );
  }

  // A ZIP archive is read in the app: its file list, a preview of one entry, and each
  // entry's own bytes. The band keeps the whole archive as one file.
  if (isZipMedia(artifact.mediaType, artifact.name)) {
    return (
      <DetailOverlay name={artifact.name} share={share} onClose={onClose}>
        <ZipArchive blob={blob} name={artifact.name} />
      </DetailOverlay>
    );
  }
  // An arbitrary file may have no safe in-app reader, but its original bytes are
  // still useful. The detail states that honestly and gives the band one real verb.
  if (artifact.kind === 'file') {
    return (
      <DetailOverlay name={artifact.name} share={share} onClose={onClose}>
        <Text as="p" variant="meta">
          {artifact.media} · {artifact.sizeLabel || 'size unknown'}
        </Text>
      </DetailOverlay>
    );
  }

  if (artifact.kind === 'audio') {
    return (
      <DetailOverlay name={artifact.name} share={share} onClose={onClose}>
        <div className="p-(--layout-md)">
          {/* The same row the transcript paints, so the words a memo carries are one
              press away here too rather than only in the message it arrived on. */}
          <MediaRecording
            transcription={artifact.transcription}
            transcriptionSegments={artifact.transcriptionSegments}
            transcriptionStatus={artifact.transcriptionStatus}
          >
            <RecordingPlayer src={url} />
          </MediaRecording>
        </div>
      </DetailOverlay>
    );
  }

  if (artifact.kind === 'video') {
    return (
      <DetailOverlay name={artifact.name} share={share} onClose={onClose} fill>
        <ClipVideo
          src={url}
          controls
          className="min-h-0 flex-1 bg-code object-contain"
        />
      </DetailOverlay>
    );
  }

  if (isTableMedia(artifact.mediaType, artifact.name)) {
    return (
      <DetailOverlay name={artifact.name} share={share} onClose={onClose} fill>
        <TableDetail blob={blob} artifact={artifact} />
      </DetailOverlay>
    );
  }
  return null;
}

/**
 * One opened artifact. The bytes are fetched HERE rather than by the tile, so
 * closing the detail releases them again and a session full of PDFs never holds
 * more than the one being read.
 */
function ArtifactDetail({
  client,
  sid,
  artifact,
  onClose,
}: {
  client: GatewayClient;
  sid: string;
  artifact: SessionArtifact;
  onClose: () => void;
}) {
  const artifactLinks = useContext(ArtifactLinkContext);
  const openAttachment = artifactLinks
    ? (attachmentId: string) => {
        onClose();
        artifactLinks.open(attachmentId);
      }
    : undefined;
  const reference = artifact.path;
  const { url, blob, failed, shownIteration, shownIndex } = useArtifactSource(
    client,
    sid,
    artifact,
    !reference,
  );
  // An HTML page's note belongs to the cut whose bytes are on screen.
  const saveNote = useCallback(
    (text: string) => {
      client.setPageAgentNote(sid, shownIteration, shownIndex, text).catch((error: unknown) => {
        console.warn('page note: save failed', { sid, iterationId: shownIteration, index: shownIndex, error });
      });
    },
    [client, sid, shownIteration, shownIndex],
  );

  // A file that the session database does not keep streams or opens from the gateway
  // machine, as its row in the transcript does (#450). Its bytes are never one Blob.
  if (reference) {
    return (
      <DetailOverlay name={artifact.name} onClose={onClose}>
        <div className="p-(--layout-md)">
          <ReferenceAttachment
            client={client}
            sid={sid}
            attachment={{
              index: artifact.index,
              iteration_id: artifact.iterationId,
              attachment_id: artifact.attachmentId,
              filename: artifact.name,
              media_type: artifact.mediaType,
              size: artifact.size,
              storage: 'reference',
              path: reference,
              transcription: artifact.transcription,
              transcription_status: artifact.transcriptionStatus,
              transcription_segments: artifact.transcriptionSegments,
            }}
          />
        </div>
      </DetailOverlay>
    );
  }

  if (failed || !url || !blob) {
    return (
      <DetailOverlay name={artifact.name} onClose={onClose}>
        <Text as="p" variant="description" className="py-(--layout-lg) text-center">
          {failed ? 'Cannot load this artifact.' : 'Loading…'}
        </Text>
      </DetailOverlay>
    );
  }

  // A picture is handed straight to the viewer that already owns zoom, pan and
  // the share sheet — the whole point of indexing artifacts is that
  // reaching one costs nothing extra.
  if (artifact.kind === 'image') {
    return (
      <ImageViewer
        src={url}
        name={artifact.name}
        within="app"
        onClose={onClose}
      />
    );
  }

  const share = { blob, name: artifact.name, mediaType: artifact.mediaType };

  const media = mediaDetail({ artifact, url, blob, onClose });
  if (media) return media;

  if (isSubtitleMedia(artifact.mediaType, artifact.name)) {
    return (
      <DetailOverlay name={artifact.name} share={share} onClose={onClose} fill>
        <TextFrame url={url} mime={artifact.mediaType} name={artifact.name} fill />
      </DetailOverlay>
    );
  }

  if (isDiffMedia(artifact.mediaType)) {
    return (
      <DiffArtifact
        source={blob}
        chrome={({ actions, note, body }) => (
          <DetailOverlay
            name={artifact.name}
            subtitle={note}
            actions={actions}
            share={share}
            onClose={onClose}
            fill
          >
            {body}
          </DetailOverlay>
        )}
      />
    );
  }
  if (isCodeMedia(artifact.mediaType, artifact.name)) {
    return (
      <CodeArtifact
        source={blob}
        name={artifact.name}
        onClose={onClose}
        chrome={({ actions, note, body }) => (
          <DetailOverlay
            name={artifact.name}
            subtitle={note}
            actions={actions}
            share={share}
            onClose={onClose}
            fill
          >
            {body}
          </DetailOverlay>
        )}
      />
    );
  }
  if (isTextMedia(artifact.mediaType, artifact.name)) {
    return (
      <MarkdownArtifact
        source={blob}
        plain={!isMarkdownMedia(artifact.mediaType, artifact.name)}
        onOpenAttachment={openAttachment}
        chrome={({ actions, note, body }) => (
          <DetailOverlay
            name={artifact.name}
            subtitle={note}
            actions={actions}
            share={share}
            onClose={onClose}
            fill
          >
            {body}
          </DetailOverlay>
        )}
      />
    );
  }

  // PDFs are rendered by the app so each page fits this overlay; the band carries the
  // pager.
  if (isPdfMedia(artifact.mediaType)) {
    return (
      <PdfReader
        name={artifact.name}
        url={url}
        chrome={({ actions, note, body }) => (
          <DetailOverlay
            name={artifact.name}
            subtitle={note}
            actions={actions}
            share={share}
            onClose={onClose}
            fill
          >
            {body}
          </DetailOverlay>
        )}
      />
    );
  }
  return <PageDetail artifact={artifact} share={share} url={url} onClose={onClose}
    revision={shownIteration ? shownIteration + ':' + shownIndex : undefined} onAgentNote={saveNote} />;
}

function PageDetail({ artifact, share, url, revision, onAgentNote, onClose }: {
  artifact: SessionArtifact;
  share: { blob: Blob; name: string; mediaType: string };
  url: string;
  revision?: string;
  onAgentNote: (text: string) => void;
  onClose: () => void;
}) {
  if (revision && isVisualization(artifact.name, artifact.mediaType)) {
    return (
      <DetailOverlay name="Visualization" share={share} onClose={onClose} fill>
        <PreviewScope key={revision} revision={revision}>
          <Visualization name="Visualization" source={artifact.name} url={url} fill onClose={onClose} />
        </PreviewScope>
      </DetailOverlay>
    );
  }
  return (
    <DetailOverlay name={artifact.name} share={share} onClose={onClose} fill>
      <DocFrame
        url={url}
        mime={artifact.mediaType}
        name={artifact.name}
        onAgentNote={revision ? onAgentNote : undefined}
      />
    </DetailOverlay>
  );
}

/**
 * THE HISTORY BEHIND ONE NAME.
 *
 * The tile is always the LATEST cut, because that is the answer to "show me the
 * chart" ninety-nine times out of a hundred. This is the hundredth: the whole
 * thread, newest first, each row opening that exact cut in the same detail
 * overlay the tile opens. Nothing here re-downloads a thumbnail — a row is its
 * meta line, and the bytes are fetched only once a cut is actually opened.
 */
function ArtifactVersions({
  artifact,
  onOpen,
  onClose,
}: {
  artifact: SessionArtifact;
  onOpen: (artifact: SessionArtifact) => void;
  onClose: () => void;
}) {
  const versions = artifact.versions ?? [artifact];
  return (
    <DetailOverlay name={artifact.name} onClose={onClose}>
      <ul aria-label={`Versions of ${artifact.name}`} className="flex flex-col gap-(--layout-gap) px-(--layout-gutter) py-(--layout-section)">
        {versions.map((version, position) => (
          <li key={version.key}>
            <Item
              variant="outline"
              onClick={() => onOpen(version)}
              aria-label={`Open ${describeArtifact(version)}`}
              className="gap-(--layout-md)"
            >
              <span className="face-app type-document-caption emphasis-strong text-white">v{version.version}</span>
              <span className="min-w-0 flex-1">
                <Meta artifact={version} />
              </span>
              {position === 0 && (
                <span className="face-app type-document-badge text-accent-ink">latest</span>
              )}
            </Item>
          </li>
        ))}
      </ul>
    </DetailOverlay>
  );
}

/**
 * The surface itself, layered over the transcript it was produced by (the
 * session stays exactly where it was; this is a sheet, not a route). Escape
 * unwinds one layer at a time — an opened artifact first, then the sheet.
 */
export function ArtifactsSheet({
  client,
  sid,
  artifacts,
  initialArtifact = null,
  voiceControl,
  onClose,
}: {
  client: GatewayClient;
  sid: string;
  artifacts: SessionArtifact[];
  /** Artifact requested by an inline answer link; the grid remains underneath it. */
  initialArtifact?: SessionArtifact | null;
  /** Hands-free voice stays actionable while this surface covers the composer. */
  voiceControl?: ReactNode;
  onClose: () => void;
}) {
  const [filter, setFilter] = useState('All');
  const [opened, setOpened] = useState<SessionArtifact | null>(initialArtifact);
  const openedRequest = useRef(initialArtifact?.attachmentId ?? initialArtifact?.key ?? null);
  // The version list is its own surface, opened from the tile's dot and layered
  // UNDER the detail: opening a cut from it must return here, not to the grid.
  const [versionsOf, setVersionsOf] = useState<SessionArtifact | null>(null);
  // A thumbnail is a DOWNLOAD, so a session with two hundred artifacts in it is
  // two hundred requests the moment this sheet opens. One page at a time, by
  // count AND by weight, and a new filter starts its own first page.
  const [pages, setPages] = useState(1);
  const kinds = new Set(ARTIFACT_FILTERS.find((entry) => entry.label === filter)?.kinds);
  const shown = artifacts.filter((entry) => kinds.has(entry.kind));
  const page = pageBySize(shown, (entry) => entry.size, pages, SHEET_PAGE);

  useEffect(() => {
    const request = initialArtifact?.attachmentId ?? initialArtifact?.key ?? null;
    if (!initialArtifact || request === openedRequest.current) return;
    openedRequest.current = request;
    setOpened(initialArtifact);
  }, [initialArtifact]);

  // Innermost surface first: the opened cut, then the version list it was opened
  // from, then the sheet itself. A keyboard says that with Escape and a phone says it
  // with its own back button, so both walk the same ladder.
  const dismiss = useCallback(() => {
    if (opened) {
      setOpened(null);
      return;
    }
    if (versionsOf) {
      setVersionsOf(null);
      return;
    }
    onClose();
  }, [onClose, opened, versionsOf]);
  useBackLayer(dismiss);

  useEffect(() => {
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      event.stopPropagation();
      dismiss();
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [dismiss]);

  const { host, position } = overlayLayer();
  return createPortal(
    <div
      id="artifacts-surface"
      role="region"
      aria-label="Artifacts produced by the model"
      className={`${position} inset-0 z-30 flex flex-col bg-ink`}
    >
      {/* The sheet is an opened surface, so it opens the way every other one does:
          the app's dialog band, naming itself, with the one way back inheriting its ink. */}
      <DialogHeader
        title="Artifacts"
        isUnderNotch
        isWindowTop
        isCloseLeading
        closeLabel="Close artifacts"
        onClose={onClose}
      />
      <FilterStrip
        list={artifacts}
        active={filter}
        onPick={(label) => {
          setFilter(label);
          setPages(1);
        }}
      />
      {/* The sheet is the whole box, composer included, so the bottom safe area is
          this scroller's own: the last row of tiles must clear the home indicator. */}
      <div className="min-h-0 flex-1 overflow-y-auto px-(--layout-gutter) pt-(--layout-md) pb-(--layout-safe-bottom-md) sm:pt-(--layout-lg)">
        {shown.length ? (
          <>
            <div className="grid grid-cols-2 gap-(--layout-gap) sm:grid-cols-3 sm:gap-(--layout-md) mouse:grid-cols-5">
              {page.shown.map((artifact) => (
                <Tile
                  key={artifact.key}
                  client={client}
                  sid={sid}
                  artifact={artifact}
                  onOpen={setOpened}
                  onVersions={setVersionsOf}
                />
              ))}
            </div>
            {page.rest.length > 0 && (
              <LoadMore
                aria-label={`Load ${page.restLabel} of artifacts`}
                onClick={() => setPages((current) => current + 1)}
              >
                Load {page.restLabel}
              </LoadMore>
            )}
          </>
        ) : (
          <Text as="p" variant="description" className="py-(--layout-lg) text-center">
            No matching artifacts.
          </Text>
        )}
      </div>
      {versionsOf && (
        <ArtifactVersions
          artifact={versionsOf}
          onOpen={setOpened}
          onClose={() => setVersionsOf(null)}
        />
      )}
      {opened && (
        <ArtifactDetail
          client={client}
          sid={sid}
          artifact={opened}
          onClose={() => setOpened(null)}
        />
      )}
      {voiceControl && (
        <div className="absolute right-[max(0.75rem,env(safe-area-inset-right))] bottom-[max(0.75rem,env(safe-area-inset-bottom))] z-50">
          {voiceControl}
        </div>
      )}
    </div>,
    host,
  );
}
