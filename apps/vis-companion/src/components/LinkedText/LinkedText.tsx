import type { ReactNode } from "react";

import { usePageTitle } from "@/lib/page-titles";
import { BrandLogo } from "@/components/BrandLogo/BrandLogo";
import { useOpenSession, useSessionLinkTitle } from "@/lib/open-session";
import { sessionDeepLink } from "@/lib/router";
import { linkedSessionId, messageLinkParts } from "@/lib/message-links";
import { fileLocation } from "@/lib/file-links";
import { homeifyPath } from "@/lib/path";
import { forgeLabel, isGitHubUrl, longUrlLabel, repeatsUrl } from "@/lib/web-links";
import { InlineButton } from "@/components/Button/Button";
import { FileTypeIcon, GitHubMark, WebLinkIcon } from "@/components/Icons/Icons";

/** The colour of every link in running text. */
const LINK_LOOK = "emphasis-label text-link hover:text-link-hover";

/** The look of a link in running text. A URL breaks at any character. */
export const TEXT_LINK =
  "emphasis-label text-link hover:text-link-hover break-all hyphens-none";

// The mark centres on the capitals: they are 0.73em tall, so a 1em mark starts 0.135em under the baseline.
const LINK_MARK = "mr-(--layout-word) inline-block size-(--icon-text) align-[-0.135em]";

/**
 * A browser may break a line right after an inline-block mark. So the mark and the first
 * character of the label share a span that does not wrap, and the mark never ends a line alone.
 */
function withMark(mark: ReactNode, label: ReactNode): ReactNode {
  if (typeof label !== "string" || !label) return [mark, label];
  const first = Array.from(label)[0];
  // Justified prose stretches spaces, but not the ones inside an inline block.
  const at = label.lastIndexOf(" · ");
  const name =
    at > 0 ? label.slice(first.length, at) : label.slice(first.length);
  return [
    <span key="mark" className="whitespace-nowrap">
      {mark}
      {first}
    </span>,
    name,
    at > 0 && (
      <span
        key="line"
        className="inline-block whitespace-pre"
      >
        {label.slice(at)}
      </span>
    ),
  ];
}

export type OpenPath = (path: string, line?: number) => void;

/**
 * A `file:///` URL that the reader can press. It names a file on the gateway machine, so
 * the press shows that file in the preview of the app, not in a browser (#449). It is an
 * inline span, so `JustifiedProse` measures it as text. Without an opener it stays text.
 */
export function FileUrlLink({ path, label, openPath, line, title = homeifyPath(path), hasMark = true }: {
  path: string;
  label: ReactNode;
  openPath: OpenPath | null;
  line?: number;
  /** Null when the link has its own note. */
  title?: string | null;
  /** False for the rest of a link that starts on an earlier line. */
  hasMark?: boolean;
}) {
  if (!openPath) return <span>{label}</span>;
  return (
    <InlineButton
      title={title ?? undefined}
      aria-label={typeof label === "string" ? label : undefined}
      // A file name moves to the next line whole. It breaks inside only when it is wider than a line.
      className={`${LINK_LOOK} hyphens-none [overflow-wrap:anywhere]`}
      onPointerDown={(event) => event.stopPropagation()}
      onPointerUp={(event) => event.stopPropagation()}
      onPress={() => line === undefined ? openPath(path) : openPath(path, line)}
    >
      {hasMark ? withMark(<FileTypeIcon path={path} className={LINK_MARK} />, label) : label}
    </InlineButton>
  );
}

export function SessionLink({ sid, label }: { sid: string; label: string }) {
  const open = useOpenSession();
  const title = useSessionLinkTitle(sid);
  return (
    <a
      href={sessionDeepLink(sid)}
      title={title ? label : undefined}
      className={TEXT_LINK}
      onClick={(event) => {
        if (!open || event.metaKey || event.ctrlKey || event.shiftKey || event.altKey) return;
        event.preventDefault();
        open(sid);
      }}
    >
      {withMark(<BrandLogo icon className={LINK_MARK} />, title || label)}
    </a>
  );
}

/**
 * A link that opens outside the app. A link to GitHub carries the GitHub mark. In
 * markdown, a label that only repeats the URL becomes the short name, such as
 * `owner/repo#12`. Plain text keeps a short URL whole; a URL longer than `LONG_URL`
 * shows a short label everywhere (contract web-link-labels.json).
 */
export function WebLink({
  href,
  label,
  title,
  isShortened = true,
  hasMark = true,
}: {
  href: string;
  label: ReactNode;
  title?: string;
  isShortened?: boolean;
  /** False for the rest of a link that starts on an earlier line. */
  hasMark?: boolean;
}) {
  const pageTitle = usePageTitle(href);
  const isGitHub = isGitHubUrl(href);
  // A long URL always gets a short label; the title keeps the whole URL.
  const repeats = typeof label === "string" && repeatsUrl(label, href);
  const short = repeats
    ? (pageTitle ?? (isShortened ? forgeLabel(href) : null) ?? longUrlLabel(href))
    : null;
  return (
    <a
      href={href}
      title={title ?? (short ? href : undefined)}
      className={TEXT_LINK}
      aria-label={
        typeof (short ?? label) === "string"
          ? ((short ?? label) as string)
          : undefined
      }
      target="_blank"
      rel="noreferrer"
    >
      {withMark(
        !hasMark ? null : isGitHub ? (
          <GitHubMark className={LINK_MARK} />
        ) : (
          <WebLinkIcon className={LINK_MARK} />
        ),
        short ?? label,
      )}
    </a>
  );
}

/**
 * Plain text with each bare URL as a link that opens outside the app (#446). The parts are
 * rendered from the original URLs. A `file:///` URL opens
 * the file preview of the app instead (#449).
 */
export function LinkedText({ text, openPath }: { text: string; openPath: OpenPath | null }) {
  const occurrences = new Map<string, number>();
  const links = messageLinkParts(text).map((part) => {
    if (typeof part === "string") return part;
    const occurrence = occurrences.get(part.url) ?? 0;
    occurrences.set(part.url, occurrence + 1);
    const key = `${part.url}:${occurrence}`;
    const sid = linkedSessionId(part.url);
    if (sid) return <SessionLink key={key} sid={sid} label={part.url} />;
    // A file URL is never a browser link, also when its encoding does not decode.
    if (/^file:/i.test(part.url)) {
      const location = fileLocation(part.url);
      return location
        ? <FileUrlLink key={key} path={location.path} label={part.url} openPath={openPath} line={location.line} />
        : part.url;
    }
    return <WebLink key={key} href={part.url} label={part.url} isShortened={false} />;
  });
  return <>{links}</>;
}
