import type { ReactNode } from "react";

import { BrandLogo } from "./BrandLogo";
import { useOpenSession, useSessionLinkTitle } from "../lib/open-session";
import { sessionDeepLink } from "../lib/router";
import { linkedSessionId, messageLinkParts } from "../lib/message-links";
import { fileLocation } from "../lib/file-links";
import { homeifyPath } from "../lib/path";
import { forgeLabel, isGitHubUrl, longUrlLabel, repeatsUrl } from "../lib/web-links";
import { InlineButton } from "./ui/button";
import { FileTypeIcon, GitHubMark, WebLinkIcon } from "./icons";

/** The colour and underline of every link in running text. */
const LINK_LOOK =
  "font-medium text-link underline underline-offset-3 hover:text-link-hover";

/** The look of a link in running text. A URL breaks at any character. */
export const TEXT_LINK =
  "font-medium text-link underline underline-offset-3 hover:text-link-hover break-all";

/** A mark before the words of a link sits on their line and is as tall as their type. */
const LINK_MARK = "mr-[0.3em] inline-block size-[1em] align-[-0.125em]";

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
        className="inline-block whitespace-pre underline underline-offset-3"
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
export function fileUrlLink(
  path: string,
  label: ReactNode,
  openPath: OpenPath | null,
  key?: number,
  line?: number,
) {
  if (!openPath) return <span key={key}>{label}</span>;
  return (
    <InlineButton
      key={key}
      title={homeifyPath(path)}
      aria-label={typeof label === "string" ? label : undefined}
      // A file name moves to the next line whole. It breaks inside only when it is wider than a line.
      className={`${LINK_LOOK} hyphens-none [overflow-wrap:anywhere]`}
      onPointerDown={(event) => event.stopPropagation()}
      onPointerUp={(event) => event.stopPropagation()}
      onPress={() => line === undefined ? openPath(path) : openPath(path, line)}
    >
      {withMark(<FileTypeIcon path={path} className={LINK_MARK} />, label)}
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
      {withMark(<BrandLogo className={LINK_MARK} />, title || label)}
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
}: {
  href: string;
  label: ReactNode;
  title?: string;
  isShortened?: boolean;
}) {
  return webAnchor(href, label, title, isShortened);
}

/** The element of `WebLink`, a plain `a`, so `JustifiedProse` measures it as text. */
function webAnchor(
  href: string,
  label: ReactNode,
  title?: string,
  isShortened = true,
  key?: number,
) {
  const isGitHub = isGitHubUrl(href);
  // A long URL always gets a short label; the title keeps the whole URL.
  const repeats = typeof label === "string" && repeatsUrl(label, href);
  const short = repeats
    ? ((isShortened ? forgeLabel(href) : null) ?? longUrlLabel(href))
    : null;
  return (
    <a
      key={key}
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
        isGitHub ? (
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
 * plain `a` elements, so `JustifiedProse` still measures the line. A `file:///` URL opens
 * the file preview of the app instead (#449).
 */
export function linkedText(
  text: string,
  openPath: OpenPath | null,
): ReactNode[] {
  return messageLinkParts(text).map((part, index) => {
    if (typeof part === "string") return part;
    const sid = linkedSessionId(part.url);
    if (sid) return <SessionLink key={index} sid={sid} label={part.url} />;
    // A file URL is never a browser link, also when its encoding does not decode.
    if (/^file:/i.test(part.url)) {
      const location = fileLocation(part.url);
      return location
        ? fileUrlLink(location.path, part.url, openPath, index, location.line)
        : part.url;
    }
    return webAnchor(part.url, part.url, undefined, false, index);
  });
}
