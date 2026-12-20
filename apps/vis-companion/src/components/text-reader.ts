/**
 * A WRITTEN artifact — a note, a comment, a log — read by the app itself.
 *
 * A PDF or an HTML page is untrusted markup and goes into a sandboxed frame
 * (`DocArtifact`); markdown is neither. Handed to an iframe, `# Heading` paints
 * as `# Heading`: the source of the artifact instead of the artifact, which is
 * exactly what "tapping the markdown does nothing useful" looked like on a
 * phone. So text is FETCHED and rendered — markdown through the transcript's own
 * `Markdown` (one renderer in the app, one set of type and colour decisions),
 * anything else verbatim in a monospaced block.
 *
 * There is no security cost to that: the bytes never become markup of the app's
 * own. `Markdown` disables raw HTML the same way it does for a model's answer,
 * and plain text is painted as text.
 */

/** A phone should never be asked to lay out a 40 MB log; read the head of it. */
export const TEXT_ARTIFACT_LIMIT = 256_000;

export function clampArtifactText(text: string): string {
  if (text.length <= TEXT_ARTIFACT_LIMIT) return text;
  return `${text.slice(0, TEXT_ARTIFACT_LIMIT)}\n\n… truncated`;
}

/** The artifact's own downloaded bytes, or an object URL for legacy readers. */
export async function readArtifactText(source: Blob | string, signal?: AbortSignal): Promise<string> {
  if (source instanceof Blob) return clampArtifactText(await source.text());
  const response = await fetch(source, { signal });
  if (!response.ok) throw new Error(`artifact text ${response.status}`);
  return clampArtifactText(await response.text());
}
