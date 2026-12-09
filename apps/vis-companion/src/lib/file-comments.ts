import { languageOfPath } from "./syntax";

/** A comment of the reader on lines of an open file. */
export type FileComment = {
  id: string;
  path: string;
  /** The first and the last line, 1-based and inclusive. */
  start: number;
  end: number;
  body: string;
  /** The text of the lines when the comment was written. */
  quote: string[];
};

/** Lines that a prompt quotes for one comment. More become `…`. */
const QUOTE_LINES = 12;

let issued = 0;

/** A new comment with an id that is unique in this app. */
export function fileComment(comment: Omit<FileComment, "id">): FileComment {
  issued += 1;
  return {
    ...comment,
    id: `${comment.path}:${comment.start}-${comment.end}:${issued}`,
  };
}

/** The lines of a comment, such as `L4` or `L4-6`. */
export function commentLines(
  comment: Pick<FileComment, "start" | "end">,
): string {
  return comment.start === comment.end
    ? `L${comment.start}`
    : `L${comment.start}-${comment.end}`;
}

/**
 * One message with every comment: the file and lines, the quoted lines and the note.
 * Comments of one file stand together, in line order, files in the order of their first comment.
 */
export function fileCommentsPrompt(comments: readonly FileComment[]): string {
  if (comments.length === 0) return "";
  const paths = [...new Set(comments.map((comment) => comment.path))];
  const parts = paths.flatMap((path) =>
    comments
      .filter((comment) => comment.path === path)
      .sort((a, b) => a.start - b.start || a.end - b.end)
      .map((comment) => {
        const lines =
          comment.start === comment.end
            ? `${comment.start}`
            : `${comment.start}-${comment.end}`;
        const shown =
          comment.quote.length > QUOTE_LINES
            ? [...comment.quote.slice(0, QUOTE_LINES), "…"]
            : comment.quote;
        const fence = shown.some((line) => line.includes("```"))
          ? "````"
          : "```";
        const quote = shown.length
          ? `\n${fence}${languageOfPath(path)}\n${shown.join("\n")}\n${fence}`
          : "";
        return `${path}:${lines}${quote}\n${comment.body.trim()}`;
      }),
  );
  return [
    `Please address my comments on ${paths.length === 1 ? "this file" : "these files"}.`,
    ...parts,
  ].join("\n\n");
}
