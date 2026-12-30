import { chipKey, imageMarker } from "./chip-reference";
import type { PendingAttachment } from "./attachments";
import { withAttachmentReference } from "./attachment-identity";

/** Only owned tokens remove payloads. Unknown literal markers stay ordinary text. */
export function referencedAttachments(
  text: string,
  attachments: PendingAttachment[],
): PendingAttachment[] {
  return attachments.filter(
    (attachment) =>
      !attachment.reference || text.includes(attachment.reference),
  );
}

/** Text edits detach; only explicit gestures delete. A detached payload ships without a marker. */
export function detachLostReferences(
  text: string,
  attachments: PendingAttachment[],
): PendingAttachment[] {
  const next = attachments.map((attachment) =>
    attachment.reference && !text.includes(attachment.reference)
      ? withAttachmentReference(attachment)
      : attachment,
  );
  return next.some((item, index) => item !== attachments[index])
    ? next
    : attachments;
}

function freshReference(reserved: string) {
  let token: string;
  do token = `[IMAGE:${chipKey()}]`; while (reserved.includes(token));
  return token;
}

/** Never attach bytes to a literal marker someone wrote. */
export function insertImageReferences(
  text: string,
  caret: number,
  incoming: PendingAttachment[],
) {
  let reserved = text;
  const attachments = incoming.map((attachment) => {
    if (!attachment.media_type.startsWith("image/")) return attachment;
    const reference = freshReference(reserved);
    reserved += reference;
    return { ...attachment, reference };
  });
  const tokens = attachments
    .flatMap((attachment) =>
      attachment.reference ? [attachment.reference] : [],
    )
    .join(" ");
  if (!tokens) return { text, caret, attachments };
  const before = text.slice(0, caret);
  const after = text.slice(caret);
  const inserted = `${before && !/[\s([{]$/.test(before) ? " " : ""}${tokens}${after && !/^[\s)}\]]/.test(after) ? " " : ""}`;
  return {
    text: before + inserted + after,
    caret: caret + inserted.length + (after.startsWith(" ") ? 1 : 0),
    attachments,
  };
}

/** `text` without the markers `references`, each with one space beside it. */
export function withoutReferences(text: string, references: readonly string[]): string {
  return references.reduce(
    (rest, reference) => [`${reference} `, ` ${reference}`, reference].reduce((left, token) => left.replaceAll(token, ""), rest),
    text,
  );
}

/** Restore only incoming ownership; existing references and literal tokens stay intact. */
export function restoreImageReferences(
  currentText: string,
  current: PendingAttachment[],
  text: string,
  incoming: PendingAttachment[],
) {
  let reserved = currentText + text;
  const replacements = new Map<string, string>();
  const attachments = [...current];
  const currentById = new Map<string, PendingAttachment>();
  for (const attachment of current) {
    if (!currentById.has(attachment.id)) currentById.set(attachment.id, attachment);
  }
  for (const attachment of referencedAttachments(text, incoming)) {
    const existing = currentById.get(attachment.id);
    if (existing) {
      if (attachment.reference && existing.reference)
        replacements.set(attachment.reference, existing.reference);
      continue;
    }
    const reference = attachment.reference;
    if (reference && currentText.includes(reference)) {
      const next = freshReference(reserved);
      reserved += next;
      replacements.set(reference, next);
      attachments.push(withAttachmentReference(attachment, next));
    } else {
      attachments.push(attachment);
    }
  }
  return {
    text: text.replace(
      imageMarker,
      (token) => replacements.get(token) ?? token,
    ),
    attachments,
  };
}
