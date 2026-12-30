import { fixedChipKeys } from '@/lib/chip-reference.fixture';
import { describe, expect, it } from "vitest";
import {
  detachLostReferences,
  insertImageReferences,
  referencedAttachments,
  restoreImageReferences,
} from "./composer-images";
import type { PendingAttachment } from "./attachments";

fixedChipKeys();

const image: PendingAttachment = {
  id: "image",
  filename: "image.png",
  media_type: "image/png",
  base64: "abc",
  previewUrl: "abc",
  size: 3,
};

describe("composer image references", () => {
  it("marks only images in a mixed batch and preserves the insertion surroundings", () => {
    const audio = { ...image, id: "audio", media_type: "audio/wav" };
    const result = insertImageReferences(
      "  leftRIGHT  ",
      6,
      [audio, image, { ...image, id: "second" }],
    );
    expect(result.text).toBe("  left [IMAGE:aaaaaaaaaaaa] [IMAGE:bbbbbbbbbbbb] RIGHT  ");
    expect(result.attachments.map((item) => item.reference)).toEqual([
      undefined,
      "[IMAGE:aaaaaaaaaaaa]",
      "[IMAGE:bbbbbbbbbbbb]",
    ]);
  });

  it.each(["()", "[]", "{}"])("adds no spaces inside %s", (pair) => {
    const result = insertImageReferences(`see ${pair}`, 5, [image]);
    expect(result.text).toBe(`see ${pair[0]}[IMAGE:aaaaaaaaaaaa]${pair[1]}`);
    expect(result.caret).toBe("see ([IMAGE:aaaaaaaaaaaa]".length);
  });

  it("keeps unowned literal tokens and unreferenced nonimage attachments independent", () => {
    const audio = { ...image, id: "audio", media_type: "audio/wav" };
    expect(
      referencedAttachments("[IMAGE:jjjjjjjjjjjj]", [
        { ...image, reference: "[IMAGE:aaaaaaaaaaaa]" },
        audio,
      ]),
    ).toEqual([audio]);
  });

  it("detaches only the lost owned tokens and keeps their bytes", () => {
    const audio = { ...image, id: "audio", media_type: "audio/wav" };
    const detached = detachLostReferences("[IMAGE:bbbbbbbbbbbb] [IMAGE:jjjjjjjjjjjj]", [
      { ...image, reference: "[IMAGE:aaaaaaaaaaaa]" },
      { ...image, id: "kept", reference: "[IMAGE:bbbbbbbbbbbb]" },
      audio,
    ]);
    expect(detached.map((item) => item.reference)).toEqual([
      undefined,
      "[IMAGE:bbbbbbbbbbbb]",
      undefined,
    ]);
    expect(detached.map((item) => item.base64)).toEqual(["abc", "abc", "abc"]);
  });

  it("keeps the array identical while every owned token survives", () => {
    const attachments = [
      { ...image, reference: "[IMAGE:aaaaaaaaaaaa]" },
      { ...image, id: "audio", media_type: "audio/wav" },
    ];
    expect(detachLostReferences("[IMAGE:aaaaaaaaaaaa]", attachments)).toBe(attachments);
    const detached = detachLostReferences("", attachments);
    expect(detachLostReferences("", detached)).toBe(detached);
  });

  it("does not allocate references or alter text for a rejected batch", () => {
    expect(insertImageReferences("  untouched  ", 2, [])).toEqual({
      text: "  untouched  ",
      caret: 2,
      attachments: [],
    });
  });

  it("rebases incoming collisions simultaneously without renumbering survivors", () => {
    const current = { ...image, id: "newer", reference: "[IMAGE:aaaaaaaaaaaa]" };
    const first = { ...image, reference: "[IMAGE:aaaaaaaaaaaa]" };
    const second = { ...image, id: "second", reference: "[IMAGE:bbbbbbbbbbbb]" };
    const restored = restoreImageReferences(
      "[IMAGE:aaaaaaaaaaaa] literal [IMAGE:bbbbbbbbbbbb]",
      [current],
      "[IMAGE:aaaaaaaaaaaa] [IMAGE:bbbbbbbbbbbb] [IMAGE:aaaaaaaaaaaa]",
      [first, second],
    );
    expect(restored.text).toBe("[IMAGE:cccccccccccc] [IMAGE:dddddddddddd] [IMAGE:cccccccccccc]");
    expect(restored.attachments).toEqual([
      current,
      { ...first, reference: "[IMAGE:cccccccccccc]" },
      { ...second, reference: "[IMAGE:dddddddddddd]" },
    ]);
  });

  it("reuses an already restored attachment and ignores deleted incoming tokens", () => {
    const current = { ...image, reference: "[IMAGE:eeeeeeeeeeee]" };
    const restored = restoreImageReferences(
      "[IMAGE:eeeeeeeeeeee]",
      [current],
      "[IMAGE:aaaaaaaaaaaa]",
      [
        { ...image, reference: "[IMAGE:aaaaaaaaaaaa]" },
        { ...image, id: "deleted", reference: "[IMAGE:bbbbbbbbbbbb]" },
      ],
    );
    expect(restored.text).toBe("[IMAGE:eeeeeeeeeeee]");
    expect(restored.attachments).toEqual([current]);
  });
});

it('keeps distinct image references without numbering the message or the draft', () => {
  const result = insertImageReferences('', 0, [image, { ...image, id: 'other' }]);
  expect(result.text).toMatch(/^\[IMAGE:[a-z]{12}\] \[IMAGE:[a-z]{12}\]$/);
  expect(result.attachments[0].reference).not.toBe(result.attachments[1].reference);
  expect(result).not.toHaveProperty('counter');
});
