// @vitest-environment jsdom
import { fixedChipKeys } from '@/lib/chip-reference.fixture';
import { act, fireEvent, screen, waitFor, within } from "@testing-library/react";
import { beforeEach, expect, it, vi } from "vitest";
import * as attachments from "@/lib/attachments";
import {
  clearDraftMessage,
  draftMessageKey,
  peekDraftMessage,
} from "@/lib/draft-messages";
import { attachedTurn, renderSessionScreen, sessionFixture, subscriptionHub } from "./session-screen-harness";
import type { SseEvent } from "@/lib/types";
import { attached } from "@/lib/attach-test-fixture";
import { openQueue } from '@/test-queue';

fixedChipKeys();

const photo = (id = "image-reference") => ({
  id,
  filename: `${id}.png`,
  media_type: "image/png",
  base64: "data:image/png;base64,AAAA",
  previewUrl: "data:image/png;base64,AAAA",
  size: 3,
});
let count = 0;
beforeEach(() => {
  clearDraftMessage(draftMessageKey("http://gateway.example.com", "s1"));
  clearDraftMessage(
    draftMessageKey("http://gateway.example.com", "other-session"),
  );
  count = 0;
  vi.spyOn(attachments, "attachmentsFromFiles").mockImplementation(
    async () => ({
      attachments: [photo(`photo-${++count}`)],
      rejected: [],
    }),
  );
});
const editor = () =>
  screen.getByLabelText("Message Vis") as HTMLTextAreaElement;
async function pasteImage() {
  fireEvent.paste(editor(), {
    clipboardData: {
      files: [new File(["image"], "photo.png", { type: "image/png" })],
      items: [],
      getData: () => "",
    },
  });
  await waitFor(() =>
    expect(
      screen.getByRole("button", { name: `Remove photo-${count}.png` }),
    ).toBeInTheDocument(),
  );
}

it("keeps composer markers out of the session heading", async () => {
  renderSessionScreen({ session: sessionFixture({ title: "" }) });
  await pasteImage();
  await pasteImage();
  await pasteImage();
  const heading = document.querySelector("h1");
  expect(heading).toHaveTextContent("Untitled session");
  const value = "[IMAGE:aaaaaaaaaaaa] XD to nie wygląda dobrze";
  fireEvent.input(editor(), { target: { value } });
  expect(heading?.textContent).toBe("XD to nie wygląda dobrze");
  expect(editor().value).toBe(value);
});

it.each(["nie no", ", tekst", "https://example.org"])('spaces a paste after an image: %s', async (text) => {
  renderSessionScreen();
  const field = editor();
  field.focus();
  await pasteImage();
  fireEvent.paste(field, { clipboardData: { files: [], getData: () => text } });
  const suffix = text.startsWith(",") ? text : ` ${text.trimStart()}`;
  expect(field.value).toBe(`[IMAGE:aaaaaaaaaaaa]${suffix}${text.startsWith("https:") ? " " : ""}`);
});

it("separates a long paste from the image before it", async () => {
  renderSessionScreen();
  editor().focus();
  await pasteImage();
  fireEvent.paste(editor(), { clipboardData: { files: [], getData: () => "body".repeat(30) } });
  expect(editor().value).toMatch(/^\[IMAGE:aaaaaaaaaaaa\] \[Pasted:/);
});

// User report: select all, then paste a picture. The new chip must replace the old ones.
it("replaces a selection of chips with a pasted image", async () => {
  renderSessionScreen();
  editor().focus();
  await pasteImage();
  fireEvent.paste(editor(), { clipboardData: { files: [], getData: () => "body".repeat(30) } });
  editor().setSelectionRange(0, editor().value.length);
  await pasteImage();
  expect(editor().value).toBe("[IMAGE:cccccccccccc]");
  expect(screen.queryByRole("button", { name: "Remove photo-1.png" })).not.toBeInTheDocument();
});

it("replaces a selected image with a long paste and drops its payload", async () => {
  renderSessionScreen();
  editor().focus();
  await pasteImage();
  editor().setSelectionRange(0, editor().value.length);
  fireEvent.paste(editor(), { clipboardData: { files: [], getData: () => "body".repeat(30) } });
  expect(editor().value).toMatch(/^\[Pasted:bbbbbbbbbbbb: [^\]]+\]$/);
  expect(screen.queryByRole("button", { name: "Remove photo-1.png" })).not.toBeInTheDocument();
});

it("anchors the caret in editable text after a pasted image and its visual space", async () => {
  renderSessionScreen();
  const field = editor();
  field.focus();
  await pasteImage();
  const chip = field.querySelector("[data-mark]")!;
  const selection = document.getSelection()!;
  expect(chip.classList.contains("pr-(--layout-character)")).toBe(true);
  expect(selection.anchorNode).toBeInstanceOf(Text);
  expect(chip.nextSibling?.contains(selection.anchorNode)).toBe(true);
  expect(field.selectionStart).toBe("[IMAGE:aaaaaaaaaaaa]".length);
});

it("inserts an owned image reference at the caret and detaches its shelf item when the token is typed away", async () => {
  renderSessionScreen();
  fireEvent.input(editor(), { target: { value: "Compare  please" } });
  editor().setSelectionRange(8, 8);
  await pasteImage();
  expect(editor().value).toBe("Compare [IMAGE:aaaaaaaaaaaa] please");
  expect(editor().selectionStart).toBe("Compare [IMAGE:aaaaaaaaaaaa] ".length);
  expect(editor().querySelector("[data-mark]")?.textContent).toContain("Image");
  fireEvent.input(editor(), { target: { value: "Compare  please" } });
  expect(
    screen.getByRole("button", { name: "Remove photo-1.png" }),
  ).toBeInTheDocument();
  expect(screen.queryByText("[IMAGE:aaaaaaaaaaaa]")).not.toBeInTheDocument();
});

// A dictated message replaces the whole field, which used to destroy the pending
// image bytes before the turn was ever submitted.
it("keeps and sends the payload when dictation replaces the composer text", async () => {
  const submitTurn = vi.fn(async () => ({
    turn_id: "dictated",
    status: "running",
  }));
  renderSessionScreen({ client: { submitTurn } });
  await pasteImage();
  fireEvent.input(editor(), { target: { value: "see this screenshot" } });
  expect(
    screen.getByRole("button", { name: "Remove photo-1.png" }),
  ).toBeInTheDocument();
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  expect(submitTurn).toHaveBeenCalledWith(
    "s1",
    "see this screenshot",
    expect.objectContaining({
      attachments: [
        expect.objectContaining({
          filename: "photo-1.png",
          base64: photo().base64,
        }),
      ],
    }),
  );
});

it("keeps the payload when a slash command rewrites the composer", async () => {
  renderSessionScreen();
  fireEvent.input(editor(), { target: { value: "/sessions" } });
  await pasteImage();
  expect(editor().value).toBe("/sessions [IMAGE:aaaaaaaaaaaa]");
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  expect(editor().value).toBe("");
  expect(
    screen.getByRole("button", { name: "Remove photo-1.png" }),
  ).toBeInTheDocument();
});

it("keeps duplicate tokens backed until the final one is deleted, then creates a fresh reference", async () => {
  renderSessionScreen();
  await pasteImage();
  fireEvent.input(editor(), { target: { value: "[IMAGE:aaaaaaaaaaaa] and [IMAGE:aaaaaaaaaaaa]" } });
  const end = editor().value.indexOf(' ');
  editor().setSelectionRange(end, end);
  fireEvent.keyDown(editor(), { key: "Backspace" });
  expect(editor().value).toBe(" and [IMAGE:aaaaaaaaaaaa]");
  expect(
    screen.getByRole("button", { name: "Remove photo-1.png" }),
  ).toBeInTheDocument();
  fireEvent.input(editor(), { target: { value: " and " } });
  await pasteImage();
  expect(editor().value).toBe(" and [IMAGE:bbbbbbbbbbbb]");
});

it("uses a new key after removing every image from the shelf, including a reopened draft", async () => {
  const view = renderSessionScreen();
  fireEvent.input(editor(), { target: { value: "Compare " } });
  await pasteImage();
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Remove photo-1.png" }));
  expect(editor().value).toBe("Compare  [IMAGE:bbbbbbbbbbbb]");
  fireEvent.click(screen.getByRole("button", { name: "Remove photo-2.png" }));
  expect(editor().value).toBe("Compare  ");
  expect(peekDraftMessage(draftMessageKey("http://gateway.example.com", "s1"))).not.toHaveProperty("imageCounter");
  view.rerenderSession("other-session");
  view.rerenderSession("s1");
  await pasteImage();
  expect(editor().value).toBe("Compare  [IMAGE:cccccccccccc]");
});

it.each(["Backspace", "mobile"])("removes only the selected middle image on %s", async (key) => {
  const submitTurn = vi.fn().mockResolvedValue({ turn_id: "selected", status: "running" });
  renderSessionScreen({ client: { submitTurn } });
  const field = editor();
  field.focus();
  for (let i = 0; i < 3; i++) await pasteImage();
  const middle = field.value.indexOf("[IMAGE:bbbbbbbbbbbb]");
  field.setSelectionRange(middle, middle);
  fireEvent.keyDown(field, { key: "ArrowRight", shiftKey: true });
  if (key === "mobile") {
    fireEvent(field, new InputEvent("beforeinput", { cancelable: true, inputType: "deleteContentBackward" }));
  } else {
    fireEvent.keyDown(field, { key });
  }
  expect(field.value).toBe("[IMAGE:aaaaaaaaaaaa]  [IMAGE:cccccccccccc]");
  expect(field.selectionStart).toBe(middle);
  expect(screen.queryByRole("button", { name: "Remove photo-2.png" })).not.toBeInTheDocument();
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  expect(submitTurn.mock.calls[0][2].attachments).toEqual([
    expect.objectContaining({ filename: "photo-1.png" }),
    expect.objectContaining({ filename: "photo-3.png" }),
  ]);
});

it("keeps an image still used outside a deleted multi-chip selection", async () => {
  renderSessionScreen();
  const field = editor();
  field.focus();
  await pasteImage();
  await pasteImage();
  fireEvent.input(field, { target: { value: "[IMAGE:aaaaaaaaaaaa][IMAGE:bbbbbbbbbbbb][IMAGE:aaaaaaaaaaaa]" } });
  field.setSelectionRange(0, field.value.lastIndexOf('['));
  fireEvent.keyDown(field, { key: "Backspace" });
  expect(field.value).toBe("[IMAGE:aaaaaaaaaaaa]");
  expect(screen.getByRole("button", { name: "Remove photo-1.png" })).toBeInTheDocument();
  expect(screen.queryByRole("button", { name: "Remove photo-2.png" })).not.toBeInTheDocument();
});

it("removes the image payload on a mobile backspace without a keydown", async () => {
  renderSessionScreen();
  await pasteImage();
  const field = editor();
  field.focus();
  field.setSelectionRange(field.value.length, field.value.length);
  fireEvent(field, new InputEvent("beforeinput", { cancelable: true, inputType: "deleteContentBackward" }));
  expect(field.value).toBe("");
  expect(screen.queryByRole("button", { name: "Remove photo-1.png" })).not.toBeInTheDocument();
});

it.each(["Backspace", "Delete"])(
  "uses a new key after removing the final image with %s",
  async (key) => {
    renderSessionScreen();
    await pasteImage();
    const caret = key === "Backspace" ? editor().value.length : 0;
    editor().setSelectionRange(caret, caret);
    fireEvent.keyDown(editor(), { key });
    expect(
      screen.queryByRole("button", { name: "Remove photo-1.png" }),
    ).not.toBeInTheDocument();
    expect(editor().value).toBe("");
    await pasteImage();
    expect(editor().value).toBe("[IMAGE:bbbbbbbbbbbb]");
  },
);

it("removes all exact shelf references without normalizing authored spaces", async () => {
  renderSessionScreen();
  await pasteImage();
  fireEvent.input(editor(), {
    target: { value: "  [IMAGE:aaaaaaaaaaaa]  x [IMAGE:jjjjjjjjjjjj] [IMAGE:aaaaaaaaaaaa]  " },
  });
  // Each copy of the marker is a chip, and any of them removes the picture.
  fireEvent.click(screen.getAllByRole("button", { name: "Remove photo-1.png" })[0]);
  expect(editor().value).toBe("    x [IMAGE:jjjjjjjjjjjj]   ");
  await pasteImage();
  expect(editor().value).toBe("    x [IMAGE:jjjjjjjjjjjj]   [IMAGE:bbbbbbbbbbbb]");
});

it("never binds an authored literal marker and sends the original filename with the reference", async () => {
  const submitTurn = vi.fn(async () => ({
    turn_id: "image-send",
    status: "running",
  }));
  renderSessionScreen({ client: { submitTurn } });
  fireEvent.input(editor(), { target: { value: "Literal [IMAGE:dddddddddddd] and" } });
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  expect(submitTurn).toHaveBeenCalledWith(
    "s1",
    "Literal [IMAGE:dddddddddddd] and [IMAGE:aaaaaaaaaaaa]",
    expect.objectContaining({
      attachments: [
        expect.objectContaining({
          filename: "photo-1.png",
          reference: "[IMAGE:aaaaaaaaaaaa]",
          base64: photo().base64,
        }),
      ],
    }),
  );
});

it("ignores an image whose intake finishes after a session switch", async () => {
  let finish!: (value: attachments.PickAttachmentResult) => void;
  vi.mocked(attachments.attachmentsFromFiles).mockReturnValue(
    new Promise((resolve) => {
      finish = resolve;
    }),
  );
  const view = renderSessionScreen();
  fireEvent.paste(editor(), {
    clipboardData: {
      files: [new File(["image"], "photo.png", { type: "image/png" })],
      items: [],
      getData: () => "",
    },
  });
  view.rerenderSession("other-session");
  await act(async () => finish({ attachments: [photo()], rejected: [] }));
  expect(editor().value).toBe("");
  expect(
    screen.queryByRole("button", { name: "Remove image-reference.png" }),
  ).not.toBeInTheDocument();
});

it("keeps independent references after removing a payload and reopens with labels", async () => {
  const view = renderSessionScreen();
  await pasteImage();
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Remove photo-2.png" }));
  expect(peekDraftMessage(draftMessageKey("http://gateway.example.com", "s1"))).not.toHaveProperty("imageCounter");
  view.rerenderSession("other-session");
  view.rerenderSession("s1");
  await pasteImage();
  expect(editor().value).toContain("[IMAGE:aaaaaaaaaaaa]");
  expect(editor().value).toContain("[IMAGE:cccccccccccc]");
});

it("restores the same reference after a failed send and retries with the same bytes", async () => {
  const submitTurn = vi
    .fn()
    .mockRejectedValueOnce(new Error("Unavailable"))
    .mockResolvedValue({ turn_id: "retry", status: "running" });
  renderSessionScreen({ client: { submitTurn } });
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  await waitFor(() => expect(editor().value).toBe("[IMAGE:aaaaaaaaaaaa]"));
  expect(
    screen.getByRole("button", { name: "Remove photo-1.png" }),
  ).toBeInTheDocument();
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  await waitFor(() => expect(submitTurn).toHaveBeenCalledTimes(2));
  expect(submitTurn.mock.calls[1][2].attachments).toEqual(
    submitTurn.mock.calls[0][2].attachments,
  );
});

it("does not send image bytes after a native deletion that has not emitted input yet", async () => {
  const submitTurn = vi
    .fn()
    .mockResolvedValue({ turn_id: "native-delete", status: "running" });
  renderSessionScreen({ client: { submitTurn } });
  await pasteImage();
  editor().value = "Only words";
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  expect(submitTurn.mock.calls[0][2].attachments).toEqual([]);
});

it("uses the same reference path for browser file selection and leaves recordings unnumbered", async () => {
  vi.mocked(attachments.attachmentsFromFiles).mockResolvedValueOnce({
    attachments: [
      photo("chosen"),
      { ...photo("recording"), filename: "memo.wav", media_type: "audio/wav" },
    ],
    rejected: [],
  });
  renderSessionScreen();
  fireEvent.change(screen.getByLabelText("Choose attachment files"), {
    target: {
      files: [new File(["image"], "chosen.png", { type: "image/png" })],
    },
  });
  await waitFor(() => expect(editor().value).toBe("[IMAGE:aaaaaaaaaaaa]"));
  expect(
    screen.getByRole("button", { name: "Remove memo.wav" }),
  ).toBeInTheDocument();
  fireEvent.input(editor(), { target: { value: "" } });
  expect(
    screen.getByRole("button", { name: "Remove memo.wav" }),
  ).toBeInTheDocument();
  await pasteImage();
  expect(editor().value).toBe("[IMAGE:bbbbbbbbbbbb]");
  expect(
    screen.getByRole("button", { name: "Remove memo.wav" }),
  ).toBeInTheDocument();
});

it("restores queued image references with their bytes after cancellation", async () => {
  const events = subscriptionHub();
  const submitTurn = vi
    .fn()
    .mockResolvedValue({ turn_id: "queued-image", status: "queued" });
  renderSessionScreen({ client: { submitTurn }, subscriptions: events });
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  await waitFor(() => expect(submitTurn).toHaveBeenCalledOnce());
  await act(async () => {
    events.emit({
      type: "turn.queued.deleted",
      seq: 100,
      turn_id: "queued-image",
      reason: "cancelled",
      request: "[IMAGE:aaaaaaaaaaaa]",
    } as unknown as SseEvent);
  });
  await waitFor(() => expect(editor().value).toBe("[IMAGE:aaaaaaaaaaaa]"));
  expect(
    screen.getByRole("button", { name: "Remove photo-1.png" }),
  ).toBeInTheDocument();
});

it("recovers a failed image send without discarding a newer composed message", async () => {
  let fail!: (reason: Error) => void;
  const submitTurn = vi.fn().mockReturnValue(
    new Promise((_resolve, reject) => {
      fail = reject;
    }),
  );
  renderSessionScreen({ client: { submitTurn } });
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  fireEvent.input(editor(), { target: { value: "Newer work " } });
  await pasteImage();
  await act(async () => fail(new Error("Unavailable")));
  expect(editor().value).toBe("[IMAGE:aaaaaaaaaaaa]\n\nNewer work [IMAGE:bbbbbbbbbbbb]");
  expect(
    screen.getByRole("button", { name: "Remove photo-1.png" }),
  ).toBeInTheDocument();
  expect(
    screen.getByRole("button", { name: "Remove photo-2.png" }),
  ).toBeInTheDocument();
});

it.each(["running", "queued"])(
  "creates new references for a fresh composer after a %s submission",
  async (status) => {
    const submitTurn = vi
      .fn()
      .mockResolvedValue({ turn_id: "accepted", status });
    renderSessionScreen({ client: { submitTurn } });
    await pasteImage();
    fireEvent.click(screen.getByRole("button", { name: "Send message" }));
    await act(async () => {});
    expect(editor().value).toBe("");
    await pasteImage();
    expect(editor().value).toBe("[IMAGE:bbbbbbbbbbbb]");
  },
);

it("preserves image references after success when newer authored work already exists", async () => {
  let accept!: (value: { turn_id: string; status: string }) => void;
  const submitTurn = vi.fn().mockReturnValue(
    new Promise((resolve) => {
      accept = resolve;
    }),
  );
  renderSessionScreen({ client: { submitTurn } });
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  await pasteImage();
  await act(async () => accept({ turn_id: "accepted", status: "running" }));
  await pasteImage();
  expect(editor().value).toBe("[IMAGE:bbbbbbbbbbbb] [IMAGE:cccccccccccc]");
});

it("rebases a cancelled queued image instead of binding an authored literal", async () => {
  const events = subscriptionHub();
  const submitTurn = vi
    .fn()
    .mockResolvedValue({ turn_id: "queued-image", status: "queued" });
  renderSessionScreen({ client: { submitTurn }, subscriptions: events });
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  await act(async () => {});
  fireEvent.input(editor(), { target: { value: "Literal [IMAGE:aaaaaaaaaaaa]" } });
  await act(async () => {
    events.emit({
      type: "turn.queued.deleted",
      seq: 100,
      turn_id: "queued-image",
      reason: "cancelled",
      request: "[IMAGE:aaaaaaaaaaaa]",
    } as unknown as SseEvent);
  });
  await waitFor(() =>
    expect(editor().value).toBe("Literal [IMAGE:aaaaaaaaaaaa]\n\n[IMAGE:bbbbbbbbbbbb]"),
  );
  fireEvent.click(screen.getByRole("button", { name: "Remove photo-1.png" }));
  expect(editor().value).toBe("Literal [IMAGE:aaaaaaaaaaaa]\n\n");
});

it("keeps a newer image reference when restoring a queued image from an earlier message", async () => {
  const events = subscriptionHub();
  const submitTurn = vi
    .fn()
    .mockResolvedValue({ turn_id: "queued-image", status: "queued" });
  renderSessionScreen({ client: { submitTurn }, subscriptions: events });
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  await act(async () => {});
  await pasteImage();
  await act(async () => {
    events.emit({
      type: "turn.queued.deleted",
      seq: 100,
      turn_id: "queued-image",
      reason: "cancelled",
      request: "[IMAGE:aaaaaaaaaaaa]",
    } as unknown as SseEvent);
  });
  await waitFor(() => expect(editor().value).toBe("[IMAGE:bbbbbbbbbbbb]\n\n[IMAGE:aaaaaaaaaaaa]"));
  fireEvent.click(screen.getByRole("button", { name: "Remove photo-1.png" }));
  expect(editor().value).toBe("[IMAGE:bbbbbbbbbbbb]\n\n");
  expect(
    screen.getByRole("button", { name: "Remove photo-2.png" }),
  ).toBeInTheDocument();
});

it("rebases a failed send around a newer unowned literal", async () => {
  let fail!: (reason: Error) => void;
  const submitTurn = vi.fn().mockReturnValue(
    new Promise((_resolve, reject) => {
      fail = reject;
    }),
  );
  renderSessionScreen({ client: { submitTurn } });
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  fireEvent.input(editor(), { target: { value: "Literal [IMAGE:aaaaaaaaaaaa]" } });
  await act(async () => fail(new Error("Unavailable")));
  expect(editor().value).toBe("[IMAGE:bbbbbbbbbbbb]\n\nLiteral [IMAGE:aaaaaaaaaaaa]");
  fireEvent.click(screen.getByRole("button", { name: "Remove photo-1.png" }));
  expect(editor().value).toBe("\n\nLiteral [IMAGE:aaaaaaaaaaaa]");
});

it("draws an owned image marker in the composer as a chip", async () => {
  renderSessionScreen();
  await pasteImage();
  const marks = editor().querySelector("[data-mark]");
  expect(marks?.textContent).toContain("Image");
  const chip = marks?.querySelector('[data-slot="chip"]');
  expect(chip).toHaveClass("type-inline-chip");
  expect(chip?.querySelector("button")?.textContent).toBe("Image");
  expect(chip?.querySelector('[data-slot="chip-remove"] button')).toHaveAccessibleName("Remove photo-1.png");
  fireEvent.input(editor(), { target: { value: "" } });
  await waitFor(() => expect(editor().querySelector("[data-mark]")).toBeNull());
});

it("opens and removes a picture from its chip in the composer, not from a shelf above", async () => {
  renderSessionScreen();
  fireEvent.input(editor(), { target: { value: "Look  here" } });
  editor().setSelectionRange(5, 5);
  await pasteImage();
  const marks = editor().querySelector("[data-mark]") as HTMLElement;
  expect(marks).not.toBeNull();
  // The picture's only controls are in its chip.
  expect(screen.getAllByRole("button", { name: "Remove photo-1.png" })).toHaveLength(1);
  expect(marks.contains(screen.getByRole("button", { name: "Remove photo-1.png" }))).toBe(true);
  fireEvent.click(screen.getByRole("button", { name: "Open photo-1.png full screen" }));
  expect(await screen.findByRole("dialog")).toBeInTheDocument();
  fireEvent.keyDown(screen.getByRole("dialog"), { key: "Escape" });
  fireEvent.click(screen.getByRole("button", { name: "Remove photo-1.png" }));
  expect(editor().value).toBe("Look  here");
  expect(editor().querySelector("[data-mark]")).toBeNull();
});


// The sent message must not draw the bare marker first and its chip once the turn has an id:
// the line wraps again and the whole transcript moves.
it("draws the chip of a sent image at once, before the gateway names the turn", async () => {
  const submitTurn = vi.fn(() => new Promise<never>(() => {}));
  renderSessionScreen({ client: { submitTurn } });
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  await waitFor(() => expect(submitTurn).toHaveBeenCalledOnce());
  const live = document.querySelector('[data-live="true"]');
  expect(live?.querySelector("[data-image]")).not.toBeNull();
  expect(live?.textContent).not.toContain("[IMAGE:aaaaaaaaaaaa]");
});

// A queued send cleared the composer at once, but the tray row came only with the gateway's
// reply: the footer shrank and grew back, so the transcript slid down and up.
it("keeps a queued image send in the tray while the gateway answers", async () => {
  const events = subscriptionHub();
  let accept!: (turn: { turn_id: string; status: string }) => void;
  const submitTurn = vi.fn(
    () => new Promise<{ turn_id: string; status: string }>((resolve) => { accept = resolve; }),
  );
  renderSessionScreen({
    client: {
      submitTurn,
      cachedRunningTurn: () => ({
        turn: { id: "turn-1", request: "Check", startedAt: Date.now(), status: "running" },
        seq: 1,
      }),
    },
    subscriptions: events,
  });
  await act(async () =>
    events.emit(
      attached("s1", {
        seq: 1,
        turn: attachedTurn("turn-1", [], { request: "Check" }),
      } as never),
    ),
  );
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Queue message" }));
  await waitFor(() => expect(submitTurn).toHaveBeenCalledOnce());
  openQueue();
  const tray = screen.getByRole("region", { name: "Queued messages" });
  expect(within(tray).getByRole("button", { name: "Image" })).toBeVisible();
  expect(screen.getByRole("button", { name: "Delete queued message 1" })).toBeDisabled();
  await act(async () => accept({ turn_id: "queued-1", status: "queued" }));
  // Still the stand-in: the reply alone does not show the row.
  expect(screen.getAllByRole("button", { name: /^Delete queued message/ })).toHaveLength(1);
  await act(async () => {
    events.emit({ type: "turn.queued", session_id: "s1", seq: 2, turn_id: "queued-1", request: "[IMAGE:aaaaaaaaaaaa]" } as unknown as SseEvent);
  });
  await waitFor(() => expect(screen.getByRole("button", { name: "Delete queued message 1" })).toBeEnabled());
  expect(screen.getAllByRole("button", { name: /^Delete queued message/ })).toHaveLength(1);
});
