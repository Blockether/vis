// @vitest-environment jsdom
import { act, fireEvent, screen, waitFor, within } from "@testing-library/react";
import { beforeEach, expect, it, vi } from "vitest";
import * as attachments from "../lib/attachments";
import {
  clearDraftMessage,
  draftMessageKey,
  peekDraftMessage,
} from "../lib/draft-messages";
import { renderSessionScreen, sessionFixture, subscriptionHub } from "./session-screen-harness";
import type { SseEvent } from "../lib/types";
import { attached } from "../lib/attach-test-fixture";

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
  const value = "[IMAGE #1] XD to nie wygląda dobrze";
  fireEvent.input(editor(), { target: { value } });
  expect(heading?.textContent).toBe("XD to nie wygląda dobrze");
  expect(editor().value).toBe(value);
});

it.each(["nie no", " nie no", ", tekst", "https://example.org"])('spaces a paste after an image: %s', async (text) => {
  renderSessionScreen();
  const field = editor();
  field.focus();
  await pasteImage();
  fireEvent.paste(field, { clipboardData: { files: [], getData: () => text } });
  const suffix = text.startsWith(",") ? text : ` ${text.trimStart()}`;
  expect(field.value).toBe(`[IMAGE #1]${suffix}${text.startsWith("https:") ? " " : ""}`);
});

it("separates a long paste from the image before it", async () => {
  renderSessionScreen();
  editor().focus();
  await pasteImage();
  fireEvent.paste(editor(), { clipboardData: { files: [], getData: () => "body".repeat(30) } });
  expect(editor().value).toMatch(/^\[IMAGE #1\] \[Pasted #/);
});

// User report: select all, then paste a picture. The new chip must replace the old ones.
it("replaces a selection of chips with a pasted image", async () => {
  renderSessionScreen();
  editor().focus();
  await pasteImage();
  fireEvent.paste(editor(), { clipboardData: { files: [], getData: () => "body".repeat(30) } });
  editor().setSelectionRange(0, editor().value.length);
  await pasteImage();
  expect(editor().value).toBe("[IMAGE #1]");
  expect(screen.queryByRole("button", { name: "Remove photo-1.png" })).not.toBeInTheDocument();
});

it("replaces a selected image with a long paste and drops its payload", async () => {
  renderSessionScreen();
  editor().focus();
  await pasteImage();
  editor().setSelectionRange(0, editor().value.length);
  fireEvent.paste(editor(), { clipboardData: { files: [], getData: () => "body".repeat(30) } });
  expect(editor().value).toMatch(/^\[Pasted #1: [^\]]+\]$/);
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
  expect(field.selectionStart).toBe("[IMAGE #1]".length);
});

it("inserts an owned image reference at the caret and detaches its shelf item when the token is typed away", async () => {
  renderSessionScreen();
  fireEvent.input(editor(), { target: { value: "Compare  please" } });
  editor().setSelectionRange(8, 8);
  await pasteImage();
  expect(editor().value).toBe("Compare [IMAGE #1] please");
  expect(editor().selectionStart).toBe("Compare [IMAGE #1] ".length);
  expect(editor().querySelector("[data-mark]")?.textContent).toContain("Image #1");
  fireEvent.input(editor(), { target: { value: "Compare  please" } });
  expect(
    screen.getByRole("button", { name: "Remove photo-1.png" }),
  ).toBeInTheDocument();
  expect(screen.queryByText("[IMAGE #1]")).not.toBeInTheDocument();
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
  expect(editor().value).toBe("/sessions [IMAGE #1]");
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  expect(editor().value).toBe("");
  expect(
    screen.getByRole("button", { name: "Remove photo-1.png" }),
  ).toBeInTheDocument();
});

it("keeps duplicate tokens backed until the final one is deleted, then restarts numbering", async () => {
  renderSessionScreen();
  await pasteImage();
  fireEvent.input(editor(), { target: { value: "[IMAGE #1] and [IMAGE #1]" } });
  editor().setSelectionRange(10, 10);
  fireEvent.keyDown(editor(), { key: "Backspace" });
  expect(editor().value).toBe(" and [IMAGE #1]");
  expect(
    screen.getByRole("button", { name: "Remove photo-1.png" }),
  ).toBeInTheDocument();
  fireEvent.input(editor(), { target: { value: " and " } });
  await pasteImage();
  expect(editor().value).toBe(" and [IMAGE #1]");
});

it("restarts after removing every image from the shelf, including a reopened draft", async () => {
  const view = renderSessionScreen();
  fireEvent.input(editor(), { target: { value: "Compare " } });
  await pasteImage();
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Remove photo-1.png" }));
  expect(editor().value).toBe("Compare  [IMAGE #2]");
  fireEvent.click(screen.getByRole("button", { name: "Remove photo-2.png" }));
  expect(editor().value).toBe("Compare  ");
  expect(
    peekDraftMessage(draftMessageKey("http://gateway.example.com", "s1"))
      .imageCounter,
  ).toBe(0);
  view.rerenderSession("other-session");
  view.rerenderSession("s1");
  await pasteImage();
  expect(editor().value).toBe("Compare  [IMAGE #1]");
});

it.each(["Backspace", "Delete", "mobile"])("removes only the selected middle image on %s", async (key) => {
  const submitTurn = vi.fn().mockResolvedValue({ turn_id: "selected", status: "running" });
  renderSessionScreen({ client: { submitTurn } });
  const field = editor();
  field.focus();
  for (let i = 0; i < 3; i++) await pasteImage();
  const middle = field.value.indexOf("[IMAGE #2]");
  field.setSelectionRange(middle, middle);
  fireEvent.keyDown(field, { key: "ArrowRight", shiftKey: true });
  if (key === "mobile") {
    fireEvent(field, new InputEvent("beforeinput", { cancelable: true, inputType: "deleteContentBackward" }));
  } else {
    fireEvent.keyDown(field, { key });
  }
  expect(field.value).toBe("[IMAGE #1]  [IMAGE #3]");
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
  fireEvent.input(field, { target: { value: "[IMAGE #1][IMAGE #2][IMAGE #1]" } });
  field.setSelectionRange(0, 20);
  fireEvent.keyDown(field, { key: "Backspace" });
  expect(field.value).toBe("[IMAGE #1]");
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
  "restarts after removing the final image with %s",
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
    expect(editor().value).toBe("[IMAGE #1]");
  },
);

it("removes all exact shelf references without normalizing authored spaces", async () => {
  renderSessionScreen();
  await pasteImage();
  fireEvent.input(editor(), {
    target: { value: "  [IMAGE #1]  x [IMAGE #10] [IMAGE #1]  " },
  });
  // Each copy of the marker is a chip, and any of them removes the picture.
  fireEvent.click(screen.getAllByRole("button", { name: "Remove photo-1.png" })[0]);
  expect(editor().value).toBe("    x [IMAGE #10]   ");
  await pasteImage();
  expect(editor().value).toBe("    x [IMAGE #10]   [IMAGE #11]");
});

it("never binds an authored literal number and sends the original filename with the reference", async () => {
  const submitTurn = vi.fn(async () => ({
    turn_id: "image-send",
    status: "running",
  }));
  renderSessionScreen({ client: { submitTurn } });
  fireEvent.input(editor(), { target: { value: "Literal [IMAGE #4] and" } });
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  expect(submitTurn).toHaveBeenCalledWith(
    "s1",
    "Literal [IMAGE #4] and [IMAGE #5]",
    expect.objectContaining({
      attachments: [
        expect.objectContaining({
          filename: "photo-1.png",
          reference: "[IMAGE #5]",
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

it("persists the highest image number after removing a payload and reopens with labels", async () => {
  const view = renderSessionScreen();
  await pasteImage();
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Remove photo-2.png" }));
  expect(
    peekDraftMessage(draftMessageKey("http://gateway.example.com", "s1"))
      .imageCounter,
  ).toBe(2);
  view.rerenderSession("other-session");
  view.rerenderSession("s1");
  await pasteImage();
  expect(editor().value).toContain("[IMAGE #1]");
  expect(editor().value).toContain("[IMAGE #3]");
});

it("restores the same reference after a failed send and retries with the same bytes", async () => {
  const submitTurn = vi
    .fn()
    .mockRejectedValueOnce(new Error("Unavailable"))
    .mockResolvedValue({ turn_id: "retry", status: "running" });
  renderSessionScreen({ client: { submitTurn } });
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Send message" }));
  await waitFor(() => expect(editor().value).toBe("[IMAGE #1]"));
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
  await waitFor(() => expect(editor().value).toBe("[IMAGE #1]"));
  expect(
    screen.getByRole("button", { name: "Remove memo.wav" }),
  ).toBeInTheDocument();
  fireEvent.input(editor(), { target: { value: "" } });
  expect(
    screen.getByRole("button", { name: "Remove memo.wav" }),
  ).toBeInTheDocument();
  await pasteImage();
  expect(editor().value).toBe("[IMAGE #1]");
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
      request: "[IMAGE #1]",
    } as unknown as SseEvent);
  });
  await waitFor(() => expect(editor().value).toBe("[IMAGE #1]"));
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
  expect(editor().value).toBe("[IMAGE #1]\n\nNewer work [IMAGE #2]");
  expect(
    screen.getByRole("button", { name: "Remove photo-1.png" }),
  ).toBeInTheDocument();
  expect(
    screen.getByRole("button", { name: "Remove photo-2.png" }),
  ).toBeInTheDocument();
});

it.each(["running", "queued"])(
  "restarts image numbering for a fresh composer after a %s submission",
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
    expect(editor().value).toBe("[IMAGE #1]");
  },
);

it("does not reset numbering after success when newer authored work already exists", async () => {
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
  expect(editor().value).toBe("[IMAGE #2] [IMAGE #3]");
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
  fireEvent.input(editor(), { target: { value: "Literal [IMAGE #1]" } });
  await act(async () => {
    events.emit({
      type: "turn.queued.deleted",
      seq: 100,
      turn_id: "queued-image",
      reason: "cancelled",
      request: "[IMAGE #1]",
    } as unknown as SseEvent);
  });
  await waitFor(() =>
    expect(editor().value).toBe("Literal [IMAGE #1]\n\n[IMAGE #2]"),
  );
  fireEvent.click(screen.getByRole("button", { name: "Remove photo-1.png" }));
  expect(editor().value).toBe("Literal [IMAGE #1]\n\n");
});

it("keeps a newer image number when restoring a queued image from an earlier message", async () => {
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
      request: "[IMAGE #1]",
    } as unknown as SseEvent);
  });
  await waitFor(() => expect(editor().value).toBe("[IMAGE #1]\n\n[IMAGE #2]"));
  fireEvent.click(screen.getByRole("button", { name: "Remove photo-1.png" }));
  expect(editor().value).toBe("[IMAGE #1]\n\n");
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
  fireEvent.input(editor(), { target: { value: "Literal [IMAGE #1]" } });
  await act(async () => fail(new Error("Unavailable")));
  expect(editor().value).toBe("[IMAGE #2]\n\nLiteral [IMAGE #1]");
  fireEvent.click(screen.getByRole("button", { name: "Remove photo-1.png" }));
  expect(editor().value).toBe("\n\nLiteral [IMAGE #1]");
});

it("draws an owned image marker in the composer as a chip", async () => {
  renderSessionScreen();
  await pasteImage();
  const marks = editor().querySelector("[data-mark]");
  expect(marks?.textContent).toContain("Image #1");
  // The chip looks as it does in a sent message: bordered, in the small chip type.
  // Its label opens the picture; the × beside it removes it.
  expect(marks?.querySelector(".border.type-control-caption button")?.textContent).toBe("Image #1");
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
  expect(live?.textContent).not.toContain("[IMAGE #1]");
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
        turn: { id: "turn-1", request: "Check", answer: "", iterations: [], startedAt: Date.now(), status: "running" },
        seq: 1,
      }),
    },
    subscriptions: events,
  });
  await act(async () =>
    events.emit(
      attached("s1", {
        seq: 1,
        turn: {
          turn_id: "turn-1",
          iteration: 1,
          is_truncated: false,
          frames: [{ type: "turn.started", session_id: "s1", turn_id: "turn-1", request: "Check", seq: 1 }],
        },
      } as never),
    ),
  );
  await pasteImage();
  fireEvent.click(screen.getByRole("button", { name: "Queue message" }));
  await waitFor(() => expect(submitTurn).toHaveBeenCalledOnce());
  const tray = screen.getByRole("region", { name: "Queued messages" });
  expect(within(tray).getByRole("button", { name: "Image #1" })).toBeVisible();
  expect(screen.getByRole("button", { name: "Remove queued message 1" })).toBeDisabled();
  await act(async () => accept({ turn_id: "queued-1", status: "queued" }));
  // Still the stand-in: the reply alone does not show the row.
  expect(screen.getAllByRole("button", { name: /^Remove queued message/ })).toHaveLength(1);
  await act(async () => {
    events.emit({ type: "turn.queued", session_id: "s1", seq: 2, turn_id: "queued-1", request: "[IMAGE #1]" } as unknown as SseEvent);
  });
  await waitFor(() => expect(screen.getByRole("button", { name: "Remove queued message 1" })).toBeEnabled());
  expect(screen.getAllByRole("button", { name: /^Remove queued message/ })).toHaveLength(1);
});
