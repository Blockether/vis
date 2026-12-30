// @vitest-environment jsdom
import { fixedChipKeys } from '@/lib/chip-reference.fixture';
import { act, fireEvent, screen, waitFor } from "@testing-library/react";
import { afterEach, expect, it, vi } from "vitest";
import { gatewayCall } from "@/test-gateway";
import { GatewayClient } from "@/lib/gateway";
import { attached } from "@/lib/attach-test-fixture";
import type { HeldAttachment } from "@/lib/types";
import type { Session, TurnCancel } from '@/lib/wire.generated';
import { clearDraftMessage, draftMessageKey } from "@/lib/draft-messages";
import { showQueue } from '@/test-queue';
import { sseEvent } from "@/test-events";
import { attachedTurn, renderSessionScreen, sessionFixture, subscriptionHub, turnRow } from "./session-screen-harness";

fixedChipKeys();

// The first bytes of a real PNG: signature, then the IHDR chunk header.
const PNG = Uint8Array.from([
  0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 0x00, 0x00, 0x00, 0x0d, 0x49, 0x48,
  0x44, 0x52, 0x00, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00, 0x01, 0x08, 0x06, 0x00, 0x00,
  0x00, 0x1f, 0x15, 0xc4, 0x89, 0xff, 0xfe, 0x80,
]);

const runningTurn = () => ({
  turn: { id: "turn-1", request: "Check the logs", startedAt: Date.now(), status: "running" },
  seq: 1,
});

afterEach(() => {
  vi.unstubAllGlobals();
  clearDraftMessage(draftMessageKey("http://gateway.example.com", "s1"));
});

async function bodyBytes(body: unknown): Promise<number[]> {
  const buffer = await new Promise<ArrayBuffer>((resolve, reject) => {
    const reader = new FileReader();
    reader.onerror = () => reject(reader.error);
    reader.onload = () => resolve(reader.result as ArrayBuffer);
    reader.readAsArrayBuffer(body as Blob);
  });
  return Array.from(new Uint8Array(buffer));
}

/** A gateway that keeps every uploaded body and queues every turn. */
function recordingGateway() {
  const uploads: unknown[] = [];
  const posts: { request: string; attachments: unknown[] }[] = [];
  let turns = 0;
  vi.stubGlobal(
    "fetch",
    vi.fn(async (url: string, init: RequestInit) => {
      const { route } = gatewayCall(url, init);
      if (route === "uploadAttachment") {
        uploads.push(init.body);
        return new Response(JSON.stringify({ upload_id: `u${uploads.length}`, size: 1 }), { status: 201 });
      }
      if (route !== "submitTurn") return new Response("{}", { status: 200 });
      turns += 1;
      posts.push(JSON.parse(String(init.body)));
      return new Response(JSON.stringify({ turn_id: `queued-${turns}`, status: "queued" }), { status: 200 });
    }),
  );
  const real = new GatewayClient({ url: "http://gateway.example.com" });
  return {
    uploads,
    posts,
    submitTurn: real.submitTurn.bind(real),
    // The client outlives the screen, so the bytes it sent stay with it.
    rememberSentAttachments: real.rememberSentAttachments.bind(real),
    cachedSentAttachments: real.cachedSentAttachments.bind(real),
    fetchTurnAttachments: real.fetchTurnAttachments.bind(real),
  };
}

// Reported: a queued message with an image, pulled back into the composer by Esc and sent
// again, arrived with an image the model could not read. After the screen was opened again,
// the row came back as the literal text `[IMAGE:aaaaaaaaaaaa]` with no picture behind it.
it("re-sends the original image bytes after Esc when the screen was opened again", async () => {
  const events = subscriptionHub();
  const gateway = recordingGateway();
  let acceptStop!: (outcome: TurnCancel) => void;
  const cancelTurn = vi.fn(() => new Promise<TurnCancel>((resolve) => { acceptStop = resolve; }));
  const client = { cachedRunningTurn: runningTurn, cancelTurn, ...gateway };
  const first = renderSessionScreen({ client, subscriptions: events });
  const editor = () => screen.getByLabelText("Message Vis") as HTMLTextAreaElement;
  fireEvent.paste(editor(), {
    clipboardData: { files: [new File([PNG], "shot.png", { type: "image/png" })], items: [], getData: () => "" },
  });
  await waitFor(() => expect(editor().value).toBe("[IMAGE:aaaaaaaaaaaa]"));
  fireEvent.click(screen.getByRole("button", { name: "Queue message" }));
  // The upload starts before the turn is queued. Wait until the client has the bytes under its turn ID.
  await waitFor(() => expect(gateway.cachedSentAttachments("s1", "queued-1")).toHaveLength(1));
  first.unmount();

  const row = {
    turnId: "queued-1",
    request: "[IMAGE:aaaaaaaaaaaa]",
    preview: "[IMAGE:aaaaaaaaaaaa]",
    attachments: [{ filename: "shot.png", mediaType: "image/png", sizeLabel: "36 B" }],
  };
  const session = sessionFixture();
  let readColdAfterStop = false;
  let sendCold!: (row: Session) => void;
  const transcript = async () => readColdAfterStop
    ? [turnRow({ turn_id: "turn-1", status: "running", request: "Check the stored logs" })] : [];
  const readSession = vi.fn((_sid: string, _signal?: AbortSignal, includeQueued?: boolean) =>
    readColdAfterStop && includeQueued
      ? new Promise<Session>((resolve) => { sendCold = resolve; })
      : Promise.resolve(session));
  renderSessionScreen({
    client: { ...client, cachedQueuedTurns: () => [row], session: readSession, transcript },
    session,
    subscriptions: events,
  });
  await showQueue();
  expect(await screen.findByRole("region", { name: "Queued messages" })).toBeInTheDocument();
  fireEvent.keyDown(document.body, { key: "Escape" });
  expect(cancelTurn).toHaveBeenCalledWith("s1", "turn-1");

  // The attach resets the tray while the stop is pending. Its reads must not replace the draft.
  readColdAfterStop = true;
  await act(async () => events.emit(attached("s1", { attach_id: 2, turn: attachedTurn("turn-1", [], { request: "Check the stored logs" }) })));
  // The row is still queued until the stop answers, so the tray keeps it from the cache.
  expect(screen.getByRole("region", { name: "Queued messages" })).toBeInTheDocument();
  await act(async () => acceptStop({ status: "cancelling" }));
  expect(editor().value).toBe("[IMAGE:aaaaaaaaaaaa]");
  await act(async () => sendCold(session));
  expect(screen.getByText("Check the stored logs")).toBeVisible();
  expect(screen.queryByRole("region", { name: "Queued messages" })).toBeNull();
  expect(editor().value).toBe("[IMAGE:aaaaaaaaaaaa]");
  expect(await screen.findByRole("button", { name: "Remove shot.png" })).toBeInTheDocument();

  fireEvent.click(screen.getByRole("button", { name: /^(Send|Queue) message$/ }));
  await waitFor(() => expect(gateway.posts).toHaveLength(2));
  expect(gateway.posts[1]).toMatchObject({ request: "[IMAGE:aaaaaaaaaaaa]", attachments: [{ filename: "shot.png" }] });
  expect(await bodyBytes(gateway.uploads[1])).toEqual(Array.from(PNG));
});

const shot = { filename: "shot.png", media_type: "image/png", base64: "AAAA", reference: "[IMAGE:aaaaaaaaaaaa]" };
const notes = { filename: "notes.txt", media_type: "text/plain", base64: "AAAA" };

/** Stop a turn while a message of another device waits: this client did not send its file. */
async function stopForeignMessage(request: string, file: typeof shot | typeof notes, read: () => Promise<HeldAttachment[]>) {
  const events = subscriptionHub();
  const calls: string[] = [];
  const cancelTurn = vi.fn(async (): Promise<TurnCancel> => {
    calls.push("stop");
    return { status: "cancelling" };
  });
  renderSessionScreen({
    client: {
      cachedRunningTurn: runningTurn,
      cachedQueuedTurns: () => [{
        turnId: "foreign", request, preview: request,
        attachments: [{ filename: file.filename, mediaType: file.media_type, sizeLabel: "3 B" }],
      }],
      cancelTurn,
      fetchTurnAttachments: async (_sid: string, tid?: string) => {
        if (tid !== "foreign") return [];
        calls.push("read");
        return read();
      },
    },
    subscriptions: events,
  });
  await screen.findByRole("button", { name: /^Queued/ });
  fireEvent.keyDown(document.body, { key: "Escape" });
  await waitFor(() => expect(cancelTurn).toHaveBeenCalledOnce());
  // The gateway has the bytes only until it takes the stop.
  expect(calls.at(-1)).toBe("stop");
  expect(calls).toContain("read");
  const { base64: _, ...named } = file;
  await act(async () => events.emit(sseEvent("turn.queued.deleted", {
    session_id: "s1", seq: 100, turn_id: "foreign", reason: "cancelled", request,
    attachments: [{ ...named, size: 3, size_label: "3 B" }],
  })));
  return () => (screen.getByLabelText("Message Vis") as HTMLTextAreaElement).value;
}

it("gives a stopped message its picture back when another device queued it", async () => {
  let answer!: (rows: HeldAttachment[]) => void;
  const text = await stopForeignMessage("Compare [IMAGE:aaaaaaaaaaaa] please", shot, () => new Promise((resolve) => { answer = resolve; }));
  // The words do not wait for the picture.
  expect(text()).toBe("Compare please");
  await act(async () => answer([shot]));
  expect(text()).toBe("Compare [IMAGE:aaaaaaaaaaaa] please");
  expect(screen.getByRole("button", { name: "Remove shot.png" })).toBeInTheDocument();
});

it("puts a late picture of a stopped message beside words that changed", async () => {
  let answer!: (rows: HeldAttachment[]) => void;
  const text = await stopForeignMessage("Compare [IMAGE:aaaaaaaaaaaa] please", shot, () => new Promise((resolve) => { answer = resolve; }));
  fireEvent.input(screen.getByLabelText("Message Vis"), { target: { value: "Compare it" } });
  await act(async () => answer([shot]));
  expect(text()).toBe("Compare it");
  expect(screen.getByRole("button", { name: "Remove shot.png" })).toBeInTheDocument();
});

it("gives a stopped message its text file back", async () => {
  const text = await stopForeignMessage("Read it", notes, async () => [notes]);
  expect(text()).toBe("Read it");
  expect(screen.getByRole("button", { name: "Remove notes.txt" })).toBeInTheDocument();
});

// Without the bytes the message came back with `[IMAGE:aaaaaaaaaaaa]` and no picture behind it.
it.each([
  ["has no bytes", async () => []],
  ["fails", async () => { throw new Error("Unavailable"); }],
])("leaves no marker without a picture when the gateway %s", async (_, read) => {
  const text = await stopForeignMessage("Compare [IMAGE:aaaaaaaaaaaa] please", shot, read);
  expect(text()).toBe("Compare please");
  expect(screen.queryByRole("button", { name: "Remove shot.png" })).toBeNull();
});

/** A gateway with one picture of a message that another device queued. It drops the file with the stop. */
function foreignPicture() {
  const gateway = recordingGateway();
  const send = vi.mocked(fetch).getMockImplementation()!;
  const row = { turnId: "queued-other", request: "[IMAGE:aaaaaaaaaaaa] what is this", preview: "[IMAGE:aaaaaaaaaaaa] what is this",
    attachments: [{ filename: "shot.png", mediaType: "image/png", sizeLabel: "36 B" }] };
  const file = { ...shot, base64: btoa(String.fromCharCode(...PNG)) };
  const reads: (() => void)[] = [];
  let isDropped = false;
  vi.mocked(fetch).mockImplementation((url, init) => {
    const { route, params } = gatewayCall(url as string, init);
    if (route !== "turnAttachments" || params.tid !== row.turnId) return send(url, init);
    const attachments = isDropped ? [] : [file];
    return new Promise((resolve, reject) => {
      init?.signal?.addEventListener("abort", () => reject(init.signal?.reason));
      reads.push(() => resolve(new Response(JSON.stringify({ attachments }), { status: 200 })));
    });
  });
  const events = subscriptionHub();
  renderSessionScreen({
    client: { cachedRunningTurn: runningTurn, ...gateway, cachedQueuedTurns: () => isDropped ? [] : [row],
      queuedTurns: async () => ({ turns: isDropped ? [] : [row], paused: null }) },
    subscriptions: events,
  });
  return {
    ...gateway,
    /** Answer each read of the file that waits. */
    answer: () => act(async () => reads.splice(0).forEach((give) => give())),
    waitForRead: () => waitFor(() => expect(reads).not.toHaveLength(0)),
    /** Another device takes the message out of the queue. The attach starts again in the same moment. */
    stopAndAttach: () => {
      isDropped = true;
      return act(async () => {
        events.emit(sseEvent("turn.queued.deleted", {
          session_id: "s1", seq: 100, turn_id: row.turnId, reason: "cancelled", request: row.request,
          attachments: [{ filename: "shot.png", media_type: "image/png", reference: "[IMAGE:aaaaaaaaaaaa]", size: 36, size_label: "36 B" }],
        }));
        events.emit(attached("s1", { attach_id: 2, seq: 100, turn: attachedTurn("turn-1", [], { request: "Check the logs" }) }));
      });
    },
  };
}

// The queue row started the read of the picture. The row went away with the stop and ended
// that read, also for the composer, so the message came back without its picture.
it.each(["before", "after"])("re-sends a picture that arrives %s a stop and an attach reset", async (when) => {
  const gateway = foreignPicture();
  await gateway.waitForRead();
  if (when === "before") await gateway.answer();
  await gateway.stopAndAttach();
  await gateway.answer();
  const editor = screen.getByLabelText("Message Vis") as HTMLTextAreaElement;
  await waitFor(() => expect(editor.value).toBe("[IMAGE:aaaaaaaaaaaa] what is this"));
  expect(await screen.findByRole("button", { name: "Remove shot.png" })).toBeInTheDocument();

  fireEvent.click(screen.getByRole("button", { name: /^(Send|Queue) message$/ }));
  await waitFor(() => expect(gateway.posts).toHaveLength(1));
  expect(gateway.posts[0]).toMatchObject({ request: "[IMAGE:aaaaaaaaaaaa] what is this", attachments: [{ filename: "shot.png" }] });
  expect(await bodyBytes(gateway.uploads[0])).toEqual(Array.from(PNG));
});
