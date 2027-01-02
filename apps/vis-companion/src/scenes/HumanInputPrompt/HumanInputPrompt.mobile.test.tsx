// @vitest-environment jsdom
// Regression, user report: in a pause on a phone, a double tap on the one-time
// code could not paste, the keyboard jumped at every digit, and a short trip out
// of the app erased every answer typed so far.
import { attached } from '@/lib/attach-test-fixture';
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { useState } from 'react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import { Capacitor } from '@capacitor/core';
import { HumanInputPrompt, HumanInputSheet } from './HumanInputPrompt';
import { HUMAN_INPUT_REQUESTS } from '@/test-data/human-input-requests';
import {
  initialHumanInputValues,
  type HumanInputRequest,
  type HumanInputValues,
} from '@/lib/human-input';
import type { GatewayClient } from '@/lib/gateway';
import type { SessionSubscriptionHub } from '@/lib/subscriptions';
import type { SseEvent } from '@/lib/types';

/** The native paste menu plugin of the phone app. A browser has no such plugin. */
const systemMenu = vi.hoisted(() => ({ show: vi.fn(), move: vi.fn(), hide: vi.fn() }));
vi.mock('@capacitor/core', async (importOriginal) => {
  const core = await importOriginal<typeof import('@capacitor/core')>();
  return {
    ...core,
    registerPlugin: (name: string) => (name === 'PasteMenu' ? systemMenu : core.registerPlugin(name)),
  };
});

afterEach(() => {
  cleanup();
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
});

const noop = () => {};

/** The sheet with real state behind it, so typed digits come back as values. */
function OtpSheet() {
  const request = HUMAN_INPUT_REQUESTS.otp;
  const [values, setValues] = useState<HumanInputValues>(() => initialHumanInputValues(request));
  return (
    <HumanInputSheet
      request={request}
      values={values}
      onChange={(id, value) => setValues((current) => ({ ...current, [id]: value }))}
      onSubmit={noop}
      onCancel={noop}
    />
  );
}

const codeInput = () => screen.getByLabelText(/One-time code/) as HTMLInputElement;

const shownDigits = () =>
  Array.from(document.querySelectorAll('[data-otp-box]')).map((box) => box.textContent);

describe('a one-time code on a phone', () => {
  it('pastes a whole code into the boxes, wherever the paste lands', async () => {
    const user = userEvent.setup();
    render(<OtpSheet />);
    await user.click(codeInput());
    await user.paste('123 456');
    expect(codeInput().value).toBe('123456');
    expect(shownDigits()).toEqual(['1', '2', '3', '4', '5', '6']);
  });

  it('replaces the code on a second paste instead of keeping the first', async () => {
    const user = userEvent.setup();
    render(<OtpSheet />);
    await user.click(codeInput());
    await user.paste('111111');
    await user.paste('222-333');
    expect(codeInput().value).toBe('222333');
  });

  it('keeps focus on one input while digits are typed, so the keyboard stays still', async () => {
    const user = userEvent.setup();
    render(<OtpSheet />);
    const input = codeInput();
    await user.click(input);
    const focused: Array<Element | null> = [];
    for (const key of ['4', 'x', '0', '8']) {
      await user.keyboard(key);
      focused.push(document.activeElement);
    }
    expect(focused.every((element) => element === input)).toBe(true);
    expect(document.querySelectorAll('[data-otp-row] input')).toHaveLength(1);
    expect(shownDigits().slice(0, 4)).toEqual(['4', '0', '8', '']);
    await user.keyboard('{Backspace}');
    expect(input.value).toBe('40');
    expect(document.activeElement).toBe(input);
  });

  /** Send one key of the software keyboard; true when the input took it. */
  const keyTap = (input: HTMLInputElement, data: string) =>
    input.dispatchEvent(new InputEvent('beforeinput', { inputType: 'insertText', data, cancelable: true }));

  // Regression, user report: a double tap on the boxes typed a digit nobody chose. The
  // second tap landed on the number pad while it rose.
  it('drops a key that a tap hits while the keyboard rises after a touch', () => {
    const now = vi.spyOn(performance, 'now').mockReturnValue(1000);
    render(<OtpSheet />);
    const input = codeInput();
    fireEvent.pointerDown(input, { pointerType: 'touch' });
    act(() => input.focus());
    now.mockReturnValue(1300);
    expect(keyTap(input, '8')).toBe(false);
    expect(keyTap(input, '123456')).toBe(true);
    now.mockReturnValue(1700);
    expect(keyTap(input, '8')).toBe(true);
  });

  // Regression, user report: the paste menu of the code showed, hid and showed again
  // under a double tap. Reported later: the Paste verb stood at the far end of the hint
  // line, not at the tapped box. The first tap gives the focus and shows nothing. A tap
  // on the focused boxes keeps the focus and shows Paste, which fills the code.
  it('pastes the clipboard from the Paste verb and keeps the focus', async () => {
    vi.stubGlobal('navigator', { ...navigator, clipboard: { readText: () => Promise.resolve('Code: 123 456') } });
    render(<OtpSheet />);
    const input = codeInput();
    const box = document.querySelector('[data-otp-box="0"]') as HTMLElement;
    const pasteVerb = () => screen.queryByRole('button', { name: 'Paste' });
    fireEvent.pointerDown(input, { pointerType: 'touch' });
    act(() => input.focus());
    fireEvent.pointerUp(input, { pointerType: 'touch' });
    expect(pasteVerb()).toBeNull();
    expect(fireEvent.pointerDown(box, { pointerType: 'touch' })).toBe(false);
    expect(fireEvent.mouseDown(box)).toBe(false);
    fireEvent.pointerUp(box, { pointerType: 'touch' });
    const verb = pasteVerb() as HTMLElement;
    expect(fireEvent.pointerDown(verb, { pointerType: 'touch' })).toBe(false);
    fireEvent.click(verb);
    await waitFor(() => expect(shownDigits()).toEqual(['1', '2', '3', '4', '5', '6']));
    expect(document.activeElement).toBe(input);
    expect(pasteVerb()).toBeNull();
  });

  // Reported: in the phone app, Paste must be the menu of the phone system, at the tapped
  // box. An iPhone before iOS 16 has no such menu, so the Paste verb of the app replaces it.
  it('opens the system paste menu at the tapped box in the phone app', async () => {
    vi.spyOn(Capacitor, 'isNativePlatform').mockReturnValue(true);
    vi.spyOn(Capacitor, 'isPluginAvailable').mockImplementation((name) => name === 'PasteMenu');
    vi.spyOn(console, 'warn').mockImplementation(noop);
    systemMenu.hide.mockReset().mockResolvedValue(undefined);
    systemMenu.move.mockReset().mockResolvedValue(undefined);
    systemMenu.show
      .mockReset()
      .mockResolvedValueOnce(undefined)
      .mockRejectedValueOnce(new Error('No system paste menu on this host.'));
    render(<OtpSheet />);
    const input = codeInput();
    const box = document.querySelector('[data-otp-box="2"]') as HTMLElement;
    box.getBoundingClientRect = () => new DOMRect(143, 597, 44, 44);
    const tap = (target: HTMLElement) => {
      fireEvent.pointerDown(target, { pointerType: 'touch', clientX: 165, clientY: 619 });
      fireEvent.pointerUp(target, { pointerType: 'touch', clientX: 165, clientY: 619 });
    };
    fireEvent.pointerDown(input, { pointerType: 'touch' });
    act(() => input.focus());
    fireEvent.pointerUp(input, { pointerType: 'touch' });
    expect(systemMenu.show).not.toHaveBeenCalled();
    // iOS moves the caret out of the input at a touch on a box. Then it offers no Paste.
    expect(fireEvent.touchStart(box)).toBe(false);
    tap(box);
    expect(systemMenu.show).toHaveBeenCalledWith({ x: 143, y: 597, width: 44, height: 44 });
    await act(async () => {});
    expect(screen.queryByRole('button', { name: 'Paste' })).toBeNull();
    // The keyboard of Android resizes the page after the tap. The menu follows the box.
    box.getBoundingClientRect = () => new DOMRect(143, 329, 44, 44);
    fireEvent(window, new Event('resize'));
    await waitFor(() => expect(systemMenu.move).toHaveBeenCalledWith({ x: 143, y: 329, width: 44, height: 44 }));
    // The toolbar of Android stays open under a touch, so a touch outside the boxes closes it.
    fireEvent.pointerDown(document.body);
    expect(systemMenu.hide).toHaveBeenCalledTimes(1);
    tap(box);
    expect(await screen.findByRole('button', { name: 'Paste' })).toBeTruthy();
    fireEvent.pointerDown(document.body);
    expect(screen.queryByRole('button', { name: 'Paste' })).toBeNull();
  });
});

/** A gateway that serves one open request and a stream that can reconnect. */
function harness(request: HumanInputRequest) {
  const events = new Map<(event: SseEvent) => void, string>();
  let served = request;
  const client = {
    inputViews: () => Promise.resolve([served]),
    viewAction: () => Promise.resolve({ is_accepted: true }),
  } as unknown as GatewayClient;
  const subscriptions = {
    subscribeSession: (sid: string, listener: (event: SseEvent) => void) => {
      events.set(listener, sid);
      listener(attached(sid));
      return () => events.delete(listener);
    },
  } as unknown as SessionSubscriptionHub;
  return {
    client,
    subscriptions,
    /** Read the request again as the gateway serves it after a reconnect: a new object. */
    reconnect: (next: HumanInputRequest = { ...served }) => {
      served = next;
      for (const [listener, sid] of events) listener(attached(sid));
    },
  };
}

it('starts keyboard navigation at the selected radio row', async () => {
  const gateway = harness({
    ...HUMAN_INPUT_REQUESTS.approve,
    nodes: [{
      id: 'where', name: 'where', type: 'select', label: 'Location', is_required: true, default: 'temp',
      options: [{ label: 'Project folder', value: 'project' }, { label: 'Temporary folder', value: 'temp' }],
    }],
  });
  render(<HumanInputPrompt client={gateway.client} subscriptions={gateway.subscriptions} sid="s-selected" />);
  const selected = await screen.findByRole('radio', { name: 'Temporary folder' });
  expect(selected).toBeChecked();
  expect(selected).toHaveFocus();
});

describe('an answer survives a trip out of the app', () => {
  const request = HUMAN_INPUT_REQUESTS.otp;
  const notifyInput = () => screen.getByLabelText('Notify on failure') as HTMLInputElement;

  it('keeps typed answers when the stream reconnects with the same request', async () => {
    const user = userEvent.setup();
    const gateway = harness(request);
    render(<HumanInputPrompt client={gateway.client} subscriptions={gateway.subscriptions} sid="s-keep" />);
    await user.type(await screen.findByLabelText('Notify on failure'), 'ops@example.com');
    await act(async () => gateway.reconnect());
    expect(notifyInput().value).toBe('ops@example.com');
  });

  it('keeps typed answers when the session screen mounts again', async () => {
    const user = userEvent.setup();
    const gateway = harness(request);
    const view = render(
      <HumanInputPrompt client={gateway.client} subscriptions={gateway.subscriptions} sid="s-mount" />,
    );
    await user.type(await screen.findByLabelText('Notify on failure'), 'ops@example.com');
    view.unmount();
    render(<HumanInputPrompt client={gateway.client} subscriptions={gateway.subscriptions} sid="s-mount" />);
    await waitFor(() => expect(notifyInput().value).toBe('ops@example.com'));
  });

  it('opens a different request on its own defaults', async () => {
    const user = userEvent.setup();
    const gateway = harness(request);
    render(<HumanInputPrompt client={gateway.client} subscriptions={gateway.subscriptions} sid="s-next" />);
    await user.type(await screen.findByLabelText('Notify on failure'), 'ops@example.com');
    await act(async () => gateway.reconnect({ ...request, id: `${request.id}-next` }));
    await waitFor(() => expect(notifyInput().value).toBe(''));
  });
});

/** A cancelled mousedown keeps the focus, so the keyboard stays up and the sheet
 *  does not move away from the finger before the click lands. */
describe('sending an answer with the keyboard up', () => {
  it('keeps the field focused when Submit or Cancel is pressed', () => {
    render(<OtpSheet />);
    const request = HUMAN_INPUT_REQUESTS.otp;
    expect(fireEvent.mouseDown(screen.getByRole('button', { name: request.submit_label }))).toBe(false);
    expect(fireEvent.mouseDown(screen.getByRole('button', { name: request.cancel_label }))).toBe(false);
  });
});
