// @vitest-environment jsdom
import { act, useRef } from 'react';
import { render, screen } from '@testing-library/react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import { useSafeBottomStyle, useVisualViewportShell } from './viewport';

vi.mock('@capacitor/core');

function ViewportProbe() {
  const shell = useRef<HTMLDivElement>(null);
  useVisualViewportShell(shell);
  return (
    <div ref={shell} data-testid="shell">
      <textarea aria-label="Message" />
      <input type="search" aria-label="Search" />
    </div>
  );
}

const listeners = new Map<string, () => void>();

/** A visual viewport that the keyboard shortened and the browser scrolled. */
function viewport(top: { offsetTop: number; pageTop: number; scrollY: number }) {
  window.innerWidth = 390;
  window.innerHeight = 844;
  Object.defineProperty(window, 'scrollY', { configurable: true, value: top.scrollY });
  Object.defineProperty(window, 'visualViewport', {
    configurable: true,
    value: {
      width: 390,
      height: 500,
      offsetTop: top.offsetTop,
      pageTop: top.pageTop,
      addEventListener: (event: string, listener: () => void) => void listeners.set(event, listener),
      removeEventListener: (event: string) => void listeners.delete(event),
    },
  });
}

beforeEach(() => {
  listeners.clear();
  vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) => {
    callback(0);
    return 1;
  });
  vi.stubGlobal('cancelAnimationFrame', () => undefined);
});

afterEach(() => {
  vi.unstubAllGlobals();
  Object.defineProperty(window, 'scrollY', { configurable: true, value: 0 });
});

describe('a web browser keyboard that scrolls the page', () => {
  // Regression, user report (paraphrased: in iOS Safari the input and the whole UI
  // jump when the keyboard opens): WebKit reports the visual viewport position in
  // `scrollY` too, so `offsetTop + scrollY` counted the scroll twice and pushed the
  // shell down under an empty band above the header.
  it.each([
    ['WebKit reports the same scroll twice', { offsetTop: 190, pageTop: 190, scrollY: 190 }],
    ['the browser reports the offsets separately', { offsetTop: 120, pageTop: 190, scrollY: 70 }],
  ])('pins the shell to the visual viewport when %s', (_name, offsets) => {
    viewport(offsets);
    render(<ViewportProbe />);

    act(() => listeners.get('resize')?.());

    expect(screen.getByTestId('shell').style.transform).toBe('translateY(190px)');
  });
});

describe('focusing a field in iOS Safari', () => {
  // Regression, user report (paraphrased: entering the input still jumps, smaller,
  // before it settles): Safari scrolled the page while its keyboard slid up, and the
  // shell followed only when the visual viewport reported the end of the slide.
  it('shortens the shell in the focus frame, then keeps the measured keyboard', () => {
    vi.stubGlobal('navigator', { ...navigator, userAgent: 'Mozilla/5.0 (iPhone; CPU iPhone OS 18_0 like Mac OS X)', maxTouchPoints: 5 });
    vi.stubGlobal('matchMedia', (query: string) => ({
      matches: false,
      media: query,
      addEventListener: () => undefined,
      removeEventListener: () => undefined,
    }));
    viewport({ offsetTop: 0, pageTop: 0, scrollY: 0 });
    Object.assign(window.visualViewport!, { height: 844 });
    render(<ViewportProbe />);
    const shell = screen.getByTestId('shell');
    const composer = screen.getByRole('textbox', { name: 'Message' });

    act(() => composer.focus());
    expect(shell.style.height).toBe('549px');

    Object.assign(window.visualViewport!, { height: 480 });
    act(() => listeners.get('resize')?.());
    expect(shell.style.height).toBe('480px');

    act(() => composer.blur());
    Object.assign(window.visualViewport!, { height: 844 });
    act(() => listeners.get('resize')?.());
    expect(shell.style.height).toBe('');

    act(() => composer.focus());
    expect(shell.style.height).toBe('480px');
  });
});

// User report: Send only closed the keyboard, with no motion. Measured in Safari on iOS 27: the
// browser takes each touch in the last 16px of the page above the keyboard and closes the keyboard.
// The page gets no event, so the 44px target of Send must stand above that strip.
describe('the bottom of the page over a keyboard', () => {
  function Footer() {
    return <footer data-testid="footer" style={useSafeBottomStyle()} />;
  }

  it.each([
    ['iOS Safari', 'Mozilla/5.0 (iPhone; CPU iPhone OS 18_7 like Mac OS X)', 'var(--layout-xl)'],
    ['a browser that leaves the page its touches', 'Mozilla/5.0 (Linux; Android 16)', '0px'],
  ])('keeps the room that %s needs', (_name, userAgent, room) => {
    vi.stubGlobal('navigator', { ...navigator, userAgent, maxTouchPoints: 5 });
    vi.stubGlobal('matchMedia', (query: string) => ({
      matches: false,
      media: query,
      addEventListener: () => undefined,
      removeEventListener: () => undefined,
    }));
    viewport({ offsetTop: 0, pageTop: 0, scrollY: 0 });
    Object.assign(window.visualViewport!, { height: 844 });
    render(<><ViewportProbe /><Footer /></>);
    const composer = screen.getByRole('textbox', { name: 'Message' });
    const footer = screen.getByTestId('footer');

    act(() => composer.focus());
    Object.assign(window.visualViewport!, { height: 480 });
    act(() => listeners.get('resize')?.());
    expect(footer.style.getPropertyValue('--safe-bottom')).toBe(room);

    act(() => composer.blur());
    Object.assign(window.visualViewport!, { height: 844 });
    act(() => listeners.get('resize')?.());
    expect(footer.style.getPropertyValue('--safe-bottom')).toBe('env(safe-area-inset-bottom)');
  });
});

describe('Safari reveal scroll after the keyboard is up', () => {
  // Regression, device trace from the user report (paraphrased: entering the input
  // still jumps a little before it settles): Safari scrolled the page 172 px about
  // 200 ms after the keyboard, the shell followed one painted frame late, and a
  // reset at 350 ms left an empty band above the header for several frames.
  it('follows the scroll in the same event and does not undo it', () => {
    vi.useFakeTimers();
    vi.stubGlobal('navigator', { ...navigator, userAgent: 'Mozilla/5.0 (iPhone; CPU iPhone OS 18_7 like Mac OS X)', maxTouchPoints: 5 });
    vi.stubGlobal('matchMedia', (query: string) => ({
      matches: false,
      media: query,
      addEventListener: () => undefined,
      removeEventListener: () => undefined,
    }));
    const frames: FrameRequestCallback[] = [];
    vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) => frames.push(callback));
    const flush = () => frames.splice(0).forEach((callback) => callback(0));
    const scrollTo = vi.fn();
    vi.stubGlobal('scrollTo', scrollTo);
    viewport({ offsetTop: 0, pageTop: 0, scrollY: 0 });
    Object.assign(window.visualViewport!, { height: 474 });
    window.innerHeight = 796;
    render(<ViewportProbe />);
    const shell = screen.getByTestId('shell');
    const composer = screen.getByRole('textbox', { name: 'Message' });
    act(() => {
      composer.focus();
      flush();
    });
    expect(shell.style.height).toBe('474px');

    Object.assign(window.visualViewport!, { offsetTop: 172, pageTop: 172 });
    Object.defineProperty(window, 'scrollY', { configurable: true, value: 172 });
    act(() => window.dispatchEvent(new Event('scroll')));
    expect(shell.style.transform).toBe('translateY(172px)');

    act(() => {
      vi.advanceTimersByTime(400);
      flush();
    });
    expect(scrollTo).not.toHaveBeenCalled();
    expect(shell.style.transform).toBe('translateY(172px)');

    // Keyboard down: Safari zeroes `scrollY` first and keeps the stale `pageTop`
    // and visual height for about 500 ms. The header moved 172 px down meanwhile.
    act(() => {
      composer.blur();
      vi.advanceTimersByTime(0);
    });
    expect(shell.style.transform).toBe('');
    expect(shell.style.height).toBe('');
    Object.defineProperty(window, 'scrollY', { configurable: true, value: 0 });
    act(() => {
      window.dispatchEvent(new Event('scroll'));
      flush();
    });
    expect(shell.style.transform).toBe('');
    expect(shell.style.height).toBe('');
    vi.useRealTimers();
  });
});

describe('focusing a field in iOS Safari without a reveal pan', () => {
  // Regression, user report (paraphrased: the session header still moves down when
  // the keyboard opens): Safari pans the page to reveal a tapped field, and script
  // cannot follow the animated pan. The device trace showed pans up to 322 px.
  const iosSafari = () => {
    vi.useFakeTimers();
    vi.stubGlobal('requestAnimationFrame', (callback: FrameRequestCallback) => {
      callback(0);
      return 1;
    });
    vi.stubGlobal('navigator', { ...navigator, userAgent: 'Mozilla/5.0 (iPhone; CPU iPhone OS 18_7 like Mac OS X)', maxTouchPoints: 5 });
    vi.stubGlobal('matchMedia', (query: string) => ({
      matches: false,
      media: query,
      addEventListener: () => undefined,
      removeEventListener: () => undefined,
    }));
    // A real phone keeps `screen` fixed while Safari changes `innerHeight`.
    vi.spyOn(window.screen, 'width', 'get').mockReturnValue(390);
    vi.spyOn(window.screen, 'height', 'get').mockReturnValue(844);
    viewport({ offsetTop: 0, pageTop: 0, scrollY: 0 });
    Object.assign(window.visualViewport!, { height: 796 });
    window.innerHeight = 796;
    render(<ViewportProbe />);
    return screen.getByRole('textbox', { name: 'Message' });
  };
  const touch = (target: Element, type: 'touchstart' | 'touchend', y: number) => {
    const point = { clientX: 100, clientY: y, target } as unknown as Touch;
    const event = new TouchEvent(type, {
      bubbles: true,
      cancelable: true,
      touches: type === 'touchstart' ? [point] : [],
      changedTouches: [point],
    });
    target.dispatchEvent(event);
    return event;
  };

  const press = (target: Element) => {
    const event = new MouseEvent('mousedown', { bubbles: true, cancelable: true });
    target.dispatchEvent(event);
    return event;
  };

  // Regression, user report: the box jumped on a tap in a new session. Safari can send the
  // press of a tap without its `touchend`, and its own focus then scrolled the page.
  it('focuses a tapped field itself when the touchend is missing', () => {
    const composer = iosSafari();
    const focus = vi.spyOn(composer, 'focus');
    touch(composer, 'touchstart', 700);
    expect(press(composer).defaultPrevented).toBe(true);
    expect(focus).toHaveBeenCalledWith({ preventScroll: true });
    expect(document.activeElement).toBe(composer);
    // A press on the focused field places the caret.
    expect(press(composer).defaultPrevented).toBe(false);
    vi.useRealTimers();
  });

  it('ignores the late touchend of an earlier tap', () => {
    const composer = iosSafari();
    touch(composer, 'touchstart', 700);
    act(() => vi.advanceTimersByTime(3000));
    expect(touch(composer, 'touchend', 700).defaultPrevented).toBe(false);
    expect(document.activeElement).not.toBe(composer);
    vi.useRealTimers();
  });

  // The field moves up under the finger, so the press of the same tap lands beside it.
  it('keeps the focus when the press of the same tap lands outside the moved field', () => {
    const composer = iosSafari();
    touch(composer, 'touchstart', 700);
    touch(composer, 'touchend', 700);
    expect(press(document.body).defaultPrevented).toBe(true);
    act(() => vi.advanceTimersByTime(1000));
    expect(press(document.body).defaultPrevented).toBe(false);
    vi.useRealTimers();
  });

  // Regression, user report: after a tap on a message, the next tap on the box made it jump.
  it('moves the caret of a tap on plain text into the editor, without focus', () => {
    iosSafari();
    const editor = document.createElement('div');
    editor.setAttribute('contenteditable', 'true');
    editor.textContent = 'draft';
    const text = document.createElement('p');
    text.textContent = 'a message';
    document.body.append(text, editor);
    const selection = document.getSelection()!;
    const select = (from: number, to: number) => {
      selection.setBaseAndExtent(text.firstChild!, from, text.firstChild!, to);
      document.dispatchEvent(new Event('selectionchange'));
    };
    select(0, 4);
    expect(selection.toString()).toBe('a me');
    select(2, 2);
    expect(editor.contains(selection.anchorNode)).toBe(true);
    expect(selection.isCollapsed).toBe(true);
    expect(document.activeElement).toBe(document.body);
    text.remove();
    editor.remove();
    vi.useRealTimers();
  });

  it('focuses a tapped field itself, without a browser scroll', () => {
    const composer = iosSafari();
    const focus = vi.spyOn(composer, 'focus');
    touch(composer, 'touchstart', 700);
    const tap = touch(composer, 'touchend', 702);
    expect(tap.defaultPrevented).toBe(true);
    expect(focus).toHaveBeenCalledWith({ preventScroll: true });
    expect(document.activeElement).toBe(composer);

    // A tap on the focused field keeps the native caret placement.
    touch(composer, 'touchstart', 700);
    expect(touch(composer, 'touchend', 700).defaultPrevented).toBe(false);
    act(() => {
      composer.blur();
      vi.advanceTimersByTime(0);
    });

    // A drag that starts on the field is a scroll, not a tap.
    touch(composer, 'touchstart', 700);
    expect(touch(composer, 'touchend', 640).defaultPrevented).toBe(false);
    expect(document.activeElement).not.toBe(composer);
    vi.useRealTimers();
  });

  // Regression, user report: after a tap elsewhere the app stayed short, with an empty
  // band where the keyboard was. A window focus canceled the timer that ends the guess.
  it('takes the full height back when no keyboard comes, also after a window focus', () => {
    const composer = iosSafari();
    const shell = screen.getByTestId('shell');
    act(() => composer.focus());
    expect(shell.style.height).not.toBe('');
    act(() => {
      vi.advanceTimersByTime(300);
      window.dispatchEvent(new Event('focus'));
      vi.advanceTimersByTime(3000);
    });
    expect(document.activeElement).toBe(composer);
    expect(shell.style.height).toBe('');
    vi.useRealTimers();
  });

  // Regression, user report: the message box jumped on a paste. iOS hid the keyboard for a
  // moment while the draft kept focus, the app grew, and Safari then scrolled the page.
  it('keeps its height while the keyboard goes away for a moment and the field has focus', () => {
    const composer = iosSafari();
    const shell = screen.getByTestId('shell');
    const keyboard = (height: number) => act(() => {
      Object.assign(window.visualViewport!, { height });
      window.dispatchEvent(new Event('resize'));
    });
    act(() => composer.focus());
    keyboard(474);
    expect(shell.style.height).toBe('474px');
    act(() => { vi.advanceTimersByTime(2000); });

    keyboard(796);
    expect(shell.style.height).toBe('474px');
    act(() => { vi.advanceTimersByTime(950); });
    expect(shell.style.height).toBe('474px');
    keyboard(474);
    act(() => { vi.advanceTimersByTime(3000); });
    expect(shell.style.height).toBe('474px');

    // The keyboard stays away: the app takes the whole height.
    keyboard(796);
    act(() => { vi.advanceTimersByTime(3000); });
    expect(document.activeElement).toBe(composer);
    expect(shell.style.height).toBe('');
    vi.useRealTimers();
  });

  it('learns the whole keyboard while Safari shortens innerHeight', () => {
    const composer = iosSafari();
    const shell = screen.getByTestId('shell');
    act(() => composer.focus());

    // Safari also shortens `innerHeight` while the keys are up; the learned height
    // must still be the whole keyboard.
    Object.assign(window.visualViewport!, { height: 474 });
    window.innerHeight = 624;
    act(() => listeners.get('resize')?.());
    expect(shell.style.height).toBe('474px');

    act(() => {
      composer.blur();
      vi.advanceTimersByTime(0);
    });
    expect(shell.style.height).toBe('');

    Object.assign(window.visualViewport!, { height: 796 });
    window.innerHeight = 796;
    act(() => listeners.get('resize')?.());
    act(() => composer.focus());
    expect(shell.style.height).toBe('474px');
    vi.useRealTimers();
  });
});

it('keeps the footer still on search focus until the keyboard reports its height', () => {
  vi.stubGlobal('navigator', { ...navigator, userAgent: 'Mozilla/5.0 (iPhone; CPU iPhone OS 18_0 like Mac OS X)', maxTouchPoints: 5 });
  vi.stubGlobal('matchMedia', (query: string) => ({
    matches: false,
    media: query,
    addEventListener: () => undefined,
    removeEventListener: () => undefined,
  }));
  viewport({ offsetTop: 0, pageTop: 0, scrollY: 0 });
  Object.assign(window.visualViewport!, { height: 844 });
  render(<ViewportProbe />);
  const shell = screen.getByTestId('shell');
  act(() => screen.getByRole('searchbox').focus());
  expect(shell.style.height).toBe('');

  Object.assign(window.visualViewport!, { height: 480 });
  act(() => listeners.get('resize')?.());
  expect(shell.style.height).toBe('480px');
});

it('cancels the pending blur reset when the shell unmounts', () => {
  vi.useFakeTimers();
  try {
    vi.stubGlobal('navigator', { ...navigator, userAgent: 'Mozilla/5.0 (iPhone; CPU iPhone OS 18_0 like Mac OS X)', maxTouchPoints: 5 });
    vi.stubGlobal('matchMedia', (query: string) => ({
      matches: false,
      media: query,
      addEventListener: () => undefined,
      removeEventListener: () => undefined,
    }));
    viewport({ offsetTop: 0, pageTop: 0, scrollY: 0 });
    Object.assign(window.visualViewport!, { height: 844 });
    const { unmount } = render(<ViewportProbe />);
    const field = screen.getByLabelText('Message');
    field.focus();
    field.blur();
    unmount();
    expect(vi.getTimerCount()).toBe(0);
  } finally {
    vi.useRealTimers();
  }
});
