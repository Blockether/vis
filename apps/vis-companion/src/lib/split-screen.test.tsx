// @vitest-environment jsdom
// Regression, user report ("opening a session still feels very slow"): the first
// session that a launch opened stood 330 ms on an empty sheet. `lazy` suspended
// although the warm-up had loaded the chunk, and React held that fallback.
import { act, render, screen } from '@testing-library/react';
import { Component, type ReactNode } from 'react';
import { createRoot } from 'react-dom/client';
import { describe, expect, it, vi } from 'vitest';

import { splitScreen } from './split-screen';

function Ready({ name }: { name: string }) {
  return <p>{name}</p>;
}

/** Let the pending chunk promises settle. */
const settle = () => act(async () => await new Promise((resolve) => setTimeout(resolve, 0)));

class Boundary extends Component<{ children: ReactNode }, { failed: boolean }> {
  state = { failed: false };
  static getDerivedStateFromError() {
    return { failed: true };
  }
  render() {
    return this.state.failed ? <p>chunk failed</p> : this.props.children;
  }
}

describe('splitScreen', () => {
  it('mounts a warmed screen in its first commit, without the fallback', async () => {
    const shown: string[] = [];
    function Fallback() {
      shown.push('fallback');
      return null;
    }
    const split = splitScreen(async () => Ready, <Fallback />);
    split.warm();
    await settle();

    render(<split.Screen name="session" />);

    expect(screen.getByText('session')).toBeTruthy();
    expect(shown).toEqual([]);
  });

  // Regression: a tap before the warm-up ended stood on the fallback for 300 ms after the
  // chunk was in, because React holds a Suspense fallback that it just showed.
  it('mounts the screen as soon as a late chunk is in', async () => {
    vi.stubGlobal('IS_REACT_ACT_ENVIRONMENT', false);
    vi.useFakeTimers({ toFake: ['setTimeout'] });
    let arrive: (screen: typeof Ready) => void = () => undefined;
    const split = splitScreen(() => new Promise<typeof Ready>((resolve) => { arrive = resolve; }), <p>waiting</p>);
    const box = document.createElement('div');
    const root = createRoot(box);
    const rest = async () => { for (let turn = 0; turn < 20; turn += 1) { await new Promise((done) => setImmediate(done)); } };
    try {
      root.render(<split.Screen name="session" />);
      await rest();
      expect(box.textContent).toBe('waiting');
      arrive(Ready);
      await rest();
      expect(box.textContent).toBe('session');
    } finally {
      root.unmount();
      vi.useRealTimers();
      vi.unstubAllGlobals();
    }
  });

  it('asks again for a chunk that failed at a mount', async () => {
    let attempts = 0;
    const split = splitScreen(async () => {
      attempts += 1;
      if (attempts === 1) throw new Error('chunk gone');
      return Ready;
    }, null);
    const first = render(
      <Boundary>
        <split.Screen name="session" />
      </Boundary>,
    );
    await settle();
    expect(screen.getByText('chunk failed')).toBeTruthy();
    first.unmount();

    render(
      <Boundary>
        <split.Screen name="session" />
      </Boundary>,
    );
    await settle();

    expect(screen.getByText('session')).toBeTruthy();
  });
});
