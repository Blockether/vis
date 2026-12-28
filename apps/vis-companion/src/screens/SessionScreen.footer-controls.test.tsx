// @vitest-environment jsdom
import { afterEach, describe, expect, it, vi } from 'vitest';
import { act, fireEvent, screen, waitFor, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';

import { mockGateway } from '../test-gateway';
import { pointing } from '../test-pointer';
import { GatewayClient } from '../lib/gateway';
import type { RouterProvider } from '../lib/wire.generated';
import { routerModel, routerProvider as providerRow } from '../test-wire';
import { renderSessionScreen, sessionFixture, subscriptionHub } from './session-screen-harness';

const astra = routerModel({
  name: 'gpt-6-astra',
  is_reasoning_effort_configurable: true,
  verbosity_style: 'openai-text',
});

function routerProvider(id: string, overrides: Partial<RouterProvider> = {}): RouterProvider {
  return providerRow({
    id,
    models: [astra.name],
    is_default: true,
    default_model: astra.name,
    model_details: [astra],
    ...overrides,
  });
}

function turnSubmitter() {
  let turn = 0;
  return vi.fn(
    (_sid: string, _request: string, _options?: { extraBody?: Record<string, unknown> }) =>
      Promise.resolve({ turn_id: `turn-${++turn}`, status: 'running' }),
  );
}

const toggle = (id: string, label: string, value: string, choices: string[]) => ({
  id,
  label,
  type: 'enum',
  value,
  choices,
});

afterEach(() => vi.unstubAllGlobals());

type User = ReturnType<typeof userEvent.setup>;
const SESSION_TARGET = { scope: 'session', target_id: 's1' };

/** Open the model picker; its foot holds the next-turn knobs. */
async function openPicker(user: User) {
  if (!screen.queryByRole('dialog', { name: 'Model' })) {
    await user.click(screen.getByRole('button', { name: 'Change provider and model' }));
  }
  return screen.getByRole('dialog', { name: 'Model' });
}

/** The knob group named `label` in the open picker, or null. */
function knob(label: string) {
  const dialog = screen.queryByRole('dialog', { name: 'Model' });
  return dialog ? within(dialog).queryByRole('group', { name: label }) : null;
}

/** The chosen value of a picker knob, or null when the knob is absent. */
function knobValue(label: string) {
  const group = knob(label);
  if (!group) return null;
  return within(group).getByRole('slider').getAttribute('aria-valuetext');
}

/** Drag the slider of a knob to `value`, as a finger does. */
async function pick(label: string, value: string) {
  const slider = await waitFor(() => within(knob(label)!).getByRole('slider'));
  const count = Number(slider.getAttribute('aria-valuemax')) + 1;
  vi.spyOn(slider, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 0, count * 10, 36));
  const centers = Array.from({ length: count }, (_, index) => index * 10 + 5);
  fireEvent.pointerDown(slider, { clientX: centers[0], button: 0, pointerId: 1 });
  const clientX = centers.find((x) => {
    fireEvent.pointerMove(slider, { clientX: x, pointerId: 1 });
    return slider.getAttribute('aria-valuetext') === value;
  });
  expect(clientX).toBeDefined();
  fireEvent.pointerUp(slider, { clientX, pointerId: 1 });
}

/** Move a slider with a key. */
async function slide(label: string, key: string) {
  const slider = await waitFor(() => within(knob(label)!).getByRole('slider'));
  fireEvent.keyDown(slider, { key });
}

// User report 2026-12-02: the header told the session runtime, which is not news to the user.
it('does not show the session runtime in the header', () => {
  const runtimeId = 'fixture';
  renderSessionScreen({ session: sessionFixture({ runtime_id: runtimeId }) });
  expect(screen.queryByText(/Runtime:/)).not.toBeInTheDocument();
  expect(screen.queryByText(runtimeId, { exact: false })).not.toBeInTheDocument();
});

// User report 2026-12-02: a new session showed one plain line instead of the Vis mark and its prompt.
it('shows the brand mark and the prompt in a new session', async () => {
  renderSessionScreen({ client: { transcript: () => Promise.resolve([]) } });
  expect(await screen.findByText("What's next?")).toBeInTheDocument();
});

it('names the project in the new-session prompt', async () => {
  renderSessionScreen({
    session: sessionFixture({ root: '/Users/ana/vis/' }),
    client: { transcript: () => Promise.resolve([]) },
  });
  const heading = await screen.findByRole('heading', { name: "What's next in vis?" });
  // User report: the project name is marked in the brand yellow.
  expect(heading.querySelector('[data-project-name]')).toHaveTextContent('vis');
  expect(heading.querySelector('[data-project-name]')).toHaveClass('decoration-brand-yellow');
});

describe('composer response controls', () => {

  // Regression: on iOS, the focused composer's native caret paints through the
  // model sheet when a new session opens its picker without dismissing focus.
  it('restores the draft selection after closing the model picker', async () => {
    pointing('fine');
    renderSessionScreen({ client: { onProviderLimits: () => () => {} } });
    const composer = screen.getByRole('textbox', { name: 'Message Vis' });
    const user = userEvent.setup();
    fireEvent.change(composer, { target: { value: 'some draft' } });
    composer.focus();
    document.getSelection()!.setBaseAndExtent(composer.firstChild!, 2, composer.firstChild!, 6);

    await user.click(screen.getByRole('button', { name: 'Change provider and model' }));

    expect(screen.getByRole('dialog', { name: 'Model' })).toBeInTheDocument();
    expect(document.activeElement).not.toBe(composer);
    await user.keyboard('{Escape}');
    expect(composer).toHaveFocus();
    expect(document.getSelection()?.toString()).toBe('me d');
  });

  // Regression, user report: on an iPhone the screen jumped after a pick. The draft took
  // focus outside the tap, so the app made room for a keyboard that did not come.
  it('does not focus the draft on a phone when the model picker closes', async () => {
    pointing('coarse');
    renderSessionScreen({ client: { onProviderLimits: () => () => {} } });
    const composer = screen.getByRole('textbox', { name: 'Message Vis' });
    const user = userEvent.setup();
    fireEvent.change(composer, { target: { value: 'some draft' } });
    composer.focus();
    const focused = vi.fn();
    composer.addEventListener('focus', focused);

    await user.click(screen.getByRole('button', { name: 'Change provider and model' }));
    await user.keyboard('{Escape}');

    expect(screen.queryByRole('dialog', { name: 'Model' })).toBeNull();
    expect(focused).not.toHaveBeenCalled();
    expect(composer).toHaveTextContent('some draft');
  });

  it('leaves the keyboard down when the picker opened outside the draft', async () => {
    renderSessionScreen({ client: { onProviderLimits: () => () => {} } });
    const user = userEvent.setup();
    await user.click(screen.getByRole('button', { name: 'Change provider and model' }));
    await user.keyboard('{Escape}');
    expect(screen.getByRole('textbox', { name: 'Message Vis' })).not.toHaveFocus();
  });

  // User report: the reasoning and speed chips crowded the composer.
  // Only the model shows there; its picker holds the next-turn knobs.
  it('shows only the model under the composer and the knobs in its picker', async () => {
    const user = userEvent.setup();
    const reasoning = toggle('reasoning_level', 'Reasoning effort', 'balanced', [
      'low',
      'balanced',
      'deep',
    ]);
    const verbosity = toggle('verbosity', 'Verbosity', 'low', ['low', 'medium', 'high']);
    const fast = { id: 'codex_fast_mode', label: 'Fast mode', type: 'boolean', enabled: false };
    const setSetting = vi.fn((id: string) =>
      Promise.resolve(id === 'verbosity' ? { ...verbosity, value: 'medium' } : fast),
    );
    const fleet = [routerProvider('openai-codex')];
    renderSessionScreen({
      client: {
        cachedDefaultModel: () => ({ provider: 'openai-codex', model: 'gpt-6-astra' }),
        defaultModel: () => Promise.resolve({ provider: 'openai-codex', model: 'gpt-6-astra' }),
        cachedRouter: () => fleet,
        router: () => Promise.resolve(fleet),
        cachedSetting: (id: string) =>
          id === 'reasoning_level' ? reasoning : id === 'verbosity' ? verbosity : id === 'codex_fast_mode' ? fast : null,
        setting: (id: string) =>
          Promise.resolve(
            id === 'reasoning_level' ? reasoning : id === 'verbosity' ? verbosity : id === 'codex_fast_mode' ? fast : null,
          ),
        setSetting,
      },
    });

    const dialog = await openPicker(user);
    await waitFor(() => expect(knobValue('Speed')).toBe('normal'));
    expect(knobValue('Reasoning effort')).toBe('balanced');
    expect(knobValue('Verbosity')).toBe('low');
    const order = within(dialog)
      .getAllByRole('group')
      .map((group) => group.getAttribute('aria-label'))
      .filter((name) => ['Reasoning effort', 'Verbosity', 'Speed'].includes(name ?? ''));
    expect(order).toEqual(['Reasoning effort', 'Speed', 'Verbosity']);
    expect(screen.queryByRole('button', { name: /^(reasoning effort|verbosity|speed) —/i })).toBeNull();

    await pick('Verbosity', 'medium');
    expect(setSetting).toHaveBeenCalledWith('verbosity', 'value', 'medium', SESSION_TARGET);
    await waitFor(() => expect(knobValue('Verbosity')).toBe('medium'));
  });

  // User request: with simplified thinking off, the picker offers the exact thinking levels, and
  // no second low-to-high row for the length of the answer.
  it('shows the exact levels without the answer length while simplified thinking is off', async () => {
    const user = userEvent.setup();
    const levels = ['low', 'medium', 'high', 'xhigh'];
    const settings: Record<string, unknown> = {
      reasoning_level: toggle('reasoning_level', 'Reasoning effort', 'balanced', ['quick', 'balanced', 'deep']),
      reasoning_effort: toggle('reasoning_effort', 'Thinking level', 'xhigh', levels),
      verbosity: toggle('verbosity', 'Verbosity', 'low', ['low', 'medium', 'high']),
      codex_fast_mode: { id: 'codex_fast_mode', label: 'Fast mode', type: 'boolean', enabled: false },
      simplified_thinking_modes: { id: 'simplified_thinking_modes', label: 'Simplified', type: 'boolean', enabled: false },
    };
    const fleet = [{ ...routerProvider('openai-codex'), model_details: [{ ...astra, reasoning_effort_options: levels }] }];
    renderSessionScreen({
      client: {
        cachedDefaultModel: () => ({ provider: 'openai-codex', model: 'gpt-6-astra' }),
        defaultModel: () => Promise.resolve({ provider: 'openai-codex', model: 'gpt-6-astra' }),
        cachedRouter: () => fleet,
        router: () => Promise.resolve(fleet),
        cachedSetting: (id: string) => settings[id] ?? null,
        setting: (id: string) => Promise.resolve(settings[id] ?? null),
      },
    });

    const dialog = await openPicker(user);
    await waitFor(() => expect(knobValue('Thinking level')).toBe('xhigh'));
    expect(within(dialog).getAllByRole('slider').map((slider) => slider.getAttribute('aria-label')))
      .toEqual(['Thinking level', 'Speed']);
  });

  it('picks Codex speed for this session', async () => {
    const user = userEvent.setup();
    const codex = { provider: 'openai-codex', model: 'gpt-6-astra' };
    let speed = toggle('codex_fast_mode', 'Speed', 'normal', ['normal', 'fast', 'ultrafast']);
    const setSetting = vi.fn(async (_id: string, _action: string, value: string) => {
      speed = { ...speed, value };
      return speed;
    });
    renderSessionScreen({
      client: {
        cachedSessionModel: () => codex,
        sessionModel: () => Promise.resolve(codex),
        cachedSetting: (id: string) => (id === speed.id ? speed : null),
        setting: (id: string) => Promise.resolve(id === speed.id ? speed : null),
        setSetting,
      },
    });

    await openPicker(user);
    for (const value of ['fast', 'ultrafast', 'normal']) {
      await pick('Speed', value);
      await waitFor(() => expect(knobValue('Speed')).toBe(value));
    }
    expect(setSetting).toHaveBeenCalledTimes(3);
    expect(setSetting).toHaveBeenLastCalledWith(speed.id, 'value', 'normal', SESSION_TARGET);
  });

  // A slider that waits for the gateway jumps back when the finger leaves it.
  it('shows a speed pick at once, and saves the last of three quick picks', async () => {
    const user = userEvent.setup();
    const codex = { provider: 'openai-codex', model: 'gpt-6-astra' };
    const speed = toggle('codex_fast_mode', 'Speed', 'normal', ['normal', 'fast', 'ultrafast']);
    const answers: (() => void)[] = [];
    const setSetting = vi.fn((_id: string, _action: string, value: string) =>
      new Promise((resolve) => { answers.push(() => resolve({ ...speed, value })); }));
    renderSessionScreen({
      client: {
        cachedSessionModel: () => codex,
        sessionModel: () => Promise.resolve(codex),
        cachedSetting: (id: string) => (id === speed.id ? speed : null),
        setting: (id: string) => Promise.resolve(id === speed.id ? speed : null),
        setSetting,
      },
    });
    await openPicker(user);
    for (const value of ['fast', 'normal', 'ultrafast']) {
      await pick('Speed', value);
      expect(knobValue('Speed')).toBe(value);
    }
    expect(setSetting).toHaveBeenCalledTimes(1);
    await act(async () => answers[0]!());
    expect(knobValue('Speed')).toBe('ultrafast');
    await act(async () => answers[1]!());
    expect(knobValue('Speed')).toBe('ultrafast');
    expect(setSetting.mock.calls.map(([, , value]) => value)).toEqual(['fast', 'ultrafast']);
  });

  it.each([
    ['codex_fast_mode', 'Speed', ['normal', 'fast', 'ultrafast']],
  ] as const)('keeps %s on a refusal and shows the gateway reply', async (id, label, choices) => {
    const user = userEvent.setup();
    const codex = { provider: 'openai-codex', model: 'gpt-6-astra' };
    const fleet = [routerProvider(codex.provider)];
    const setting = toggle(id, label, choices[0], [...choices]);
    let refuse!: (error: Error) => void;
    const refused = new Promise<never>((_, reject) => { refuse = reject; });
    let confirm!: (saved: typeof setting) => void;
    const confirmed = new Promise<typeof setting>((resolve) => { confirm = resolve; });
    const setSetting = vi.fn().mockReturnValueOnce(refused).mockReturnValueOnce(confirmed);
    renderSessionScreen({
      client: {
        cachedSessionModel: () => codex,
        sessionModel: () => Promise.resolve(codex),
        cachedRouter: () => fleet,
        router: () => Promise.resolve(fleet),
        cachedSetting: (key: string) => key === id ? setting : null,
        setting: (key: string) => Promise.resolve(key === id ? setting : null),
        setSetting,
      },
    });

    await openPicker(user);
    await pick(label, choices[1]);
    expect(setSetting).toHaveBeenCalledWith(id, 'value', choices[1], SESSION_TARGET);
    await act(async () => { refuse(new Error('Setting refused.')); });
    expect(knobValue(label)).toBe(choices[0]);
    expect(screen.getByText('Setting refused.')).toBeInTheDocument();

    await pick(label, choices[1]);
    await act(async () => { confirm({ ...setting, value: choices[2] }); });
    expect(knobValue(label)).toBe(choices[2]);
  });

  it('does not apply an old reply to another session', async () => {
    const user = userEvent.setup();
    const codex = { provider: 'openai-codex', model: 'gpt-6-astra' };
    const setting = toggle('codex_fast_mode', 'Speed', 'normal', ['normal', 'fast', 'ultrafast']);
    let confirm!: (saved: typeof setting) => void;
    const confirmed = new Promise<typeof setting>((resolve) => { confirm = resolve; });
    const view = renderSessionScreen({
      client: {
        cachedSessionModel: () => codex,
        sessionModel: () => Promise.resolve(codex),
        cachedSetting: (id: string) => id === setting.id ? setting : null,
        setting: (id: string) => Promise.resolve(id === setting.id ? setting : null),
        setSetting: () => confirmed,
      },
    });
    await openPicker(user);
    await pick('Speed', 'fast');

    view.rerenderSession('s2');
    await act(async () => { confirm({ ...setting, value: 'fast' }); });
    await openPicker(user);
    await waitFor(() => expect(knobValue('Speed')).toBe('normal'));
  });

  describe('a switch in the picker', () => {
    const fast = { id: 'codex_fast_mode', label: 'Fast mode', type: 'boolean', enabled: false };
    const fleet = [routerProvider('openai-codex')];
    const route = { provider: 'openai-codex', model: 'gpt-6-astra' };

    function renderWithSwitch(setSetting: unknown) {
      const setting = (id: string) => (id === 'codex_fast_mode' ? fast : null);
      const settingReads = vi.fn((id: string) => Promise.resolve(setting(id)));
      const view = renderSessionScreen({
        client: {
          cachedDefaultModel: () => route,
          defaultModel: () => Promise.resolve(route),
          cachedRouter: () => fleet,
          router: () => Promise.resolve(fleet),
          cachedSetting: setting,
          setting: settingReads,
          setSetting,
        },
      });
      return { settingReads, view };
    }

    it('does not show a late setting failure in the next session', async () => {
      const user = userEvent.setup();
      let fail!: (error: Error) => void;
      const { view } = renderWithSwitch(() => new Promise((_, reject) => { fail = reject; }));
      await openPicker(user);
      await pick('Speed', 'fast');
      view.rerenderSession('s2');
      await act(async () => fail(new Error('The store operation failed.')));
      expect(screen.queryByText('The store operation failed.')).not.toBeInTheDocument();
    });

    // Regression, user report: a switch was very slow. The word
    // waited for the gateway's answer.
    it('shows the new state before the gateway answers, and a failed write puts it back', async () => {
      const user = userEvent.setup();
      let fail: (reason: Error) => void = () => {};
      const setSetting = vi.fn(
        () =>
          new Promise((_resolve, reject) => {
            fail = reject;
          }),
      );
      renderWithSwitch(setSetting);

      await openPicker(user);
      await pick('Speed', 'fast');
      expect(knobValue('Speed')).toBe('fast');

      await act(async () => fail(new Error('Gateway refused the setting')));
      expect(knobValue('Speed')).toBe('normal');
      expect(await screen.findByText('Gateway refused the setting')).toBeInTheDocument();
    });

    it('clears the failed setting notice after a successful retry', async () => {
      const user = userEvent.setup();
      const save = vi.fn().mockRejectedValueOnce(new Error('Storage is full.'))
        .mockResolvedValue({ ...fast, enabled: true });
      renderWithSwitch(save);
      await openPicker(user);
      await pick('Speed', 'fast');
      expect(await screen.findByText('Storage is full.')).toBeInTheDocument();
      await pick('Speed', 'fast');
      await waitFor(() => expect(screen.queryByText('Storage is full.')).not.toBeInTheDocument());
    });

    it('lets the user dismiss a notice without retrying the write', async () => {
      const user = userEvent.setup();
      const save = vi.fn().mockRejectedValue(new Error('Storage is full.'));
      renderWithSwitch(save);
      await openPicker(user);
      await pick('Speed', 'fast');
      expect(await screen.findByText('Storage is full.')).toBeInTheDocument();
      await user.keyboard('{Escape}');
      await user.click(screen.getByRole('button', { name: 'Dismiss notice' }));
      expect(screen.queryByText('Storage is full.')).not.toBeInTheDocument();
      expect(save).toHaveBeenCalledTimes(1);
    });

    // Regression, user report: a switch was very slow. Each tap
    // also read every response control again, and each answer painted the whole screen.
    it('reads no control again after its own switch write', async () => {
      const user = userEvent.setup();
      const on = { ...fast, enabled: true };
      vi.stubGlobal(
        'fetch',
        vi.fn(async () => new Response(JSON.stringify(on), { headers: { 'Content-Type': 'application/json' } })),
      );
      const gateway = new GatewayClient({ url: 'http://gateway.example.com' });
      const { settingReads } = renderWithSwitch(gateway.setSetting.bind(gateway));
      await openPicker(user);
      await pick('Speed', 'fast');
      await waitFor(() => expect(knobValue('Speed')).toBe('fast'));
      settingReads.mockClear();

      await pick('Speed', 'normal');
      await act(async () => {});

      expect(settingReads).not.toHaveBeenCalled();
    });
  });

  // The picker lists quick, balanced and deep while simplified modes are on, and the
  // model's exact levels while they are off.
  describe('reasoning level list', () => {
    const ladder = ['none', 'minimal', 'low', 'medium', 'high', 'xhigh', 'max'];
    const exactModel = routerProvider('openai-codex', {
      model_details: [
        { ...astra, verbosity_style: null, reasoning_effort_options: ['low', 'medium', 'high', 'xhigh'] },
      ],
    });

    let settingReads = vi.fn((_id: string, _signal?: AbortSignal, _target?: unknown) =>
      Promise.resolve<unknown>(null),
    );

    function renderWithReasoning(simplifiedEnabled: boolean, setSetting: ReturnType<typeof vi.fn>) {
      const settings = new Map<string, unknown>([
        [
          'reasoning_level',
          toggle('reasoning_level', 'Reasoning effort', 'balanced', ['quick', 'balanced', 'deep']),
        ],
        ['reasoning_effort', toggle('reasoning_effort', 'Thinking level', 'max', ladder)],
        [
          'simplified_thinking_modes',
          {
            id: 'simplified_thinking_modes',
            label: 'Simplified thinking modes',
            type: 'boolean',
            enabled: simplifiedEnabled,
          },
        ],
      ]);
      const setting = (id: string) => settings.get(id) ?? null;
      settingReads = vi.fn((id: string, _signal?: AbortSignal, _target?: unknown) => Promise.resolve(setting(id)));
      const fleet = [exactModel];
      renderSessionScreen({
        client: {
          cachedDefaultModel: () => ({
            provider: 'openai-codex',
            model: 'gpt-6-astra',
          }),
          defaultModel: () => Promise.resolve({ provider: 'openai-codex', model: 'gpt-6-astra' }),
          cachedRouter: () => fleet,
          router: () => Promise.resolve(fleet),
          cachedSetting: setting,
          setting: settingReads,
          setSetting,
        },
      });
      return settings;
    }

    // Regression: Settings turned off simplified thinking modes, and the open session
    // kept its quick, balanced and deep cycle until it was reopened.
    it('lists the exact levels at once when Settings turns simplified thinking modes off', async () => {
      const user = userEvent.setup();
      const settings = renderWithReasoning(true, vi.fn());
      await openPicker(user);
      await waitFor(() => expect(knobValue('Reasoning effort')).toBe('balanced'));

      const off = {
        id: 'simplified_thinking_modes',
        label: 'Simplified thinking modes',
        type: 'boolean',
        enabled: false,
      };
      settings.set('simplified_thinking_modes', off);
      vi.stubGlobal(
        'fetch',
        vi.fn(async () => new Response(JSON.stringify(off), { headers: { 'Content-Type': 'application/json' } })),
      );
      try {
        // The Settings dialog writes through its own client for the same machine.
        await act(() => new GatewayClient({ url: 'http://gateway.example.com' }).setSetting(off.id, 'toggle'));
      } finally {
        vi.unstubAllGlobals();
      }

      await openPicker(user);
      await waitFor(() => expect(knobValue('Thinking level')).toBe('xhigh'));
    });

    it('reads simplified thinking modes from the gateway, not from the session', async () => {
      const user = userEvent.setup();
      renderWithReasoning(true, vi.fn());
      await openPicker(user);
      await waitFor(() => expect(knobValue('Reasoning effort')).toBe('balanced'));
      const reads = settingReads.mock.calls.filter(([id]) => id === 'simplified_thinking_modes');
      expect(reads.length).toBeGreaterThan(0);
      for (const [, , target] of reads) expect(target).toBeUndefined();
      const levels = settingReads.mock.calls.filter(([id]) => id === 'reasoning_level');
      expect(levels[0]?.[2]).toEqual(expect.objectContaining({ scope: 'session' }));
    });

    // User request: the lightest mode reads Light. Its saved value stays `quick`.
    it('shows the quick value as light, and saves quick', async () => {
      const user = userEvent.setup();
      const setSetting = vi.fn((id: string) =>
        Promise.resolve(toggle(id, 'Reasoning effort', 'quick', ['quick', 'balanced', 'deep'])),
      );
      renderWithReasoning(true, setSetting);

      await openPicker(user);
      await slide('Reasoning effort', 'Home');
      expect(setSetting).toHaveBeenCalledWith('reasoning_level', 'value', 'quick', SESSION_TARGET);
      await waitFor(() => expect(knobValue('Reasoning effort')).toBe('light'));
      expect(screen.queryByText(/quick/i)).toBeNull();
    });

    it('picks quick, balanced or deep while simplified thinking modes are on', async () => {
      const user = userEvent.setup();
      const setSetting = vi.fn((id: string) =>
        Promise.resolve(toggle(id, 'Reasoning effort', 'deep', ['quick', 'balanced', 'deep'])),
      );
      renderWithReasoning(true, setSetting);

      await openPicker(user);
      await slide('Reasoning effort', 'End');

      expect(setSetting).toHaveBeenCalledWith('reasoning_level', 'value', 'deep', SESSION_TARGET);
      await waitFor(() => expect(knobValue('Reasoning effort')).toBe('deep'));
    });

    // Three quick moves of the slider: the gateway must end on the last one.
    it('sends the first and the last of quick picks, in order', async () => {
      const user = userEvent.setup();
      const answers: (() => void)[] = [];
      const setSetting = vi.fn((id: string, _action: string, value: string) =>
        new Promise((resolve) => {
          answers.push(() => resolve(toggle(id, 'Thinking level', value, ladder)));
        }),
      );
      renderWithReasoning(false, setSetting);
      await openPicker(user);
      await waitFor(() => expect(knobValue('Thinking level')).toBe('xhigh'));
      for (const key of ['ArrowLeft', 'ArrowLeft', 'ArrowLeft']) await slide('Thinking level', key);
      expect(knobValue('Thinking level')).toBe('low');
      expect(setSetting).toHaveBeenCalledTimes(1);
      await act(async () => answers[0]!());
      expect(knobValue('Thinking level')).toBe('low');
      await act(async () => answers[1]!());
      expect(setSetting.mock.calls.map(([, , value]) => value)).toEqual(['high', 'low']);
      expect(knobValue('Thinking level')).toBe('low');
    });

    it('lists the exact levels of the model while simplified thinking modes are off', async () => {
      const user = userEvent.setup();
      const setSetting = vi.fn((id: string, _action: string, value: string) =>
        Promise.resolve(toggle(id, 'Thinking level', value, ladder)),
      );
      renderWithReasoning(false, setSetting);

      // The saved `max` is above every rung of this model: the next turn sends `xhigh`.
      await openPicker(user);
      await waitFor(() => expect(knobValue('Thinking level')).toBe('xhigh'));
      expect(within(knob('Thinking level')!).getByRole('slider')).toHaveAttribute('aria-valuemax', '3');
      await slide('Thinking level', 'Home');

      expect(setSetting).toHaveBeenCalledWith('reasoning_effort', 'value', 'low', SESSION_TARGET);
      await waitFor(() => expect(knobValue('Thinking level')).toBe('low'));
    });
  });
  // Regression, reported session b30f87ac-f20e-4d7f-9fd2-416788d10527:
  // Speed was encoded as an OpenAI-only request field before routing finished.
  it('leaves Codex speed to the gateway submission snapshot', async () => {
    const user = userEvent.setup();
    const fast = { id: 'codex_fast_mode', label: 'Fast mode', type: 'boolean', enabled: true };
    const submitTurn = vi.fn(
      (
        _sid: string,
        _request: string,
        _options?: {
          extraBody?: Record<string, unknown>;
          turnFeatures?: Record<string, boolean>;
        },
      ) => Promise.resolve({ turn_id: 'turn-1', status: 'running' }),
    );
    const codex = { provider: 'openai-codex', model: 'gpt-5.6' };

    renderSessionScreen({
      client: {
        cachedSessionModel: () => codex,
        sessionModel: () => Promise.resolve(codex),
        cachedSetting: (id: string) => (id === 'codex_fast_mode' ? fast : null),
        setting: (id: string) => Promise.resolve(id === 'codex_fast_mode' ? fast : null),
        submitTurn,
      },
    });

    await user.type(screen.getByRole('textbox', { name: 'Message Vis' }), 'hello');
    await user.click(screen.getByRole('button', { name: 'Send message' }));

    await waitFor(() => expect(submitTurn).toHaveBeenCalled());
    const options = submitTurn.mock.calls[0]?.[2];
    expect(options?.extraBody).toBeUndefined();
    expect(options?.turnFeatures).toBeUndefined();
  });

  // Picker knobs edit the session; cached UI values must not override submission snapshots.
  it.each(['custom-responses'])(
    'shows chosen Astra verbosity for %s without resending it on immediate or queued turns',
    async (provider) => {
      const user = userEvent.setup();
      const pref = { provider, model: 'gpt-6-astra' };
      let verbosity = toggle('verbosity', 'Verbosity', 'low', ['low', 'medium', 'high']);
      const submitTurn = turnSubmitter();
      const fleet = [routerProvider(provider)];
      renderSessionScreen({
        client: {
          cachedSessionModel: () => pref,
          sessionModel: () => Promise.resolve(pref),
          cachedRouter: () => fleet,
          router: () => Promise.resolve(fleet),
          cachedSetting: (id: string) => (id === 'verbosity' ? verbosity : null),
          setting: (id: string) => Promise.resolve(id === 'verbosity' ? verbosity : null),
          setSetting: vi.fn(async (_id: string, _action: string, value: string) => {
            verbosity = { ...verbosity, value };
            return verbosity;
          }),
          submitTurn,
        },
      });
      for (const [index, [level, next]] of [['low', 'medium'], ['medium', 'high'], ['high', 'low']].entries()) {
        await openPicker(user);
        await waitFor(() => expect(knobValue('Verbosity')).toBe(level));
        await pick('Verbosity', next!);
        await waitFor(() => expect(knobValue('Verbosity')).toBe(next));
        await user.keyboard('{Escape}');
        await user.type(screen.getByRole('textbox', { name: 'Message Vis' }), `answer ${index}`);
        await user.click(
          screen.getByRole('button', { name: index ? 'Queue message' : 'Send message' }),
        );
        await waitFor(() => expect(submitTurn).toHaveBeenCalledTimes(index + 1));
        expect(submitTurn.mock.calls[index]?.[2]?.extraBody).toBeUndefined();
      }
    },
  );

  it(
    'hides verbosity and omits its request field without the wire capability, even on Codex',
    async () => {
      const user = userEvent.setup();
      const pref = { provider: 'openai-codex', model: 'gpt-6-astra' };
      const verbosity = toggle('verbosity', 'Verbosity', 'high', ['low', 'medium', 'high']);
      const fleet = [
        routerProvider(pref.provider, {
          model_details: [{ ...astra, verbosity_style: null }],
        }),
      ];
      const submitTurn = turnSubmitter();
      renderSessionScreen({
        client: {
          cachedSessionModel: () => pref,
          sessionModel: () => Promise.resolve(pref),
          cachedRouter: () => fleet,
          router: () => Promise.resolve(fleet),
          cachedSetting: (id: string) => (id === 'verbosity' ? verbosity : null),
          setting: (id: string) => Promise.resolve(id === 'verbosity' ? verbosity : null),
          submitTurn,
        },
      });
      expect(screen.queryByRole('button', { name: /verbosity/i })).not.toBeInTheDocument();
      await user.type(screen.getByRole('textbox', { name: 'Message Vis' }), 'hello');
      await user.click(screen.getByRole('button', { name: 'Send message' }));
      await waitFor(() => expect(submitTurn).toHaveBeenCalledOnce());
      expect(submitTurn.mock.calls[0]?.[2]?.extraBody).toBeUndefined();
      expect(screen.queryByRole('button', { name: /verbosity/i })).not.toBeInTheDocument();
    },
  );

  it('never flashes the gateway route while a new session resolves its own model', async () => {
    const gateway = new GatewayClient({ url: 'http://fresh-model.example.com' });
    const fleet = [routerProvider('openrouter')];
    vi.spyOn(gateway, 'router').mockResolvedValue(fleet);
    await gateway.defaultModel();
    expect(gateway.cachedDefaultModel()?.provider).toBe('openrouter');
    const codex = { provider: 'openai-codex', model: 'gpt-6-astra' };
    renderSessionScreen({
      fresh: true,
      client: {
        cachedDefaultModel: gateway.cachedDefaultModel.bind(gateway),
        defaultModel: () => Promise.resolve(codex),
      },
    });
    const chip = () => screen.getByRole('button', { name: 'Change provider and model' });
    expect(chip()).not.toHaveAttribute('title', expect.stringContaining('openrouter'));
    await waitFor(() => expect(chip()).toHaveAttribute('title', 'openai-codex/gpt-6-astra'));
  });

  it('shows the model and the picker knobs without a settings read', async () => {
    const user = userEvent.setup();
    const gateway = new GatewayClient({ url: 'http://created-model.example.com' });
    const codex = { provider: 'openai-codex', model: 'gpt-6.3-astra' };
    const fetchMock = vi.fn().mockResolvedValue(Response.json({
      id: 'created', model_settings: { model: null, default: codex },
      response_controls: {
        detail: { name: codex.model, verbosity_style: 'openai-text' },
        settings: {
          reasoning_level: toggle('reasoning_level', 'Reasoning effort', 'balanced', ['quick', 'balanced', 'deep']),
          reasoning_effort: toggle('reasoning_effort', 'Thinking', 'medium', ['low', 'medium']),
          verbosity: toggle('verbosity', 'Verbosity', 'low', ['low', 'medium', 'high']),
          codex_fast_mode: toggle('codex_fast_mode', 'Speed', 'normal', ['normal', 'fast', 'ultrafast']),
          simplified_thinking_modes: { id: 'simplified_thinking_modes', type: 'boolean', enabled: true },
        },
      },
    }));
    vi.stubGlobal('fetch', fetchMock);
    const created = await gateway.createSession({});
    expect(fetchMock).toHaveBeenCalledOnce();
    const settingsItems = vi.fn(async () => ({}));
    renderSessionScreen({
      fresh: true,
      session: sessionFixture({ id: created.id }),
      client: {
        cachedCreationControls: gateway.cachedCreationControls.bind(gateway),
        settingsItems,
        cachedSessionModel: gateway.cachedSessionModel.bind(gateway),
        cachedDefaultModel: gateway.cachedDefaultModel.bind(gateway),
        defaultModel: () => Promise.resolve(codex),
      },
    });
    expect(screen.getByRole('button', { name: 'Change provider and model' }))
      .toHaveAttribute('title', 'openai-codex/gpt-6.3-astra');
    await openPicker(user);
    expect(knobValue('Reasoning effort')).toBe('balanced');
    expect(knobValue('Verbosity')).toBe('low');
    expect(knobValue('Speed')).toBe('normal');
    expect(settingsItems).not.toHaveBeenCalled();
  });

  // User report, session af4557e1-f87e-4f62-8328-9fd831ed807a: the chip named sol while the
  // gateway sent the turn to claude, because sol had run out of quota.
  it('reads the default model again after the router read and when a turn starts', async () => {
    const hub = subscriptionHub();
    const sol = { provider: 'openai-codex', model: 'gpt-6.2-sol' };
    const claude = { provider: 'anthropic-coding-plan', model: 'claude-sonnet-5-5' };
    const spare = { provider: 'openai', model: 'gpt-6.1-sol' };
    let routed = sol;
    let finishRouter: (rows: RouterProvider[]) => void = () => {};
    let routerReads = 0;
    const fleet = [routerProvider(sol.provider)];
    renderSessionScreen({
      client: {
        cachedDefaultModel: () => sol,
        defaultModel: () => Promise.resolve(routed),
        cachedRouter: () => fleet,
        router: () => new Promise<RouterProvider[]>((resolve) => {
          routerReads += 1;
          finishRouter = resolve;
        }),
      },
      subscriptions: hub,
    });
    const chip = () => screen.getByRole('button', { name: 'Change provider and model' });
    await waitFor(() => expect(chip()).toHaveAttribute('title', 'openai-codex/gpt-6.2-sol'));
    await act(async () => finishRouter(fleet));
    // A wake reads the router again, which refreshes limits: sol ran out, so the
    // gateway now routes to claude.
    routed = claude;
    act(() => window.dispatchEvent(new Event('online')));
    await waitFor(() => expect(routerReads).toBe(2));
    await act(async () => finishRouter(fleet));
    await waitFor(() => expect(chip()).toHaveAttribute('title', 'anthropic-coding-plan/claude-sonnet-5-5'));
    // A started turn shows the route the gateway picked for it.
    routed = spare;
    act(() => hub.emit({ type: 'turn.started', turn_id: 't1', request: 'hi' } as never));
    await waitFor(() => expect(chip()).toHaveAttribute('title', 'openai/gpt-6.1-sol'));
  });

  it('uses the session model, not the global default, and follows model changes', async () => {
    const user = userEvent.setup();
    const hub = subscriptionHub();
    const verbosity = toggle('verbosity', 'Verbosity', 'high', ['low', 'medium', 'high']);
    const defaultPref = { provider: 'openai-codex', model: 'gpt-6-astra' };
    const sessionPref = { provider: 'github-copilot', model: 'claude-opus-5' };
    const fleet = [
      routerProvider(defaultPref.provider),
      routerProvider(sessionPref.provider, {
        is_default: false,
        models: ['gpt-6-astra', 'claude-opus-5'],
        model_details: [
          astra,
          routerModel({ name: 'claude-opus-5', is_reasoning_effort_configurable: true }),
        ],
      }),
    ];
    const submitTurn = turnSubmitter();
    renderSessionScreen({
      client: {
        cachedSessionModel: () => sessionPref,
        sessionModel: () => Promise.resolve(sessionPref),
        noteSessionModel: (_sid: string, pref: unknown) => pref,
        cachedDefaultModel: () => defaultPref,
        defaultModel: () => Promise.resolve(defaultPref),
        cachedRouter: () => fleet,
        router: () => Promise.resolve(fleet),
        cachedSetting: (id: string) => (id === 'verbosity' ? verbosity : null),
        setting: (id: string) => Promise.resolve(id === 'verbosity' ? verbosity : null),
        submitTurn,
      },
      subscriptions: hub,
    });
    for (const [index, model] of ['claude-opus-5', 'gpt-6-astra', 'claude-opus-5'].entries()) {
      if (index) {
        act(() =>
          hub.emit({
            type: 'session.model_updated',
            provider: sessionPref.provider,
            model,
          } as never),
        );
      }
      await waitFor(() =>
        expect(screen.getByRole('button', { name: 'Change provider and model' })).toHaveAttribute(
          'title',
          `${sessionPref.provider}/${model}`,
        ),
      );
      const expected = model === 'gpt-6-astra' ? { text: { verbosity: 'high' } } : undefined;
      await openPicker(user);
      await waitFor(() => expect(knobValue('Verbosity') === 'high').toBe(Boolean(expected)));
      await user.keyboard('{Escape}');
      await user.type(screen.getByRole('textbox', { name: 'Message Vis' }), `answer ${index}`);
      await user.click(
        screen.getByRole('button', { name: index ? 'Queue message' : 'Send message' }),
      );
      await waitFor(() => expect(submitTurn).toHaveBeenCalledTimes(index + 1));
      expect(submitTurn.mock.calls[index]?.[2]?.extraBody).toBeUndefined();
    }
  });

  // Regression, session 75371ea8-06af-4853-9d13-1056672df5db: a failed
  // initial read left Astra's verbosity absent after the connection recovered.
  it.each([
    ['settings', 'reconnect'],
    ['router', 'wake'],
    ['settings', 'session switch'],
  ] as const)('recovers %s on %s through the real gateway client', async (failed, recovery) => {
    const user = userEvent.setup();
    const pref = { provider: 'github-copilot', model: 'gpt-6-astra' };
    const fleet = [routerProvider(pref.provider)];
    let verbosity = toggle('verbosity', 'Verbosity', 'low', ['low', 'medium', 'high']);
    let offline = true;
    const read = (route: typeof failed, answer: () => object) => () => {
      if (offline && route === failed) throw new TypeError('Network unavailable');
      return answer();
    };
    const http = mockGateway({
      router: read('router', () => ({ providers: fleet })),
      settings: read('settings', () => ({ items: { verbosity: { setting: verbosity } } })),
      setSetting: ({ body }) => {
        expect(body).toMatchObject({ id: 'verbosity', action: 'value' });
        verbosity = { ...verbosity, value: 'medium' };
        return verbosity;
      },
    });
    const gateway = new GatewayClient({ url: `http://gateway.example.com/${recovery}` });
    const submitTurn = turnSubmitter();
    let connectionState = false;
    const connectionListeners = new Set<(connected: boolean) => void>();
    const view = renderSessionScreen({
      client: {
        cachedSessionModel: () => pref,
        sessionModel: () => Promise.resolve(pref),
        cachedRouter: gateway.cachedRouter.bind(gateway),
        router: gateway.router.bind(gateway),
        defaultModel: gateway.defaultModel.bind(gateway),
        cachedSetting: gateway.cachedSetting.bind(gateway),
        settingsItems: gateway.settingsItems.bind(gateway),
        setSetting: gateway.setSetting.bind(gateway),
        submitTurn,
      },
      subscriptions: {
        subscribeConnection: (listener: (connected: boolean) => void) => {
          connectionListeners.add(listener);
          listener(connectionState);
          return () => connectionListeners.delete(listener);
        },
      },
    });
    const settingsReads = () => http.to('settings');
    await act(async () => {});
    if (failed !== 'settings') expect(settingsReads()).toHaveLength(1);
    const settingsBeforeRecovery = settingsReads().length;
    expect(http.to(failed)).not.toHaveLength(0);
    offline = false;
    act(() => {
      if (recovery === 'reconnect') {
        connectionState = true;
        for (const listener of [...connectionListeners]) listener(true);
      } else if (recovery === 'session switch') {
        view.rerenderSession('s2');
      } else {
        window.dispatchEvent(new Event('online'));
      }
    });
    await openPicker(user);
    await waitFor(() => expect(knobValue('Verbosity')).toBe('low'));
    if (recovery === 'wake') expect(settingsReads()).toHaveLength(settingsBeforeRecovery + 1);
    await pick('Verbosity', 'medium');
    await waitFor(() => expect(knobValue('Verbosity')).toBe('medium'));
    // A later failed refresh must retain the recovered, chosen value.
    gateway.invalidateRouter();
    offline = true;
    const attempts = http.to(failed).length;
    act(() => window.dispatchEvent(new Event('online')));
    await waitFor(() => expect(http.to(failed).length).toBeGreaterThan(attempts));
    await openPicker(user);
    expect(knobValue('Verbosity')).toBe('medium');
    await user.keyboard('{Escape}');
    await user.type(screen.getByRole('textbox', { name: 'Message Vis' }), 'hello');
    await user.click(screen.getByRole('button', { name: 'Send message' }));
    await waitFor(() => expect(submitTurn).toHaveBeenCalledOnce());
    expect(submitTurn.mock.calls[0]?.[2]?.extraBody).toBeUndefined();
  });

  // Regression, session e2a68329-6a26-4cc7-a9f2-8b91a318a65d: each session open read every
  // response control twice, once at mount and again when the event socket first connected.
  it('reads the controls again only after a dropped connection comes back', async () => {
    const user = userEvent.setup();
    const pref = { provider: 'github-copilot', model: 'gpt-6-astra' };
    const fleet = [routerProvider(pref.provider)];
    const verbosity = toggle('verbosity', 'Verbosity', 'low', ['low', 'medium', 'high']);
    const http = mockGateway({ router: { providers: fleet }, settings: { items: { verbosity: { setting: verbosity } } } });
    const gateway = new GatewayClient({ url: 'http://gateway.example.com/first-connect' });
    const verbosityReads = () => http.to('settings').length;
    const connectionListeners = new Set<(connected: boolean) => void>();
    const emit = (connected: boolean) =>
      act(() => {
        for (const listener of [...connectionListeners]) listener(connected);
      });
    renderSessionScreen({
      client: {
        cachedSessionModel: () => pref,
        sessionModel: () => Promise.resolve(pref),
        cachedRouter: gateway.cachedRouter.bind(gateway),
        router: gateway.router.bind(gateway),
        defaultModel: gateway.defaultModel.bind(gateway),
        cachedSetting: gateway.cachedSetting.bind(gateway),
        settingsItems: gateway.settingsItems.bind(gateway),
        setSetting: gateway.setSetting.bind(gateway),
        submitTurn: turnSubmitter(),
      },
      subscriptions: {
        subscribeConnection: (listener: (connected: boolean) => void) => {
          connectionListeners.add(listener);
          listener(false);
          return () => connectionListeners.delete(listener);
        },
      },
    });
    await openPicker(user);
    await waitFor(() => expect(knobValue('Verbosity')).toBe('low'));
    expect(verbosityReads()).toBe(1);
    emit(true);
    await act(async () => {});
    expect(verbosityReads()).toBe(1);
    emit(false);
    emit(true);
    await waitFor(() => expect(verbosityReads()).toBe(2));
  });

  // Regression, issue #311: a project `.vis/config.yml` overlay sets the session's own
  // default. The chip named the gateway default from `/v1/router` instead.
  it('names the default of the session project, not the gateway default', async () => {
    const own = { provider: 'openai-codex', model: 'gpt-6-luna' };
    const fleet = [
      routerProvider('anthropic-coding-plan', { default_model: 'claude-opus-5-5', models: ['claude-opus-5-5'] }),
      routerProvider('openai-codex', {
        is_default: false, models: ['gpt-6-astra', 'gpt-6-luna'],
        status: { is_authenticated: true, auth_state: 'verified' },
      }),
    ];
    mockGateway({
      router: { providers: fleet },
      session: ({ query }) => (query.include === 'model' ? { model_settings: { model: null, default: own } } : null),
    });
    const gateway = new GatewayClient({ url: 'http://gateway.example.com/session-default' });
    renderSessionScreen({
      client: {
        cachedSessionModel: () => null,
        sessionModel: () => Promise.resolve(null),
        cachedDefaultModel: gateway.cachedDefaultModel.bind(gateway),
        defaultModel: gateway.defaultModel.bind(gateway),
        cachedRouter: gateway.cachedRouter.bind(gateway),
        router: gateway.router.bind(gateway),
      },
    });
    const chip = await screen.findByRole('button', { name: 'Change provider and model' });
    await waitFor(() => expect(chip).toHaveAttribute('title', 'openai-codex/gpt-6-luna'));
    expect(chip).toHaveTextContent('GPT-6 Luna');
    // A reopened session paints its own default on the first frame.
    expect(gateway.cachedDefaultModel('s1')).toEqual(own);
    // Another session keeps its own default.
    expect(gateway.cachedDefaultModel('s2')).not.toEqual(own);
    // Reported: the picker did not mark the model in use when the session runs on the default.
    const picker = within(await openPicker(userEvent.setup()));
    const models = within(await picker.findByRole('list', { name: /models$/ }));
    expect(models.getByRole('button', { pressed: true })).toHaveTextContent('GPT-6 Luna');
  });
  it('enables verbosity when an uncached fleet arrives for the default model', async () => {
    const user = userEvent.setup();
    let resolveRouter!: (fleet: RouterProvider[]) => void;
    const router = new Promise<RouterProvider[]>((resolve) => {
      resolveRouter = resolve;
    });
    const pref = { provider: 'github-copilot', model: 'gpt-6-astra' };
    const verbosity = toggle('verbosity', 'Verbosity', 'high', ['low', 'medium', 'high']);
    renderSessionScreen({
      client: {
        cachedDefaultModel: () => pref,
        defaultModel: () => Promise.resolve(pref),
        router: () => router,
        cachedSetting: (id: string) => (id === 'verbosity' ? verbosity : null),
        setting: (id: string) => Promise.resolve(id === 'verbosity' ? verbosity : null),
      },
    });
    await openPicker(user);
    expect(knob('Verbosity')).toBeNull();
    await act(async () => {
      resolveRouter([routerProvider(pref.provider)]);
    });
    await waitFor(() => expect(knobValue('Verbosity')).toBe('high'));
  });
  it('does not let an initial model read overwrite a newer gateway model event', async () => {
    const user = userEvent.setup();
    let resolveSessionModel!: (pref: { provider: string; model: string }) => void;
    const sessionModel = vi.fn(
      () =>
        new Promise<{ provider: string; model: string }>((resolve) => {
          resolveSessionModel = resolve;
        }),
    );
    const hub = subscriptionHub();
    const noteSessionModel = vi.fn((_sid: string, pref: unknown) => pref);
    const fast = { id: 'codex_fast_mode', label: 'Fast mode', type: 'boolean', enabled: true };
    const codex = { provider: 'openai-codex', model: 'gpt-5.6' };

    renderSessionScreen({
      client: {
        cachedSessionModel: () => codex,
        sessionModel,
        noteSessionModel,
        cachedSetting: (id: string) => (id === 'codex_fast_mode' ? fast : null),
        setting: (id: string) => Promise.resolve(id === 'codex_fast_mode' ? fast : null),
      },
      subscriptions: hub,
    });

    await openPicker(user);
    await waitFor(() => expect(knobValue('Speed')).toBe('fast'));
    hub.emit({
      type: 'session.model_updated',
      provider: 'anthropic-coding-plan',
      model: 'claude-opus-5',
    } as never);
    await waitFor(() => expect(knob('Speed')).toBeNull());

    await act(async () => {
      resolveSessionModel(codex);
      await Promise.resolve();
    });
    expect(knob('Speed')).toBeNull();
  });
});

it('searches projects and changes the empty session in place', async () => {
  const session = sessionFixture({ root: '/work/vis', project_id: 'a' });
  const switchSessionProject = vi.fn(async () => ({ ...session, root: '/work/docs', project_id: 'b' }));
  renderSessionScreen({ session, client: {
    transcript: async () => [],
    listProjectCatalog: async () => ({ projects: [
      { id: 'a', name: 'vis', root: '/work/vis' },
      { id: 'b', name: 'docs', root: '/work/docs' },
    ] }),
    switchSessionProject,
  } });
  const user = userEvent.setup();
  await user.click(await screen.findByRole('button', { name: 'vis' }));
  const panel = within(screen.getByRole('dialog', { name: 'Switch project' }));
  expect(panel.getByRole('button', { name: 'vis' })).toHaveAttribute('aria-current', 'true');
  await user.type(panel.getByRole('searchbox'), 'DOC');
  expect(panel.queryByText('vis')).toBeNull();
  await user.click(panel.getByText('docs'));
  expect(switchSessionProject).toHaveBeenCalledWith(session.id, '/work/docs', 'b');
  expect(await screen.findByRole('button', { name: 'docs' })).toBeVisible();
});
