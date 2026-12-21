// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import { GatewayClient } from '../lib/gateway';
import { SettingsDialog } from './SettingsScreen';
import type { GatewayConn } from '../lib/types';

const URL_A = 'http://10.0.0.5:7890';
const URL_B = 'http://10.0.0.6:7890';

/**
 * A machine that answers every read with an empty body, so the bands can paint. Its
 * settings catalog still names a revision, because the client refuses one that does not.
 */
const quiet = (input?: RequestInfo | URL) =>
  Promise.resolve(
    new Response(
      JSON.stringify(
        input && new URL(String(input), URL_A).pathname === '/v1/settings'
          ? { revision: 'quiet-1', groups: [] }
          : {},
      ),
      {
        status: 200,
        headers: { 'Content-Type': 'application/json' },
      },
    ),
  );

/** A reachable gateway whose protocol floor excludes this app build. */
const incompatibleSettings = (input: RequestInfo | URL) => {
  const path = new URL(String(input), URL_A).pathname;
  if (path !== '/v1/settings') return quiet(input);
  return Promise.resolve(
    new Response(
      JSON.stringify({
        error: {
          type: 'incompatible_protocol',
          title: 'Update this client',
          message: 'The gateway speaks protocol 4 and no longer serves clients below protocol 4.',
        },
      }),
      { status: 426, headers: { 'Content-Type': 'application/json' } },
    ),
  );
};

let previousFetch: typeof fetch;

beforeEach(() => {
  previousFetch = globalThis.fetch;
  globalThis.fetch = vi.fn(quiet) as unknown as typeof fetch;
});

afterEach(() => {
  cleanup();
  globalThis.fetch = previousFetch;
  globalThis.localStorage?.clear();
  vi.restoreAllMocks();
});

const open = (gateways: GatewayConn[], providerMachineUrl?: string, providerId?: string) =>
  render(
    <SettingsDialog
      gateways={gateways}
      providerMachineUrl={providerMachineUrl}
      providerId={providerId}
      onAddMachine={async () => {}}
      onClose={() => {}}
    />,
  );

/** The dialog band: where in the settings the page is. */
const band = () =>
  screen.getByText((_, node) => node?.tagName === 'P' && /^Settings \//.test(node.textContent ?? ''));

describe('machine settings disclosures', () => {
  it('keeps the add target inside the narrow navigation and spaces both panes below the header', () => {
    open([{ url: URL_A, token: 't', label: 'tower' }]);
    const header = band().closest('header');
    expect(header).toHaveClass('pane-header-height', 'box-content', 'border-b');
    expect(header?.nextElementSibling).not.toHaveClass('border-t');
    const nav = screen.getByRole('navigation', { name: 'Settings sections' });
    const machines = within(nav).getByRole('group', { name: 'Machines' });
    const add = within(machines).getByRole('button', { name: 'Add machine' });
    expect(add).toHaveTextContent('Add machine');
    expect(within(machines).getAllByRole('button').at(-1)).toBe(add);
    expect(nav).toHaveClass('pt-(--layout-sm)');
    const content = nav.parentElement!.querySelector('main');
    expect(content).toHaveClass('settings-content', 'pt-(--layout-sm)', 'sm:border-l', 'sm:border-edge-strong');
    expect(content).not.toHaveClass('border-l');
  });

  it('toggles machine sections without leaving the current page', async () => {
    const automations = vi.spyOn(GatewayClient.prototype, 'automations');
    open([{ url: URL_A, token: 't', label: 'tower' }]);

    const nav = screen.getByRole('navigation', { name: 'Settings sections' });
    const machines = within(nav).getByRole('group', { name: 'Machines' });
    expect(machines).not.toHaveClass('px-(--layout-sm)');
    expect(within(machines).getByRole('button', { name: 'Add machine' }))
      .toHaveClass('session-row-height', 'type-navigation-detail', 'rail-list-row');
    expect(within(machines).getByRole('heading', { name: 'Machines' })).toHaveClass('type-navigation-section');
    const app = within(nav).getByRole('group', { name: 'Application' });
    expect(within(app).getByRole('button', { name: 'General' })).toHaveClass('session-row-height', 'type-navigation-detail');
    const tower = within(machines).getByRole('button', { name: 'tower', expanded: false });
    expect(within(machines).queryByText('Models')).toBeNull();
    fireEvent.click(tower);
    expect(await within(machines).findByRole('button', { name: 'MCP servers' })).toBeVisible();
    expect(tower).toHaveAttribute('aria-expanded', 'true');
    expect(tower).toHaveClass('project-row-height', 'type-navigation-detail', 'gap-(--layout-gap)');
    expect(tower.querySelector('svg')).toHaveClass('size-(--layout-icon)');
    expect(within(machines).getByRole('button', { name: 'Models' }).closest('.settings-expanded')).toBeInTheDocument();
    expect(within(machines).getByRole('button', { name: 'Models' })).toHaveClass('session-row-height', 'type-navigation-detail');
    expect(band()).toHaveTextContent('Settings / tower / General');
    expect(automations).not.toHaveBeenCalled();
    expect(screen.queryByText('Extensions')).toBeNull();
    fireEvent.click(tower);
    expect(within(machines).queryByText('Models')).toBeNull();
    expect(band()).toHaveTextContent('Settings / tower / General');
    fireEvent.click(tower);
    const models = await within(machines).findByRole('button', { name: 'Models' });
    expect(models.querySelector('svg')).toHaveClass('lucide-pin');
    fireEvent.click(models);
    expect(band()).toHaveClass('rhythm-row');
    expect(within(band()).getByText('tower')).toHaveClass('truncate');
    const back = screen.getByRole('button', { name: 'All settings' });
    expect(back.querySelector('svg')).toHaveClass('size-3.5');
    expect(tower.querySelector('svg:last-child')).toHaveClass('size-3.5');
    expect(band()).toHaveTextContent('Settings / tower / Models');
  });

  it('manages each machine from its collapsed row without changing pages', async () => {
    const tower = { url: URL_A, token: 't', label: 'tower' };
    const laptop = { url: URL_B, token: 't', label: 'laptop' };
    const remove = vi.fn();
    const primary = vi.fn();
    const rename = vi.fn();
    render(<SettingsDialog gateways={[tower, laptop]} primaryUrl={URL_A} onMakePrimary={primary}
      onRename={rename} onRemove={remove} onAddMachine={async () => {}} />);
    const nav = within(screen.getByRole('navigation'));
    expect(nav.queryByText('Manage')).toBeNull();
    const pinned = nav.getByRole('button', { name: 'Primary machine tower' });
    expect(pinned).toBeDisabled();
    expect(pinned).toHaveClass('icon-control');
    expect(pinned.querySelector('svg')).toHaveClass('lucide-pin');
    fireEvent.click(nav.getByRole('button', { name: 'Make primary laptop' }));
    expect(primary).toHaveBeenCalledWith(laptop);
    expect(nav.queryByRole('button', { name: /Rename/ })).toBeNull();
    const main = within(screen.getByRole('main'));
    fireEvent.click(main.getByRole('button', { name: 'Rename tower' }));
    const input = main.getByRole('textbox', { name: 'Rename tower' });
    fireEvent.change(input, { target: { value: 'desktop' } });
    fireEvent.blur(input);
    expect(rename).toHaveBeenCalledWith(tower, 'desktop');
    expect(nav.getByRole('button', { name: 'laptop', expanded: false })).toBeVisible();
    fireEvent.click(nav.getByRole('button', { name: 'Forget laptop' }));
    expect(remove).not.toHaveBeenCalled();
    fireEvent.click(nav.getByRole('button', { name: 'Yes, forget' }));
    expect(remove).toHaveBeenCalledWith(laptop);
    expect(band()).toHaveTextContent('Settings / tower / General');
  });

  it('shows General options directly below the breadcrumb', async () => {
    globalThis.fetch = vi.fn(async (input: RequestInfo | URL) =>
      new URL(String(input), URL_A).pathname === '/v1/settings'
        ? Response.json({ revision: 'general', groups: [{ id: 'general', title: 'General', toggles: [
            { id: 'auto_compress', label: 'Auto compress', type: 'boolean', enabled: true },
          ] }] })
        : quiet(input));
    open([{ url: URL_A, token: 't', label: 'tower' }]);
    const main = within(screen.getByRole('main'));
    expect(await main.findByRole('switch', { name: 'Auto compress: on' })).toBeVisible();
    expect(main.queryByRole('heading', { name: 'General' })).toBeNull();
    expect(main.queryByRole('button', { name: /Hide General|Show General/ })).toBeNull();
    expect(band()).toHaveTextContent('Settings / tower / General');
  });

  // Reported over the settings dialog: a band scrolled the machine row out of view,
  // so General no longer said whose settings it showed. The band names it now.
  it('names the chosen machine in the band', async () => {
    const view = open([
      { url: URL_A, token: 't', label: 'tower' },
      { url: URL_B, token: 't', label: 'laptop' },
    ]);

    await waitFor(() => expect(band()).toHaveTextContent(/^Settings \/ tower \/ General$/));
    const machines = within(screen.getByRole('navigation', { name: 'Settings sections' })).getByRole('group', { name: 'Machines' });
    fireEvent.click(within(machines).getByRole('button', { name: 'laptop' }));
    const general = await within(machines).findByRole('button', { name: 'General' });
    expect(band()).toHaveTextContent('Settings / tower / General');
    fireEvent.click(general);
    await waitFor(() => expect(band()).toHaveTextContent(/^Settings \/ laptop \/ General$/));
    view.unmount();
  });

  it('opens the requested machine directly at its provider settings', async () => {
    const view = open(
      [
        { url: URL_A, token: 't', id: 'be2c15686eaef0f4', label: 'tower' },
        { url: URL_B, token: 't', id: 'cad6247b600f9bbc', label: 'laptop' },
      ],
      URL_B,
    );

    expect(screen.getByRole('button', { name: 'laptop', expanded: true })).toBeVisible();
    await waitFor(() => expect(band()).toHaveTextContent(/^Settings \/ laptop \/ Models$/));
    view.unmount();
  });

  // Regression, issue #406: a provider's Sign in button in the model picker opened
  // generic machine settings, so the user had to find that provider again.
  it('focuses the provider whose Sign in button opened the settings', async () => {
    const URL_C = 'http://10.0.0.9:7890';
    const signedOut = (id: string, auth_kind: 'api-key' | 'oauth') => ({
      id,
      label: id.toUpperCase(),
      is_managed: false,
      auth_kind,
      models: ['m1'],
      is_default: false,
      default_model: null,
      is_fallback: false,
      fallback_model: null,
      status: { is_authenticated: false, auth_state: 'unverified' },
    });
    globalThis.fetch = vi.fn((input?: RequestInfo | URL) =>
      input && new URL(String(input), URL_C).pathname === '/v1/router'
        ? Promise.resolve(
            new Response(
              JSON.stringify({ providers: [signedOut('oauth-plan', 'oauth'), signedOut('token-plan', 'api-key')] }),
              { status: 200, headers: { 'Content-Type': 'application/json' } },
            ),
          )
        : quiet(input),
    ) as unknown as typeof fetch;
    const view = open([{ url: URL_C, token: 't', id: 'de2c15686eaef0f4' }], URL_C, 'token-plan');

    const token = await screen.findByRole('button', { name: /^TOKEN-PLAN/ });
    const oauth = screen.getByRole('button', { name: /^OAUTH-PLAN/ });
    await waitFor(() => expect(document.activeElement).toBe(token));
    expect(token).toHaveAttribute('aria-current', 'true');
    expect(oauth).not.toHaveAttribute('aria-current');
    view.unmount();
  });
  // Regression, issue #ea166d2d-d22f-4a89-b117-d058641b7422: a protocol refusal
  // proves the machine answered, so no unreachable-machine panel may follow it.
  it('does not call a protocol-incompatible machine unreachable', async () => {
    globalThis.fetch = vi.fn(incompatibleSettings) as unknown as typeof fetch;
    const view = open([{ url: URL_A, token: 't', id: 'be2c15686eaef0f4' }]);

    await waitFor(() =>
      expect(screen.getAllByText(/gateway speaks protocol 4/i).length).toBeGreaterThan(0),
    );
    expect(screen.queryByText('Machine unreachable')).toBeNull();
    expect(screen.queryByRole('button', { name: 'Retry' })).toBeNull();
    view.unmount();
  });
  // Regression: on a phone the settings sheet is as tall as its content. The sections
  // painted before the catalog answered, so a refusal shrank the sheet from full height.
  it('mounts no settings section before the machine answers with its catalog', async () => {
    let refuse!: () => void;
    const fetcher = vi.fn((input: RequestInfo | URL) => {
      const url = new URL(String(input), URL_A);
      if (url.pathname !== '/v1/settings' || url.searchParams.has('ids')) return quiet(input);
      return new Promise<Response>((resolve) => {
        refuse = () => void incompatibleSettings(input).then(resolve);
      });
    });
    globalThis.fetch = fetcher as unknown as typeof fetch;
    // A machine no earlier case has read, so no cached catalog paints first.
    const view = open([{ url: 'http://10.0.0.7:7890', token: 't', id: 'd41f7a9e03b2c5e8' }]);

    expect(await screen.findByRole('status', { name: 'Loading settings' }, { timeout: 2000 })).toBeVisible();
    expect(screen.queryByText('Models')).toBeNull();
    expect(screen.queryByText('MCP servers')).toBeNull();

    await act(async () => refuse());
    await waitFor(() =>
      expect(screen.getAllByText(/gateway speaks protocol 4/i).length).toBeGreaterThan(0),
    );
    expect(screen.queryByText('Models')).toBeNull();
    const paths = fetcher.mock.calls.map(([input]) => new URL(String(input), URL_A).pathname);
    expect(paths).not.toContain('/v1/mcp/servers');
    expect(paths).not.toContain('/v1/automations');
    view.unmount();
  });
  it('keeps offline actions in one row when opened directly on a machine', async () => {
    const laptop = { url: 'http://10.0.0.8:7891', label: 'laptop' };
    globalThis.fetch = vi.fn<typeof fetch>().mockRejectedValue(new TypeError('Load failed'));
    const remove = vi.fn();
    render(<SettingsDialog gateways={[laptop]} machineUrl={laptop.url}
      onRemove={remove} onAddMachine={async () => {}} />);
    const nav = screen.getByRole('navigation');
    const retry = await within(nav).findByRole('button', { name: 'Retry connection to laptop' });
    expect(screen.getAllByRole('button', { name: 'Retry connection to laptop' })).toHaveLength(1);
    expect(retry.parentElement).toContainElement(within(nav).getByRole('button', { name: 'Forget laptop' }));
    expect(screen.queryByText('Manage')).toBeNull();
    expect(remove).not.toHaveBeenCalled();
  });

  it('offers local name and address in General even when the machine is offline', async () => {
    const laptop = { url: 'http://10.0.0.9:7891', label: 'laptop', alts: [URL_B] };
    globalThis.fetch = vi.fn<typeof fetch>().mockRejectedValue(new TypeError('Load failed'));
    render(<SettingsDialog gateways={[laptop]} onRename={vi.fn()} onSelectAddress={vi.fn()} onAddMachine={async () => {}} />);
    const nav = within(screen.getByRole('navigation'));
    await nav.findByRole('button', { name: 'Retry connection to laptop' });
    expect(nav.queryByRole('button', { name: /Bind to another address|Rename/ })).toBeNull();
    fireEvent.click(nav.getByRole('button', { name: 'laptop' }));
    fireEvent.click(within(nav.getByRole('group', { name: 'Machines' })).getByText('General'));
    const main = within(screen.getByRole('main'));
    expect(main.getByRole('button', { name: 'Rename laptop' })).toBeVisible();
    fireEvent.click(main.getByRole('button', { name: 'Bind to another address' }));
    expect(await screen.findByText('10.0.0.6:7890')).toBeVisible();
  });

  it('retries an offline machine without fetching or expanding its settings', async () => {
    const conn = { url: 'http://10.0.0.5:7891', label: 'laptop' };
    const fetcher = vi.fn<typeof fetch>().mockRejectedValue(new TypeError('Load failed'));
    globalThis.fetch = fetcher;
    const view = open([conn]);
    const retry = await screen.findByRole('button', { name: 'Retry connection to laptop' });
    expect(screen.getByRole('navigation')).toContainElement(retry);
    expect(retry).toHaveTextContent('Offline');
    expect(screen.queryByText('Manage')).toBeNull();
    expect(retry).not.toHaveAttribute('aria-expanded');
    expect(screen.queryByText('Machine unreachable')).toBeNull();
    expect(screen.queryByRole('button', { name: 'Retry' })).toBeNull();
    expect(screen.queryByText('MCP servers')).toBeNull();

    let answer!: (response: Response) => void;
    fetcher.mockImplementationOnce(
      () =>
        new Promise<Response>((resolve) => {
          answer = resolve;
        }),
    );
    fireEvent.click(retry);
    const checking = screen.getByRole('button', { name: 'Checking connection to laptop' });
    expect(checking).toHaveAttribute('aria-busy', 'true');
    fireEvent.click(checking);
    expect(fetcher).toHaveBeenCalledTimes(2);
    expect(screen.queryByText('MCP servers')).toBeNull();

    fetcher.mockImplementation(quiet);
    await act(async () => answer(await quiet()));
    const laptop = within(screen.getByRole('navigation')).getByRole('button', { name: 'laptop', expanded: false });
    expect(screen.queryByText('MCP servers')).toBeNull();
    fireEvent.click(laptop);
    expect(await screen.findByText('MCP servers')).toBeVisible();
    expect(screen.queryByRole('button', { name: 'Checking connection to laptop' })).toBeNull();
    view.unmount();
  });
});
