// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import { mockGateway, reply } from '../test-gateway';
import { pointing } from '../test-pointer';
import { GatewayClient } from '../lib/gateway';
import { SettingsDialog } from './SettingsScreen';
import type { GatewayConn } from '../lib/types';

const URL_A = 'http://10.0.0.5:7890';
const URL_B = 'http://10.0.0.6:7890';

/** A machine that has nothing to show. Its settings name a revision, which the client requires. */
const QUIET = {
  settings: { revision: 'quiet-1', groups: [] },
  router: { providers: [] },
  mcpServers: { servers: [] },
  automations: { automations: [] },
  capabilities: {},
  health: {},
};

/** A reachable gateway whose protocol floor excludes this app build. */
const incompatible = reply(426, {
  error: {
    type: 'incompatible_protocol',
    title: 'Update this client',
    message: 'The gateway speaks protocol 4 and no longer serves clients below protocol 4.',
  },
});

let gateway: ReturnType<typeof mockGateway>;

beforeEach(() => {
  gateway = mockGateway(QUIET);
});

afterEach(() => {
  cleanup();
  globalThis.localStorage?.clear();
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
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
  screen.getByText((_, node) => node?.tagName === 'P' && (node.textContent ?? '').startsWith('Settings /'));

describe('machine settings disclosures', () => {
  it.each(['dots', 'right click'])('offers removal via %s when the catalog fails', async (via) => {
    pointing('fine');
    gateway.answer({ settings: incompatible });
    const conn = { url: URL_A, label: 'localhost' };
    const remove = vi.fn(async () => {});
    render(<SettingsDialog gateways={[conn]} machineUrl={URL_A} onAddMachine={async () => {}}
      onRename={async () => {}} onRemoveMachine={remove} />);
    const machines = within(screen.getByRole('group', { name: 'Machines' }));
    await machines.findByRole('button', { name: 'Retry connection to localhost' });
    expect(machines.queryByText('General')).toBeNull();
    expect(machines.getByRole('button', { name: 'localhost' })).not.toHaveAttribute('aria-expanded');
    expect(screen.queryByText('Connection')).toBeNull();
    expect(band()).toHaveTextContent(/^Settings \/ localhost$/);
    await waitFor(() => expect(screen.queryByRole('button', { name: 'Rename localhost' })).toBeNull());
    const retry = machines.getByRole('button', { name: 'Retry connection to localhost' });
    expect(retry).not.toHaveTextContent('Settings unavailable');
    expect(retry).toHaveAttribute('title', expect.stringContaining('Settings unavailable'));
    if (via === 'dots') fireEvent.click(machines.getByRole('button', { name: 'Actions for localhost' }));
    else expect(fireEvent.contextMenu(retry, { clientX: 120, clientY: 100 })).toBe(false);
    const menu = screen.getByRole('dialog', { name: 'localhost actions' });
    fireEvent.click(within(menu).getByRole('button', { name: /Remove/ }));
    expect(machines.queryByRole('button', { name: 'Retry connection to localhost' })).toBeNull();
    expect(machines.getByRole('button', { name: 'Cancel' })).toBeVisible();
    expect(remove).not.toHaveBeenCalled();
    fireEvent.click(machines.getByRole('button', { name: 'Confirm removal' }));
    expect(remove).toHaveBeenCalledWith(conn);
  });

  it('restores sections after a successful catalog retry', async () => {
    gateway.answer({ settings: incompatible });
    const conn = { url: URL_A, label: 'localhost' };
    render(<SettingsDialog gateways={[conn]} machineUrl={URL_A} onAddMachine={async () => {}}
      onRename={async () => {}} />);
    const machines = within(screen.getByRole('group', { name: 'Machines' }));
    const retry = await machines.findByRole('button', { name: 'Retry connection to localhost' });
    gateway.answer(QUIET);
    fireEvent.click(retry);
    expect(await machines.findByRole('button', { name: 'Models' })).toBeVisible();
    await waitFor(() => expect(screen.queryByText(/gateway speaks protocol 4/i)).toBeNull());
  });

  it('toggles machine sections without leaving the current page', async () => {
    const automations = vi.spyOn(GatewayClient.prototype, 'automations');
    open([{ url: URL_A, token: 't', label: 'tower' }]);

    const nav = screen.getByRole('navigation', { name: 'Settings sections' });
    const machines = within(nav).getByRole('group', { name: 'Machines' });
    expect(machines).not.toHaveClass('px-(--layout-sm)');
    expect(within(machines).getByRole('heading', { name: 'Machines' }).nextElementSibling)
      .toBe(within(machines).getByRole('button', { name: 'Add machine' }));
    expect(within(machines).getByRole('heading', { name: 'Machines' })).toHaveClass('type-navigation-section');
    const app = within(nav).getByRole('button', { name: 'Application' });
    expect(app).toHaveClass('type-navigation-section');
    expect(within(nav).queryByRole('button', { name: 'General' })).toBeNull();
    const tower = within(machines).getByRole('button', { name: 'tower', expanded: false });
    expect(within(machines).queryByText('Models')).toBeNull();
    fireEvent.click(tower);
    expect(await within(machines).findByRole('button', { name: 'MCP servers' })).toBeVisible();
    expect(tower).toHaveAttribute('aria-expanded', 'true');
    expect(tower).toHaveClass('project-row-height', 'type-navigation-detail', 'gap-(--layout-gap)');
    expect(tower.querySelector('svg')).toHaveClass('size-(--vis-icon-row)');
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
    expect(back.querySelector('svg')).toHaveClass('size-(--vis-icon-action)');
    expect(tower.querySelector('svg:last-child')).toHaveClass('size-(--vis-icon-row)');
    expect(band()).toHaveTextContent('Settings / tower / Models');
  });

  it('keeps machine rows for navigation and renaming in General', async () => {
    const tower = { url: URL_A, token: 't', label: 'tower' };
    const laptop = { url: URL_B, token: 't', label: 'laptop' };
    const rename = vi.fn();
    render(<SettingsDialog gateways={[tower, laptop]} primaryUrl={URL_A}
      onRename={rename} onAddMachine={async () => {}} />);
    const nav = within(screen.getByRole('navigation'));
    expect(nav.queryByText('Manage')).toBeNull();
    expect(nav.queryByRole('button', { name: /^(Primary machine|Make primary|Forget) / })).toBeNull();
    expect(nav.queryByRole('button', { name: /Rename/ })).toBeNull();
    const main = within(screen.getByRole('main'));
    fireEvent.click(main.getByRole('button', { name: 'Rename tower' }));
    const input = main.getByRole('textbox', { name: 'Rename tower' });
    fireEvent.change(input, { target: { value: 'desktop' } });
    fireEvent.blur(input);
    expect(rename).toHaveBeenCalledWith(tower, 'desktop');
    expect(nav.getByRole('button', { name: 'laptop', expanded: false })).toBeVisible();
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
    gateway.answer({ router: { providers: [signedOut('oauth-plan', 'oauth'), signedOut('token-plan', 'api-key')] } });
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
    gateway.answer({ settings: incompatible });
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
    gateway.answer({
      settings: ({ query }) => 'ids' in query ? QUIET.settings : new Promise<Response>((resolve) => {
        refuse = () => resolve(incompatible.clone());
      }),
    });
    // A machine no earlier case has read, so no cached catalog paints first.
    const view = open([{ url: 'http://10.0.0.7:7890', token: 't', id: 'd41f7a9e03b2c5e8' }]);

    expect(await screen.findByRole('status', { name: 'Loading settings' })).toBeVisible();
    expect(screen.queryByText('Models')).toBeNull();
    expect(screen.queryByText('MCP servers')).toBeNull();

    await act(async () => refuse());
    await waitFor(() =>
      expect(screen.getAllByText(/gateway speaks protocol 4/i).length).toBeGreaterThan(0),
    );
    expect(screen.queryByText('Models')).toBeNull();
    expect(gateway.to('mcpServers')).toEqual([]);
    expect(gateway.to('automations')).toEqual([]);
    view.unmount();
  });

  it('hides offline machine General and keeps Application available', async () => {
    const laptop = { url: 'http://10.0.0.9:7891', label: 'laptop', alts: [URL_B] };
    globalThis.fetch = vi.fn<typeof fetch>().mockRejectedValue(new TypeError('Load failed'));
    render(<SettingsDialog gateways={[laptop]} machineUrl={laptop.url}
      onRename={vi.fn()} onSelectAddress={vi.fn()} onAddMachine={async () => {}} />);
    const nav = within(screen.getByRole('navigation'));
    await nav.findByRole('button', { name: 'Retry connection to laptop' });
    expect(nav.queryByRole('button', { name: 'laptop' })).toBeNull();
    expect(within(nav.getByRole('group', { name: 'Machines' })).queryByText('General')).toBeNull();
    expect(nav.getByRole('button', { name: 'Application' })).toHaveAttribute('aria-current', 'page');
    expect(screen.queryByRole('button', { name: 'Rename laptop' })).toBeNull();
    expect(screen.queryByRole('button', { name: 'Bind to another address' })).toBeNull();
  });

  it('retries an offline machine without fetching or expanding its settings', async () => {
    const conn = { url: 'http://10.0.0.5:7891', label: 'laptop' };
    const online = globalThis.fetch;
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

    fetcher.mockImplementation(online);
    await act(async () => answer(Response.json({})));
    const laptop = within(screen.getByRole('navigation')).getByRole('button', { name: 'laptop', expanded: false });
    expect(screen.queryByText('MCP servers')).toBeNull();
    fireEvent.click(laptop);
    expect(await screen.findByText('MCP servers')).toBeVisible();
    expect(screen.queryByRole('button', { name: 'Checking connection to laptop' })).toBeNull();
    view.unmount();
  });
});
