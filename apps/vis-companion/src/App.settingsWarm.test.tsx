// @vitest-environment jsdom
import { screen, waitFor } from '@testing-library/react';
import { expect, it } from 'vitest';

import { renderApp } from './app-harness';

it('does not warm unopened panels or duplicate the primary health read', async () => {
  const view = renderApp({ machines: [{ label: 'laptop' }, { label: 'buildbox' }] });
  try {
    await waitFor(() => expect(screen.getAllByText('laptop').length).toBeGreaterThan(0));
    const requests = view.requests.map((href) => new URL(href));
    expect(requests.filter(({ pathname }) => ['/v1/settings', '/v1/mcp/servers', '/v1/automations', '/v1/router'].includes(pathname))).toHaveLength(0);
    expect(requests.filter(({ origin, pathname }) => origin === view.conns[0]?.url && pathname === '/healthz')).toHaveLength(1);
  } finally {
    view.unmount();
    view.restore();
  }
});
