// @vitest-environment jsdom
import { screen, waitFor } from '@testing-library/react';
import { expect, it } from 'vitest';

import { renderApp } from './app-harness';

it('does not warm unopened panels or duplicate the primary health read', async () => {
  const view = renderApp({ machines: [{ label: 'laptop' }, { label: 'buildbox' }] });
  try {
    await waitFor(() => expect(screen.getAllByText('laptop').length).toBeGreaterThan(0));
    expect(view.requests.filter(({ route }) => ['settings', 'mcpServers', 'automations', 'router'].includes(route ?? ''))).toHaveLength(0);
    expect(view.requests.filter(({ origin, route }) => origin === view.conns[0]?.url && route === 'health')).toHaveLength(1);
  } finally {
    view.unmount();
    view.restore();
  }
});
