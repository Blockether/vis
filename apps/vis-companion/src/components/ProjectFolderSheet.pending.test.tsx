// @vitest-environment jsdom
import { describe, expect, it, vi } from 'vitest';
import { render, screen, waitFor } from '@testing-library/react';
import { PENDING_RETRY_MS, ProjectFolderSheet } from './ProjectFolderSheet';
import type { GatewayClient } from '../lib/gateway';
import type { FsListing } from '../lib/wire.generated';

const HOME = '/Users/me';

function listing(isAllowed: boolean): FsListing {
  return {
    path: HOME,
    parent: '/Users',
    home: HOME,
    is_truncated: false,
    entries: [
      { name: 'code', path: `${HOME}/code`, entry_count: 3, is_repo: false },
      isAllowed
        ? { name: 'Desktop', path: `${HOME}/Desktop`, entry_count: 2, is_repo: false }
        : { name: 'Desktop', path: `${HOME}/Desktop`, entry_count: null, is_repo: false, access: 'pending' },
    ],
  };
}

// Regression: one folder that macOS held for a privacy prompt kept the sheet on
// "Reading folders..." with no word of why.
describe('ProjectFolderSheet pending folders', () => {
  it('names the folders that wait for macOS and reads again until they answer', { timeout: 10_000 }, async () => {
    const browse = vi.fn(async () => listing(browse.mock.calls.length > 1));
    render(
      <ProjectFolderSheet
        label="tower"
        mode="add"
        at={null}
        client={{ browse } as unknown as GatewayClient}
        startAt={null}
        knownRoots={new Set()}
        onCancel={vi.fn()}
        onChoose={vi.fn()}
      />,
    );
    expect(await screen.findByText('macOS asks for access on tower')).toBeVisible();
    expect(screen.getByText('waiting for macOS')).toBeVisible();
    expect(screen.getByRole('button', { name: /Desktop/ })).toBeDisabled();
    expect(screen.getByRole('button', { name: /code/ })).toBeEnabled();

    await waitFor(() => expect(screen.queryByText('macOS asks for access on tower')).toBeNull(), {
      timeout: PENDING_RETRY_MS + 2000,
    });
    expect(browse).toHaveBeenCalledTimes(2);
    expect(screen.getByRole('button', { name: /Desktop/ })).toBeEnabled();
  });
});
