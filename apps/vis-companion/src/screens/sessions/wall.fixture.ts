import { vi } from 'vitest';
import { ALL_SPACES, type GatewayClient, type ProjectPage } from '../../lib/gateway';
import type { SpacePage } from '../../lib/wire.generated';

type Read<Page> = (...args: Parameters<GatewayClient['listProjectPage']>) => Promise<Page>;

/**
 * The gateway sends the wall of Spaces with the first page of the Spaces of a machine.
 * This gives that page of the fake `client` the wall that its `listSpaces` answers.
 */
export function withWall<Client extends {
  listProjectPage: unknown;
  listSpaces: unknown;
}>(client: Client): Client {
  const read = client.listProjectPage as Read<Partial<ProjectPage>>;
  const listProjectPage = vi.fn<Read<Partial<ProjectPage>>>(async (...args) => {
    const [root, , after, , signal, , view, bands] = args;
    const page = await read(...args);
    if (root !== ALL_SPACES || after || page.spacePage) return page;
    const wall = client.listSpaces as (...asked: Parameters<GatewayClient['listSpaces']>) => Promise<SpacePage>;
    return { ...page, spacePage: await wall(signal, view, bands) };
  });
  return Object.assign(client, { listProjectPage });
}
