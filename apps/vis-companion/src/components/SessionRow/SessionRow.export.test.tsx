// @vitest-environment jsdom
import { render, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { describe, expect, it, vi } from 'vitest';

import { STORY_GATEWAYS, STORY_SESSION_ROW } from '@/test-data/gateway-data';
import { EMPTY_DRAFT_MESSAGE } from '@/lib/draft-messages';
import type { Session } from '@/lib/wire.generated';
import { SessionRow, type SessionRowCommands } from '@/components/SessionRow/SessionRow';

// The export of a session is a row action, in the same drawer as Fork and Delete. The pointer
// menu and the touch tray both read this list of actions.
describe('the export action of a session row', () => {
  const drawer = (session: Partial<Session>, extra: Partial<SessionRowCommands> = {}) => {
    const exportSession = vi.fn<NonNullable<SessionRowCommands['exportSession']>>();
    render(
      <SessionRow
        session={{ ...STORY_SESSION_ROW, ...session }}
        space={null}
        draft={EMPTY_DRAFT_MESSAGE}
        conn={STORY_GATEWAYS[0]}
        needle=""
        commands={{
          open: vi.fn(),
          rename: vi.fn(async () => {}),
          requestDelete: vi.fn(),
          toggleStar: vi.fn(),
          exportSession,
          ...extra,
        }}
        deletion={null}
      />,
    );
    return exportSession;
  };
  const actions = () =>
    within(screen.getByRole('group', { name: `${STORY_SESSION_ROW.title} actions` }));

  it('groups desktop actions and skips missing groups', async () => {
    drawer({ turn_count: 3 }, { fork: vi.fn(), chooseSpaces: vi.fn(), archive: vi.fn() });
    await userEvent.click(screen.getByRole('button', { name: `Actions for ${STORY_SESSION_ROW.title}` }));
    const menu = screen.getByRole('dialog');
    expect(menu.style.getPropertyValue('--menu-width')).toBe('216px');
    for (const item of within(menu).getAllByRole('button')) {
      expect(item.classList.contains('border-b')).toBe(false);
      expect(item.classList.contains('[&_svg]:size-(--icon-row)')).toBe(true);
    }
    const lines = screen.getAllByRole('separator');
    expect(lines.map((line) => line.nextElementSibling?.textContent)).toEqual(['Spaces…', 'Fork', 'Archive']);
  });

  it('keeps Delete separate when it is the only final action', async () => {
    drawer({ turn_count: 0 });
    await userEvent.click(screen.getByRole('button', { name: `Actions for ${STORY_SESSION_ROW.title}` }));
    expect(screen.getByRole('separator').nextElementSibling?.textContent).toBe('Delete');
  });

  it('asks for the formats of this session, under the control that the person pressed', async () => {
    const exportSession = drawer({ turn_count: 3 });
    const control = actions().getByRole('button', { name: 'Export' });
    await userEvent.click(control);
    expect(exportSession).toHaveBeenCalledOnce();
    const [session, conn, anchor] = exportSession.mock.calls[0];
    expect(session.id).toBe(STORY_SESSION_ROW.id);
    expect(conn).toBe(STORY_GATEWAYS[0]);
    expect(anchor).toBeInstanceOf(HTMLElement);
  });

  it('is absent for a session without turns', () => {
    drawer({ turn_count: 0 });
    expect(actions().queryByRole('button', { name: 'Export' })).toBeNull();
  });
});
