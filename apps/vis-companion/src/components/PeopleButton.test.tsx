// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';

const openPeople = vi.hoisted(() => vi.fn());
const pinned = vi.hoisted(() => vi.fn());
vi.mock('../lib/identity-attach', () => ({ openPeople }));
vi.mock('../lib/identity-client', () => ({ pinnedGateway: pinned }));
import { PeopleButton } from './PeopleButton';

afterEach(() => { cleanup(); vi.resetAllMocks(); });

it('opens the people of the gateway behind this page', () => {
  pinned.mockReturnValue(new Uint8Array(32));
  render(<PeopleButton url={`${location.origin}/`} />);
  fireEvent.click(screen.getByRole('button', { name: 'People' }));
  expect(openPeople).toHaveBeenCalledOnce();
});

it('stays hidden for another machine and in a browser without an identity', () => {
  pinned.mockReturnValue(new Uint8Array(32));
  render(<PeopleButton url="https://other.example" />);
  pinned.mockReturnValue(null);
  render(<PeopleButton url={location.origin} />);
  expect(screen.queryByRole('button')).toBeNull();
});
