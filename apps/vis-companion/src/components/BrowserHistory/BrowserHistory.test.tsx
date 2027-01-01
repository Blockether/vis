// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { useBrowserHistory } from '@/lib/browser-history';
import { BrowserHistory } from './BrowserHistory';

function Panel({ scope }: { scope: string }) {
  const recent = useBrowserHistory(scope);
  return <BrowserHistory recent={recent} open={recent.visit} />;
}

afterEach(() => {
  cleanup();
  vi.useRealTimers();
});

it('keeps older visits, merges same-day repeats and removes only selected matches', () => {
  vi.useFakeTimers();
  vi.setSystemTime(new Date(2026, 11, 29, 10, 30));
  const url = 'https://example.org/article';
  localStorage.setItem('vis.browserHistory.dates', JSON.stringify([
    { url, visitedAt: +new Date(2026, 11, 28, 22) }, 'https://other.example/', 'https://example.org/?token=hidden',
  ]));
  render(<Panel scope="dates" />);
  expect(screen.getByText(/^Yesterday/)).toBeVisible();
  expect(screen.getByText('Earlier')).toBeVisible();
  expect(screen.queryByText(/hidden/)).toBeNull();
  fireEvent.click(screen.getByText(url));
  fireEvent.click(screen.getAllByText(url)[0]);
  expect(screen.getByText(/^Today/)).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'Search history' }));
  fireEvent.change(screen.getByRole('searchbox', { name: 'Search history' }), { target: { value: 'ARTICLE' } });
  expect(screen.getAllByRole('checkbox')).toHaveLength(2);
  fireEvent.click(screen.getAllByRole('checkbox')[0]);
  fireEvent.click(screen.getByText('Delete'));
  fireEvent.click(screen.getByText('Delete'));
  expect(screen.queryByText(/^Today/)).toBeNull();
  expect(screen.getByText(/^Yesterday/)).toBeVisible();
  expect(JSON.parse(localStorage.getItem('vis.browserHistory.dates')!)).toHaveLength(2);
});

it('groups visits by host and searches for more visits from one site', () => {
  localStorage.setItem('vis.browserHistory.groups', JSON.stringify(['https://a.example/one', 'https://b.example/', 'https://a.example/two']));
  render(<Panel scope="groups" />);
  fireEvent.click(screen.getByText('By date'));
  fireEvent.click(screen.getByRole('menuitemradio', { name: 'By site' }));
  expect(screen.getByRole('heading', { name: 'a.example' })).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'More actions for https://a.example/one' }));
  for (const name of ['More from this site', 'Remove from history']) {
    const item = screen.getByRole('menuitem', { name });
    expect(item.querySelector('svg')).toBeVisible();
  }
  fireEvent.click(screen.getByRole('menuitem', { name: 'More from this site' }));
  expect(screen.getAllByRole('checkbox')).toHaveLength(2);
  fireEvent.keyDown(screen.getByRole('searchbox'), { key: 'Escape' });
  expect(screen.queryByRole('searchbox')).toBeNull();
  expect(screen.getAllByRole('checkbox')).toHaveLength(3);
});

it('uses the saved title and icon, then tries the site icon before falling back to the globe', () => {
  const url = 'https://news.example/world';
  localStorage.setItem('vis.browserHistory.art', JSON.stringify([{
    url, visitedAt: 1234, title: 'World news', icon: 'https://news.example/assets/site.png',
  }]));
  render(<Panel scope="art" />);
  const link = screen.getByText('World news').closest('button')!;
  expect(link).toHaveTextContent('World news (news.example)');
  expect(link.querySelector('img')).toHaveAttribute('src', 'https://news.example/assets/site.png');
  fireEvent.error(link.querySelector('img')!);
  expect(link.querySelector('img')).toHaveAttribute('src', 'https://news.example/favicon.ico');
  fireEvent.error(link.querySelector('img')!);
  expect(link.querySelector('img')).toBeNull();
  expect(link.querySelector('svg')).toBeVisible();
});

it('ignores unsafe stored icons and reads old history without visiting the original page', () => {
  localStorage.setItem('vis.browserHistory.old', JSON.stringify([
    'https://one.example/article', { url: 'https://two.example/', visitedAt: null, icon: 'https://third.example/?token=hidden' },
  ]));
  render(<Panel scope="old" />);
  expect([...document.images].map(image => image.src)).toEqual(['https://one.example/favicon.ico', 'https://two.example/favicon.ico']);
});
