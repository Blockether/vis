// @vitest-environment jsdom
import { act, cleanup, render, screen } from '@testing-library/react';
import { afterEach, describe, expect, it } from 'vitest';

import { Header } from './App';
import { setGatewayBrand } from './lib/brand';

afterEach(() => {
  cleanup();
  setGatewayBrand({});
});

describe('the header of a white label', () => {
  it('restores both Vis icons when the gateway drops its logo', () => {
    const links = ['icon', 'apple-touch-icon'].map((rel) => {
      const link = document.createElement('link');
      link.rel = rel;
      return document.head.appendChild(link);
    });
    try {
      setGatewayBrand({ logo: '/acme.svg' });
      const icons = () => links.map((link) => link.getAttribute('href'));
      expect(icons()).toEqual(['/acme.svg', '/acme.svg']);
      setGatewayBrand({});
      expect(icons()).toEqual(['/vis-logo.png', '/assets/apple-touch-icon.png']);
    } finally {
      links.forEach((link) => link.remove());
    }
  });

  it('shows the brand, its address and its icon links', () => {
    render(<Header onSearch={null} />);
    expect(screen.queryByText('VIS')).toBeNull();
    expect(screen.queryByRole('banner')).toBeNull();

    act(() => {
      setGatewayBrand({
        name: 'Acme',
        logo: '/acme.svg',
        href: 'https://acme.example',
        links: [{ icon: 'book', label: 'Handbook', href: 'https://acme.example/handbook' }],
      });
    });

    const mark = screen.getByRole('link', { name: 'Acme' });
    expect(mark.getAttribute('href')).toBe('https://acme.example');
    expect(mark.querySelector('img')?.getAttribute('src')).toBe('/acme.svg');
    const handbook = screen.getByRole('link', { name: 'Handbook', hidden: true });
    expect(handbook.getAttribute('href')).toBe('https://acme.example/handbook');
    expect(handbook.getAttribute('target')).toBe('_blank');
    // The icons keep the shared gap and end on the edge of the bar.
    const icons = handbook.parentElement!;
    expect(icons).toHaveClass('gap-(--layout-icon-gap)');
    expect(icons.parentElement).toHaveClass('gap-(--layout-icon-gap)');
    expect(icons.parentElement!.className).not.toContain('-mr-');
  });
});
