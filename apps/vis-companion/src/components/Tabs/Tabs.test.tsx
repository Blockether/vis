// @vitest-environment jsdom
import { render, screen } from '@testing-library/react';
import { expect, it } from 'vitest';
import { Tabs } from './Tabs';

// User report: on hover, the icon of the chosen tab turned pale on its yellow ground.
it.each([true, false])('keeps the ink of the chosen bar tab on hover, icons: %s', (hasIcons) => {
  const icon = hasIcons ? <svg /> : undefined;
  render(
    <Tabs label="Sidebar" selected="files" onSelect={() => {}} bar={{ className: 'flex' }}
      choices={[{ id: 'files', label: 'Files', icon }, { id: 'review', label: 'Review', icon }]}>
      Panel
    </Tabs>,
  );
  expect(screen.getByRole('tab', { name: 'Files' }).className).not.toContain('hover:');
  expect(screen.getByRole('tab', { name: 'Review' }).className).toContain('hover:');
});
