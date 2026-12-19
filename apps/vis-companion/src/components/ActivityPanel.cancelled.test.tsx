// @vitest-environment jsdom
import { fireEvent, render, screen, within } from '@testing-library/react';
import { describe, expect, it } from 'vitest';
import { ActivityPanel } from './ActivityPanel';
import { activityProjectionFromWire } from '../lib/activity';
import cancelledGallery from '../../../../contract/fixtures/activity-cancelled.json';

const projections = cancelledGallery.map(({ projection }) => activityProjectionFromWire(projection)!);

function rows() {
  render(<ActivityPanel activity={projections} />);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  for (const group of screen.getByRole('list', { name: 'Operation groups' }).children) {
    const shut = within(group as HTMLElement).queryAllByRole('button', { expanded: false })[0];
    if (shut) fireEvent.click(shut);
  }
  // The panel joins the projections, so each row id has its projection index in front.
  return projections.map(({ rows: [row] }, index) => ({
    row,
    element: document.querySelector<HTMLElement>(`[data-activity-row="${index}:${row.id}"]`)!,
  }));
}

describe('cancelled rows of the engine fixture', () => {
  // A cancelled test run says it stopped in the heading, not in a second line
  // or behind a chevron that only opens onto the word "interrupted".
  it('announces cancellation in the heading, with no second line and nothing to open', () => {
    for (const { row, element } of rows()) {
      const name = row.presentation!.headline;
      const heading = within(element).getByRole('heading', { name: /, Cancelled/ });
      expect(heading).toHaveTextContent(name);
      expect(element.querySelector('[data-activity-outcome]'), name).toBeNull();
      expect(within(element).queryByText('Cancelled'), name).toBeNull();
      expect(within(element).queryByText(/interrupted/), name).toBeNull();
      expect(within(element).queryByRole('button'), name).toBeNull();
    }
  });
});
