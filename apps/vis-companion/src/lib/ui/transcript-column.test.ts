import { describe, expect, it } from 'vitest';
import { transcriptColumnClass } from './transcript-column';

// User report: the reply moved 11px at the end of a turn, when the "Vis is working" line left.
describe('transcriptColumnClass', () => {
  it('keeps the bottom inset through the handoff from live status to saved footer', () => {
    expect(transcriptColumnClass({ empty: false }).split(' '))
      .toEqual(expect.arrayContaining(['pb-(--layout-lg)', 'sm:pb-(--layout-xxl)']));
  });

  it('lets a request band reach its edges', () => {
    expect(transcriptColumnClass({ empty: false }).split(' ')).toContain('bleed-area');
  });

  it('centres the new-session cue the same way in both states', () => {
    expect(transcriptColumnClass({ empty: true }).split(' '))
      .toEqual(expect.arrayContaining(['py-(--layout-lg)', 'sm:py-(--layout-xxl)']));
  });
});
