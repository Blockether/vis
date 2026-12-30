// @vitest-environment jsdom
import { fireEvent, render, screen } from '@testing-library/react';
import { useState } from 'react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { Button } from '@/components/Button/Button';
import { SettingsBandsOpen } from '@/lib/ui/settings-layout-context';
import { SettingsPanel } from '@/components/SettingsPanel/SettingsPanel';
import { SettingsSection } from '@/components/SettingsSection/SettingsSection';

afterEach(() => {
  document.body.innerHTML = '';
  vi.restoreAllMocks();
});

/** Puts the band named `title` on the page: where its header ends and where its body ends. */
function placeBand(title: string, headerBottom: number, bodyBottom: number) {
  const rect = (bottom: number) => ({ top: 0, bottom, left: 0, right: 0, width: 0, height: 0, x: 0, y: 0, toJSON: () => ({}) });
  vi.spyOn(Element.prototype, 'getBoundingClientRect').mockImplementation(function place(this: Element) {
    const section = this.closest('section');
    if (section?.querySelector('[role=heading]')?.textContent !== title) return rect(0);
    return rect(this === section ? bodyBottom : headerBottom);
  });
}

describe('every settings band with a body folds', () => {
  it('starts open where the caller or a search asks for it', () => {
    render(
      <>
        <SettingsPanel title="Add a machine" defaultOpen>
          <p>Pairing code</p>
        </SettingsPanel>
        <SettingsBandsOpen.Provider value>
          <SettingsPanel title="Planning">
            <p>Plan mode</p>
          </SettingsPanel>
        </SettingsBandsOpen.Provider>
      </>,
    );
    expect(screen.getByText('Pairing code')).toBeVisible();
    expect(screen.getByText('Plan mode')).toBeVisible();
  });

  it('keeps the band action a separate control that opens its band', () => {
    let added = 0;
    render(
      <SettingsPanel
        title="MCP servers"
        action={
          <button type="button" onClick={() => (added += 1)}>
            Add an MCP server
          </button>
        }
      >
        <p>context7</p>
      </SettingsPanel>,
    );
    expect(screen.queryByText('context7')).toBeNull();
    // The verb runs once and shows what it adds; it does not toggle the fold.
    fireEvent.click(screen.getByRole('button', { name: 'Add an MCP server' }));
    expect(added).toBe(1);
    expect(screen.getByText('context7')).toBeVisible();
    fireEvent.click(screen.getByRole('button', { name: 'Add an MCP server' }));
    expect(screen.getByText('context7')).toBeVisible();
    fireEvent.click(screen.getByRole('button', { name: 'Hide MCP servers' }));
    expect(screen.queryByText('context7')).toBeNull();
  });

  // Reported: the Automations + made a new automation, but its band stayed folded.
  // An icon action presses on release, and iOS can drop the click that follows.
  it('opens the band when its icon action is pressed without a click', () => {
    let added = 0;
    render(
      <SettingsPanel
        title="Automations"
        action={
          <Button size="icon" variant="outline" aria-label="New automation" onClick={() => (added += 1)}>
            +
          </Button>
        }
      >
        <p>Morning summary</p>
      </SettingsPanel>,
    );
    const plus = screen.getByRole('button', { name: 'New automation' });
    fireEvent.pointerDown(plus, { button: 0 });
    fireEvent.pointerUp(plus, { button: 0 });
    expect(added).toBe(1);
    expect(screen.getByText('Morning summary')).toBeVisible();
  });

  // Reported: Speech engines and Experimental stood open under the opened General band.
  it('folds a subsection that asks for it and keeps other subsections open', () => {
    render(
      <SettingsSection title="General" defaultOpen>
        <SettingsPanel title="Notifications">
          <p>Turn finished</p>
        </SettingsPanel>
        <SettingsPanel title="Speech engines" isFoldable>
          <p>GigaAM</p>
        </SettingsPanel>
      </SettingsSection>,
    );
    expect(screen.getByText('Turn finished')).toBeVisible();
    expect(screen.queryByText('GigaAM')).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: 'Show Speech engines' }));
    expect(screen.getByText('GigaAM')).toBeVisible();
    fireEvent.click(screen.getByRole('button', { name: 'Hide Speech engines' }));
    expect(screen.queryByText('GigaAM')).toBeNull();
  });

  // Reported: pressing Diagnostics did not open it. It opened below the end of the
  // column, out of view, so the press looked like it did nothing.
  it('scrolls a band that a press opens into view, and only that band', () => {
    const scroll = Element.prototype.scrollIntoView;
    const revealed: Array<[string | null | undefined, unknown]> = [];
    Element.prototype.scrollIntoView = function record(this: Element, options?: unknown) {
      revealed.push([this.querySelector('[role=heading]')?.textContent, options]);
    };
    try {
      function Diagnostics() {
        const [isOpen, setOpen] = useState(false);
        return (
          <SettingsPanel
            title="Diagnostics"
            disclosure={{ isOpen, onToggle: () => setOpen((open) => !open), label: 'Show diagnostics' }}
          >
            <p>App version</p>
          </SettingsPanel>
        );
      }
      // The window is 768px tall; the header ends 8px above its bottom.
      placeBand('Diagnostics', 760, 900);
      render(
        <>
          <SettingsBandsOpen.Provider value>
            <SettingsPanel title="Planning">
              <p>Plan mode</p>
            </SettingsPanel>
          </SettingsBandsOpen.Provider>
          <Diagnostics />
        </>,
      );
      expect(revealed).toEqual([]);
      fireEvent.click(screen.getByRole('button', { name: 'Show diagnostics' }));
      expect(screen.getByText('App version')).toBeVisible();
      expect(revealed).toEqual([['Diagnostics', expect.objectContaining({ block: 'nearest' })]]);
      // Folding it again moves nothing.
      fireEvent.click(screen.getByRole('button', { name: 'Show diagnostics' }));
      expect(revealed).toHaveLength(1);
    } finally {
      Element.prototype.scrollIntoView = scroll;
    }
  });

  // Reported over General: a band taller than the window moved its header to the top
  // when its motion ended, so the column jumped up under the reader.
  it('keeps the column still when the reader already sees the opened body', () => {
    const scroll = vi.spyOn(Element.prototype, 'scrollIntoView').mockImplementation(() => {});
    placeBand('General', 300, 1500);
    render(
      <SettingsPanel title="General">
        <p>Agent name</p>
      </SettingsPanel>,
    );
    fireEvent.click(screen.getByRole('button', { name: 'Show General' }));
    expect(screen.getByText('Agent name')).toBeVisible();
    expect(scroll).not.toHaveBeenCalled();
  });
});
