// @vitest-environment jsdom
import { render, screen } from '@testing-library/react';
import { describe, expect, it } from 'vitest';
import { Markdown } from '@/components/Markdown/Markdown';

// The real renderer draws here: Pele needs no browser layout. This suite checks
// that a `mermaid` fence reaches the diagram block at all, and that a fence Pele
// cannot draw is still readable as source.

const FENCE = '```mermaid\nflowchart TD\n  A[Start] --> B[Stop]\n```';

describe('a mermaid fence in a message', () => {
  it('waits for the closing fence even when a partial diagram is valid', async () => {
    const open = FENCE.slice(0, -3);
    const { rerender } = render(<Markdown streaming>{open}</Markdown>);
    const waiting = () => screen.queryByText('Waiting for diagram…');
    expect(waiting()).toBeInTheDocument();
    rerender(<Markdown streaming>{open + '``'}</Markdown>);
    expect(waiting()).toBeInTheDocument();
    expect(screen.queryByRole('img')).toBeNull();

    rerender(<Markdown streaming>{FENCE}</Markdown>);
    expect(await screen.findByRole('img', { name: 'Diagram' })).toBeInTheDocument();
    expect(waiting()).not.toBeInTheDocument();
  });

  it('stops waiting when the stream ends without a closing fence', async () => {
    const open = FENCE.slice(0, -3);
    const { rerender } = render(<Markdown streaming>{open}</Markdown>);
    rerender(<Markdown>{open}</Markdown>);
    expect(await screen.findByRole('img', { name: 'Diagram' })).toBeInTheDocument();
  });

  it('becomes a diagram instead of a code listing', async () => {
    render(<Markdown>{FENCE}</Markdown>);

    const picture = await screen.findByRole('img', { name: 'Diagram' });
    expect(picture.textContent).toContain('Stop');
    expect(screen.queryByText('flowchart TD')).toBeNull();
  });

  it.each(['Mermaid', ''])('draws a sequence diagram with fence label "%s"', async (label) => {
    const source = `sequenceDiagram
    participant A as Sesja A
    participant S as Scheduler
    participant B as Sesja B
    participant C as Cargo

    A->>S: Build X
    S->>C: Uruchom X
    B->>S: Identyczny build X
    S-->>B: Dołączono do istniejącego zadania
    C-->>S: Wynik
    S-->>A: Wynik
    S-->>B: Wynik`;
    render(<Markdown>{'```' + label + '\n' + source + '\n```'}</Markdown>);
    const picture = await screen.findByRole('img', { name: 'Diagram' });
    expect(picture.textContent).toContain('Scheduler');
  });

  it('leaves explicitly labelled text as code', () => {
    render(<Markdown>{'```text\nsequenceDiagram\n  A->>B: Hello\n```'}</Markdown>);
    expect(screen.getByText(/sequenceDiagram/)).toBeInTheDocument();
  });

  it('keeps the source readable when Pele cannot draw it', async () => {
    render(<Markdown>{'```mermaid\nsequenceDiagram\n  A->>\n```'}</Markdown>);

    expect(await screen.findByText(/sequenceDiagram/)).toBeInTheDocument();
    expect(screen.queryByRole('img', { name: 'Diagram' })).toBeNull();
  });
});
