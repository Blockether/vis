// @vitest-environment jsdom
import { render } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { Markdown } from '@/components/Markdown/Markdown';

it('renders inline and display math alongside lists and tables', () => {
  const { container } = render(<Markdown>{String.raw`- Cost $C_{max}$

$$
\begin{aligned}
x &= 2 \\
y &= 3
\end{aligned}
$$

| Cost |
| --- |
| $\frac{1}{2}$ |`}</Markdown>);
  expect(container.querySelector('li .katex')).toBeTruthy();
  expect(container.querySelector('.katex-display .katex')).toBeTruthy();
  expect(container.querySelector('td .katex')).toBeTruthy();
});

it('keeps prices and code literal and invalid math readable', () => {
  const { container } = render(<Markdown>{'Pay $5 or $10. `$x$`\n\n$\\unknowncommand$'}</Markdown>);
  expect(container).toHaveTextContent('Pay $5 or $10.');
  expect(container.querySelector('code')).toHaveTextContent('$x$');
  expect(container).toHaveTextContent('\\unknowncommand');
});

it('displays one-line double dollars and keeps TeX links untrusted', () => {
  const { container } = render(<Markdown>{String.raw`$$ C^\star = \min_{s} C_{\max}(s) $$

$\href{https://example.org}{link}$`}</Markdown>);
  expect(container.querySelector('.katex-display .katex')).toBeTruthy();
  expect(container.querySelector('a')).toBeNull();
});

it('skips display math only after measuring it and releases the observer', () => {
  const stop = vi.fn();
  type Report = (entries: { contentRect: { height: number } }[]) => void;
  const reports = new Map<Element, Report>();
  vi.stubGlobal('ResizeObserver', class {
    callback: Report;
    constructor(callback: Report) { this.callback = callback; }
    observe(target: Element) { reports.set(target, this.callback); }
    unobserve = stop;
  });
  try {
    const { container, unmount } = render(<Markdown>{'$$ x^2 $$'}</Markdown>);
    const block = container.querySelector<HTMLElement>('.katex-display')!;
    const size = (height: number) => reports.get(block)?.([{ contentRect: { height } }]);
    size(0);
    expect(block.style.contentVisibility).toBe('');
    size(46.5);
    expect(block.style.containIntrinsicHeight).toBe('auto 46.5px');
    expect(block.style.contentVisibility).toBe('auto');
    unmount();
    expect(stop).toHaveBeenCalledWith(block);
  } finally {
    vi.unstubAllGlobals();
  }
});

it('sets solver names in small caps without allowing arbitrary HTML classes', () => {
  const { container } = render(<Markdown>{String.raw`$$ C^\star = \min\{T:\ \textsc{Feasible}(T)\} $$

Inline $\textsc{Fast Path}$ and $\htmlClass{hidden}{x}$.`}</Markdown>);
  const labels = container.querySelectorAll('.katex-html .math-small-caps');
  expect(labels).toHaveLength(2);
  expect(labels[0]).toHaveTextContent('Feasible');
  expect(labels[1]).toHaveTextContent('Fast Path');
  expect(container.querySelector('.katex-display .katex-html')).not.toHaveTextContent('\\textsc');
  expect(container.querySelector('.katex-html .hidden')).toBeNull();
});

it('isolates macro definitions between formulas', () => {
  const { container } = render(<Markdown>{String.raw`$\gdef\textsc#1{changed}x$

$\textsc{Original}$`}</Markdown>);
  expect(container.querySelector('.math-small-caps')).toHaveTextContent('Original');
});
