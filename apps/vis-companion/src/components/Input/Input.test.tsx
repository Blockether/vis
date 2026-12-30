// @vitest-environment jsdom
import { render, screen } from '@testing-library/react';
import { describe, expect, it } from 'vitest';
import { Input } from './Input';

// The browser paints a password field's mask its own way; the vocabulary only
// adds room between the dots, so a pasted key can be counted while typing.
describe('Input', () => {
  it('forwards native field semantics instead of applying them to the touch wrapper', () => {
    const { container } = render(
      <Input
        id="voice-name"
        name="voice"
        aria-label="Voice name"
        aria-invalid
        required
        disabled
        readOnly
        defaultValue="My voice"
        className="flex-1"
      />,
    );

    const field = screen.getByLabelText('Voice name');
    expect(field).toHaveAttribute('id', 'voice-name');
    expect(field).toHaveAttribute('name', 'voice');
    expect(field).toHaveAttribute('aria-invalid', 'true');
    expect(field).toBeRequired();
    expect(field).toBeDisabled();
    expect(field).toHaveValue('My voice');
    // Placement classes belong to the wrapper, never to the native field.
    expect(field).not.toHaveClass('flex-1');
    expect(container.querySelector('.flex-1')).toBeInTheDocument();
  });
});
