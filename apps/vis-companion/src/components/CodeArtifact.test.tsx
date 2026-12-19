// @vitest-environment jsdom
import { render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { describe, expect, it, vi } from 'vitest';
import { CodeCommentsContext } from './code-comments';
import { CodeArtifact } from './CodeArtifact';
import type { FileComment } from '../lib/file-comments';

const chrome = ({ body }: { body: React.ReactNode }) => <div>{body}</div>;

describe('CodeArtifact', () => {
  it('colours Python and numbers its lines', async () => {
    const view = render(
      <CodeArtifact source={new Blob(['def hello():\n    return 1\n'])} name="tool.py" chrome={chrome} />,
    );
    await waitFor(() => expect(view.container.querySelector('[data-line="2"]')).not.toBeNull());
    expect(view.container.querySelector('.text-code-syntax-keyword')?.textContent).toBe('def');
  });

  it('takes a comment on a line and sends it as a prompt', async () => {
    const user = userEvent.setup();
    const added: Omit<FileComment, 'id'>[] = [];
    const onPrompt = vi.fn();
    const comments: FileComment[] = [];
    const value = {
      comments,
      onAdd: (comment: Omit<FileComment, 'id'>) => {
        added.push(comment);
        comments.push({ ...comment, id: 'c1' });
      },
      onDrop: () => {},
      onPrompt,
    };
    const view = render(
      <CodeCommentsContext.Provider value={value}>
        <CodeArtifact source={new Blob(['a = 1\nb = 2\n'])} name="tool.py" chrome={chrome} />
      </CodeCommentsContext.Provider>,
    );
    await user.click(await screen.findByRole('button', { name: 'Mark line 2' }));
    await user.type(screen.getByRole('textbox', { name: 'Comment on L2' }), 'Rename b.');
    await user.click(screen.getByRole('button', { name: 'Comment' }));
    expect(added).toEqual([{ path: 'tool.py', start: 2, end: 2, body: 'Rename b.', quote: ['b = 2'] }]);
    view.rerender(
      <CodeCommentsContext.Provider value={{ ...value, comments: [...comments] }}>
        <CodeArtifact source={new Blob(['a = 1\nb = 2\n'])} name="tool.py" chrome={chrome} />
      </CodeCommentsContext.Provider>,
    );
    await user.click(await screen.findByRole('button', { name: 'Prepare prompt' }));
    expect(onPrompt.mock.calls[0][0]).toContain('tool.py:2');
  });
});
