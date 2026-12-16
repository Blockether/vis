/** @vitest-environment jsdom */
import { act, fireEvent, screen } from '@testing-library/react';
import { describe, expect, it, vi } from 'vitest';
import { AutomationsPanel } from './settings/AutomationsPanel';
import { storyAutomationsClient } from '../dev/story-data';
import { renderOpenBands } from '../test-settings';

/** The shipping Settings band, open; its header + starts a new automation. */
const renderBand = (client = storyAutomationsClient(), gatewayUrl?: string) =>
  renderOpenBands(<AutomationsPanel client={client} gatewayUrl={gatewayUrl} />);
const click = (name: string) => fireEvent.click(screen.getByRole('button', { name }));
const next = () => fireEvent.click(screen.getByRole('button', { name: /^Next: / }));
/** A form field by the start of its label; the label also holds the hint. */
const field = (name: RegExp) => screen.getByRole('textbox', { name });
const type = (name: RegExp, value: string) => fireEvent.change(field(name), { target: { value } });

async function openAutomation(name: string, client = storyAutomationsClient()) {
  renderBand(client, 'http://gateway.example.com/');
  fireEvent.click(await screen.findByText(name));
  expect(await screen.findByRole('button', { name: 'Back to automations' })).toBeEnabled();
  return client;
}

describe('Automations board', () => {

  it('asks before it replaces a secret and shows the new secret only once', async () => {
    const client = await openAutomation('Review new pull requests');
    const create = vi.spyOn(client, 'createAutomationSecret');
    click('Replace webhook secret');
    expect(screen.getByText(/The current webhook secret stops working at once/)).toBeVisible();
    expect(create).not.toHaveBeenCalled();
    click('Keep current secret');
    expect(screen.queryByText(/The current webhook secret stops working/)).toBeNull();
    click('Replace webhook secret');
    click('Replace webhook secret now');
    expect(await screen.findByText('story-webhook-secret-1')).toBeVisible();
    expect(create).toHaveBeenCalledWith('auto-review', 'webhook');
    expect(screen.getByText('Copy this secret now. Vis does not show it again.')).toBeVisible();
    click('Hide secret');
    expect(screen.queryByText('story-webhook-secret-1')).toBeNull();
  });

  it('creates a first callback secret without a confirmation', async () => {
    const client = await openAutomation('Review new pull requests');
    const create = vi.spyOn(client, 'createAutomationSecret');
    click('Create callback secret');
    expect(await screen.findByText('story-callback-secret-1')).toBeVisible();
    expect(create).toHaveBeenCalledWith('auto-review', 'callback');
    expect(await screen.findByRole('button', { name: 'Replace callback secret' })).toBeEnabled();
  });

  it('deletes an automation from its edit form only after confirmation', async () => {
    const client = await openAutomation('Morning summary');
    const remove = vi.spyOn(client, 'deleteAutomation');
    click('Edit');
    click('Delete automation');
    // The question replaces the delete action inline; the step footer stays.
    const question = screen.getByRole('group', { name: 'Delete Morning summary?' });
    expect(question).toBeVisible();
    expect(screen.queryByRole('button', { name: 'Delete automation' })).toBeNull();
    expect(screen.getByRole('group', { name: 'Step actions' })).not.toContainElement(question);
    expect(screen.getByRole('button', { name: 'Save automation' })).toBeVisible();
    click('Keep automation');
    expect(remove).not.toHaveBeenCalled();
    click('Delete automation');
    click('Delete');
    expect(await screen.findByText('Automation deleted.')).toBeVisible();
    expect(remove).toHaveBeenCalledWith('auto-standup');
    expect(await screen.findByText('Review new pull requests')).toBeVisible();
    expect(screen.queryByText('Morning summary')).toBeNull();
  });

  it.each([
    ['Morning summary', 'auto-standup', 'Pause', 'Resume', 'Pausing…', 'On', 'Paused', 'paused', false],
    ['Review new pull requests', 'auto-review', 'Resume', 'Pause', 'Resuming…', 'Paused', 'On', 'resumed', true],
  ] as const)('previews %s status changes without claiming success before confirmation', async (
    name, id, action, inverse, pending, before, after, result, enabled,
  ) => {
    const client = await openAutomation(name);
    let refuse!: (error: Error) => void;
    const refused = new Promise<never>((_, reject) => { refuse = reject; });
    const update = vi.spyOn(client, 'updateAutomation').mockReturnValueOnce(refused);
    const notice = `Automation ${result}.`;
    click(action);
    expect(screen.getByText(`${pending} · ${id}`)).toBeVisible();
    expect(screen.getByText('Pending update')).toBeVisible();
    expect(screen.getByRole('button', { name: inverse })).toBeDisabled();
    expect(screen.queryByText(`${after} · ${id}`)).not.toBeInTheDocument();
    expect(screen.queryByText(notice)).not.toBeInTheDocument();
    expect(update).toHaveBeenCalledWith(id, { enabled });

    await act(async () => { refuse(new Error('Automation change refused.')); });
    expect(screen.getByText(`${before} · ${id}`)).toBeVisible();
    expect(screen.getByText('Automation change refused.')).toBeVisible();
    expect(screen.getByRole('button', { name: action })).toBeEnabled();

    click(action);
    expect(await screen.findByText(notice)).toBeVisible();
    expect(screen.getByText(`${after} · ${id}`)).toBeVisible();
  });

  it('lets you pause, run and delete an automation of an extension, but not edit it', async () => {
    const client = await openAutomation('Iceberg sync');
    const remove = vi.spyOn(client, 'deleteAutomation');
    const update = vi.spyOn(client, 'updateAutomation');
    expect(screen.getByText('From extension iceberg · key iceberg-sync')).toBeVisible();
    expect(screen.getByText('One session for all runs in /work/vis, kept after each run')).toBeVisible();
    expect(screen.queryByRole('button', { name: 'Edit' })).toBeNull();
    click('Pause');
    expect(await screen.findByText('Automation paused.')).toBeVisible();
    expect(update).toHaveBeenCalledWith('auto-iceberg', { enabled: false });
    click('Delete automation');
    expect(
      screen.getByText(/The automation comes back when the extension iceberg loads again\./),
    ).toBeVisible();
    click('Keep automation');
    expect(remove).not.toHaveBeenCalled();
    click('Delete automation');
    click('Delete');
    expect(await screen.findByText('Automation deleted.')).toBeVisible();
    expect(remove).toHaveBeenCalledWith('auto-iceberg');
  });

  it('shows no Edit on the list row of an automation of an extension', async () => {
    renderBand();
    expect(await screen.findByText('Iceberg sync')).toBeVisible();
    expect(screen.getByRole('button', { name: 'Edit Morning summary' })).toBeVisible();
    expect(screen.queryByRole('button', { name: 'Edit Iceberg sync' })).toBeNull();
  });

  it('keeps a failed request visible and loads the list again on retry', async () => {
    const client = storyAutomationsClient();
    // The band reads the list first to show itself; the second read fails.
    const list = client.automations.bind(client);
    const read = vi
      .spyOn(client, 'automations')
      .mockImplementationOnce(list)
      .mockRejectedValueOnce(new Error('Machine unavailable.'));
    renderBand(client);
    expect(await screen.findByText('Machine unavailable.')).toBeVisible();
    click('Retry');
    expect(await screen.findByText('Morning summary')).toBeVisible();
    expect(read).toHaveBeenCalledTimes(3);
  });

  it('creates an automation step by step and opens it', async () => {
    const client = storyAutomationsClient();
    const create = vi.spyOn(client, 'createAutomation');
    renderBand(client);
    expect(await screen.findByText('Morning summary')).toBeVisible();
    click('New automation');
    expect(screen.getByRole('heading', { name: 'New automation' })).toBeVisible();
    expect(screen.getByText('What starts this automation?')).toBeVisible();
    expect(screen.getByRole('button', { name: '6. Review' })).toBeDisabled();
    expect(screen.queryByRole('button', { name: 'Create automation' })).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: /^Repeat at an interval/ }));
    expect(screen.getByText('When does it run?')).toBeVisible();
    expect(screen.getByRole('group', { name: 'Trigger' })).toBeVisible();
    click('Next: Task');
    expect(screen.getByText('What does Vis do at each run?')).toBeVisible();
    click('Next: Session');
    expect(screen.getByText('Give the automation a name.')).toBeVisible();
    expect(screen.getByText('What does Vis do at each run?')).toBeVisible();
    type(/^Name/, 'Nightly check');
    type(/^Prompt/, 'Check the build.');
    click('Next: Session');
    expect(screen.getByText('Where does it run?')).toBeVisible();
    click('Next: Answer');
    expect(screen.getByText('How does Vis answer?')).toBeVisible();
    click('Next: Review');
    expect(screen.getByText('Check the automation.')).toBeVisible();
    expect(screen.getByText('Every day')).toBeVisible();
    expect(screen.getByText('New session for each run')).toBeVisible();
    click('Create automation');
    expect(await screen.findByText('Automation created.')).toBeVisible();
    expect(create).toHaveBeenCalledWith({
      name: 'Nightly check',
      prompt: 'Check the build.',
      triggers: [{ kind: 'every', seconds: 86_400 }],
      target: { mode: 'new' },
      delivery: { push: true, callback: null },
      model: null,
      deliver_only: false,
    });
    expect(screen.getByRole('heading', { name: 'Nightly check' })).toBeVisible();
    expect(screen.getByText('Every day')).toBeVisible();
    click('Back to automations');
    expect(await screen.findByText('Nightly check')).toBeVisible();
    expect(screen.getByText('Morning summary')).toBeVisible();
  });

  it('puts Back and the next step in the footer and asks before it drops changes', async () => {
    renderBand();
    expect(await screen.findByText('Morning summary')).toBeVisible();
    click('New automation');
    expect(screen.queryByRole('group', { name: 'Step actions' })).toBeNull();
    click('Cancel');
    expect(screen.queryByRole('heading', { name: 'New automation' })).toBeNull();
    click('New automation');
    fireEvent.click(screen.getByRole('button', { name: /^Run when a service sends an event/ }));
    expect(screen.getByRole('heading', { name: 'Which webhook starts it?' })).toBeVisible();
    const actions = screen.getByRole('group', { name: 'Step actions' });
    const buttons = Array.from(actions.querySelectorAll('button'), (button) => button.textContent);
    expect(buttons).toEqual(['Back', 'Next: Task']);
    click('Cancel');
    expect(screen.getByRole('group', { name: 'Discard this automation?' })).toBeVisible();
    click('Keep editing');
    expect(screen.getByRole('heading', { name: 'Which webhook starts it?' })).toBeVisible();
    click('Cancel');
    click('Discard');
    expect(screen.queryByRole('heading', { name: 'New automation' })).toBeNull();
  });

  it('jumps to the step of a problem when you create the automation', async () => {
    const client = storyAutomationsClient();
    const create = vi.spyOn(client, 'createAutomation');
    renderBand(client);
    expect(await screen.findByText('Morning summary')).toBeVisible();
    click('New automation');
    fireEvent.click(screen.getByRole('button', { name: /^Repeat at an interval/ }));
    next();
    type(/^Name/, 'Session check');
    type(/^Prompt/, 'Check it.');
    next();
    next();
    next();
    click('Change session');
    fireEvent.click(screen.getByRole('button', { name: /^One existing session/ }));
    click('6. Review');
    expect(screen.queryByText('Give the session ID.')).toBeNull();
    click('Create automation');
    expect(screen.getByText('Give the session ID.')).toBeVisible();
    expect(screen.getByText('Where does it run?')).toBeVisible();
    expect(create).not.toHaveBeenCalled();
  });

  it('keeps the form and the typed values when the machine refuses them', async () => {
    const client = storyAutomationsClient();
    vi.spyOn(client, 'createAutomation').mockRejectedValueOnce(
      new Error('An automation store holds at most 256 automations'),
    );
    renderBand(client);
    expect(await screen.findByText('Morning summary')).toBeVisible();
    click('New automation');
    fireEvent.click(screen.getByRole('button', { name: /^Repeat at an interval/ }));
    next();
    type(/^Name/, 'One more');
    type(/^Prompt/, 'Check it.');
    next();
    next();
    next();
    click('Create automation');
    expect(
      await screen.findByText('An automation store holds at most 256 automations'),
    ).toBeVisible();
    click('Change name');
    expect(field(/^Name/)).toHaveValue('One more');
    click('Cancel');
    click('Discard');
    expect(screen.queryByRole('heading', { name: 'New automation' })).toBeNull();
    expect(screen.queryByText(/holds at most 256/)).toBeNull();
    expect(screen.getByText('Morning summary')).toBeVisible();
  });

  it('removes the first trigger when another one stays', async () => {
    renderBand();
    expect(await screen.findByText('Morning summary')).toBeVisible();
    click('New automation');
    fireEvent.click(screen.getByRole('button', { name: /^Run at set times/ }));
    click('Add trigger');
    click('Remove trigger 1');
    expect(screen.getByRole('group', { name: 'Trigger' })).toBeVisible();
    expect(screen.queryByRole('textbox', { name: /^Cron expression/ })).toBeNull();
  });

  it('saves only the changed fields of an automation', async () => {
    const client = await openAutomation('Morning summary');
    const update = vi.spyOn(client, 'updateAutomation');
    click('Edit');
    expect(screen.getByRole('heading', { name: 'Edit Morning summary' })).toBeVisible();
    expect(screen.getByText('Check the automation.')).toBeVisible();
    click('Save automation');
    expect(await screen.findByText('No changes to save.')).toBeVisible();
    expect(update).not.toHaveBeenCalled();
    click('Edit');
    click('Change prompt');
    type(/^Prompt/, 'List the open pull requests.');
    click('2. When');
    expect(field(/^Cron expression/)).toHaveValue('0 9 * * 1-5');
    type(/^Cron expression/, '30 7 * * 1-5');
    click('Save automation');
    expect(await screen.findByText('Automation saved.')).toBeVisible();
    expect(update).toHaveBeenCalledWith('auto-standup', {
      prompt: 'List the open pull requests.',
      triggers: [{ kind: 'cron', expression: '30 7 * * 1-5', timezone: 'Europe/Warsaw' }],
    });
    expect(screen.getByText('List the open pull requests.')).toBeVisible();
    expect(screen.getByText('Cron 30 7 * * 1-5 · Europe/Warsaw')).toBeVisible();
  });

  it('changes, adds and keeps the payload filters of a webhook trigger', async () => {
    const story = storyAutomationsClient();
    const filters = [{ field: 'action', equals: 'opened' }];
    const client = {
      ...story,
      automations: async () => {
        const page = await story.automations();
        return {
          ...page,
          automations: page.automations.map((automation) =>
            automation.webhook
              ? { ...automation, triggers: [{ ...automation.triggers[0], filters }] }
              : automation,
          ),
        };
      },
    };
    const update = vi.spyOn(client, 'updateAutomation');
    await openAutomation('Review new pull requests', client);
    click('Edit');
    click('Change when it runs');
    expect(field(/^Filter 1 field/)).toHaveValue('action');
    expect(field(/^Filter 1 value/)).toHaveValue('opened');
    type(/^Filter 1 value/, 'reopened');
    click('Add filter');
    type(/^Filter 2 field/, 'pull_request.draft');
    type(/^Filter 2 value/, 'false');
    click('Save automation');
    expect(await screen.findByText('Automation saved.')).toBeVisible();
    expect(update).toHaveBeenCalledWith('auto-review', {
      triggers: [
        {
          kind: 'webhook',
          signature: 'github',
          events: ['pull_request'],
          filters: [
            { field: 'action', equals: 'reopened' },
            { field: 'pull_request.draft', equals: false },
          ],
        },
      ],
    });
  });
});
