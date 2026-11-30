import type { Meta, StoryObj } from '@storybook/react-vite';
import { expect, userEvent, within } from 'storybook/test';
import { useRef, useState, type ReactNode } from 'react';
import { STORY_MACHINES, STORY_SESSION } from '../dev/story-data';
import { HUMAN_INPUT_CHOICE_MARKS } from '../lib/human-input';
import { Markdown } from './ChatContent';
import { CheckIcon, PlusIcon, RefreshIcon, SearchIcon, SettingsIcon } from './icons';
import {
  BandButton,
  Button,
  Checkbox,
  Chip,
  ChoiceList,
  ChoiceRow,
  ChoiceSegments,
  CloseButton,
  ConfirmRow,
  DialogFrame,
  HoverNote,
  IconButton,
  Input,
  KeyCap,
  LoadMore,
  Modal,
  NotifyConnectionSwitch,
  SettingsChoiceDisclosure,
  SettingsChoiceGroup,
  SettingsDisclosure,
  SidebarToggle,
  Spinner,
  Select,
  Switch,
  TextButton,
} from './ui';
import {
  MachineProjectsButton,
  MachineSwitcher,
  MachineTab,
  NewSessionButton,
} from './SessionNavigator';

/**
 * THE VOCABULARY, DRAWN ONCE EACH, BY THE CODE THAT SHIPS IT.
 *
 * This component sheet draws each control once using `ui.tsx`, at the size
 * the app renders it.
 *
 * Read it at two frames. The phone frame is the 32px touch face; the desktop
 * frame is the 24-28px pointer face, because `mouse:` is a media query and the
 * frame answers it. Read it in more than one palette too: `--dialog-title` is the
 * accent in Blockether Dark and is not in Blockether Light, so a fill that reads
 * as chrome in one theme reads as the screen's one accent in the other.
 *
 * What is NOT here: screens. A screen needs real data — 1000 sessions, a truncated
 * title, an offline machine — and that is `npm run dev` against a live gateway.
 * The gallery owns the vocabulary; the dev server owns the product.
 *
 * A control that needs DATA to say anything is drawn beside its own module
 * instead — `ActivityPanel`, `DataTable`, `Media`, `Menu`, `SwipeActions`,
 * `TextArtifact` — and every one of them reads that data from `dev/story-data`,
 * so the fleet, the session and the payloads are the SAME ones in every frame.
 */
const meta = {
  title: 'Foundations/Controls',
} satisfies Meta;

export default meta;

type Story = StoryObj<typeof meta>;

const noop = () => {};

/** One captioned group. The caption is prose ABOUT a control, never a label ON one. */
function Group({ of, children }: { of: string; children: ReactNode }) {
  return (
    <section className="flex flex-col gap-2">
      <p className="font-mono text-meta text-dialog-hint">{of}</p>
      <div className="flex flex-wrap items-center gap-2">{children}</div>
    </section>
  );
}

function Sheet({ children }: { children: ReactNode }) {
  return <div className="flex flex-col gap-5 p-4">{children}</div>;
}

export const Buttons: Story = {
  render: () => (
    <Sheet>
      <Group of="Button, four ranks">
        <Button variant="primary">Connect</Button>
        <Button variant="secondary">Rename</Button>
        <Button variant="quiet">Cancel</Button>
        <Button variant="danger">Delete</Button>
        <Button variant="secondary" disabled>
          Disabled
        </Button>
      </Group>
      <Group of="Button, three densities">
        <Button variant="secondary">Default</Button>
        <Button variant="secondary" density="compact">
          Compact
        </Button>
        <Button variant="secondary" density="panel">
          Panel
        </Button>
      </Group>
      <Group of="Chip, a state that toggles">
        <Chip>All</Chip>
        <Chip isOn>Running</Chip>
      </Group>
      <Group of="The word-only verbs">
        <TextButton>Show more</TextButton>
        <TextButton isToken>claude-opus-5</TextButton>
        <TextButton isBand>Interrupt</TextButton>
        <LoadMore label="Load earlier turns" onClick={() => {}}>
          Earlier
        </LoadMore>
      </Group>
    </Sheet>
  ),
  play: async ({ canvas }) => {
    await expect(canvas.getByRole('button', { name: 'Disabled' })).toBeDisabled();
    await userEvent.tab();
    await expect(canvas.getByRole('button', { name: 'Connect' })).toHaveFocus();
  },
};

export const Marks: Story = {
  render: () => (
    <Sheet>
      <Group of="Icon-only, so the name is spoken">
        {(['primary', 'secondary', 'quiet', 'danger', 'overlay', 'remove'] as const).map(
          (variant) => (
            <span key={variant} className="flex gap-2">
              <IconButton label={`${variant} action`} variant={variant}>
                <SettingsIcon />
              </IconButton>
              <IconButton label={`${variant} unavailable`} variant={variant} disabled>
                <SettingsIcon />
              </IconButton>
            </span>
          ),
        )}
      </Group>
      <Group of="Band chrome, named by its mark">
        <div className="flex min-h-12 justify-end bg-dialog-title text-dialog-title-foreground">
          <BandButton label="Refresh models">
            <RefreshIcon />
          </BandButton>
          <BandButton label="Save changes" isPrimary>
            <CheckIcon />
          </BandButton>
          <BandButton label="Save unavailable" isPrimary disabled>
            <CheckIcon />
          </BandButton>
        </div>
      </Group>
      <Group of="Navigation and the ways out">
        <SidebarToggle isShown />
        <SidebarToggle isShown={false} />
        <CloseButton label="Close the attachment" />
        <CloseButton label="Remove queued message" isStandalone />
        <CloseButton label="Close settings" isBand />
      </Group>
      <Group of="Work in progress">
        <Spinner />
        <Spinner tone="accent" />
      </Group>
      <Group of="App keys">
        <KeyCap keyName="Escape" />
        <KeyCap keyName="Enter" />
        <KeyCap keyName="ArrowUp" isLit />
        <KeyCap keyName="ArrowLeft" />
        <KeyCap keyName="Space" />
      </Group>
    </Sheet>
  ),
  play: async ({ canvas }) => {
    await expect(canvas.getByRole('button', { name: 'Save unavailable' })).toBeDisabled();
    const refresh = canvas.getByRole('button', { name: 'Refresh models' });
    refresh.focus();
    await expect(refresh).toHaveFocus();
    await userEvent.keyboard('{Enter}');
  },
};

export const CodeCopy: Story = {
  render: () => (
    <Sheet>
      <Markdown>
        {[
          'After starting the new version, retry:',
          '',
          '```bash',
          'vis-agent python uv sync --project ./einmal --locked',
          '```',
          '',
          'Then run `/reload`. The gateway was not restarted.',
          '',
          '```diff',
          '--- a/config.txt',
          '+++ b/config.txt',
          '@@ -1 +1 @@',
          '-before',
          '+after',
          '```',
        ].join('\n')}
      </Markdown>
    </Sheet>
  ),
  play: async ({ canvas }) => {
    // Storybook supplies a clipboard stub; native clipboard behavior is not exercised here.
    const user = userEvent.setup();
    const buttons = canvas.getAllByRole('button', { name: 'Copy code' });
    const codeRegions = canvas.getAllByRole('region', { name: /code$/i });
    for (const region of codeRegions) {
      const button = region.parentElement!.querySelector('button')!;
      button.focus();
      await user.tab();
      await expect(region).toHaveFocus();
    }
    await user.click(buttons[0]);
    await expect(canvas.getByRole('button', { name: 'Copied' })).toBeInTheDocument();
  },
};

function SwitchDemo() {
  const [isOn, setIsOn] = useState(true);
  return <Switch label="Notify on this machine" isOn={isOn} onClick={() => setIsOn((on) => !on)} />;
}

function SearchFieldDemo() {
  const [value, setValue] = useState('timeout');
  const input = useRef<HTMLInputElement>(null);
  return (
    <Input
      ref={input}
      type="search"
      aria-label="Search output"
      placeholder="Search output"
      value={value}
      onChange={(event) => setValue(event.target.value)}
      className="flex-1"
      icon={<SearchIcon className="size-3" />}
      action={
        value ? (
          <CloseButton
            label="Clear search"
            onClick={() => {
              setValue('');
              input.current?.focus();
            }}
          />
        ) : null
      }
    />
  );
}

export const Fields: Story = {
  render: () => (
    <Sheet>
      <Group of="Input with an icon action">
        <Input aria-label="Project name" placeholder="Project name" className="min-w-0 flex-1" />
        <IconButton label="Add project">
          <PlusIcon className="size-3" />
        </IconButton>
        <Button variant="secondary">Create</Button>
      </Group>
      <Group of="Voice settings input">
        <Input aria-label="Voice name" placeholder="Voice name" className="min-w-0 flex-1" />
        <Button variant="secondary" density="panel">
          Save voice
        </Button>
      </Group>
      <Group of="Search input">
        <SearchFieldDemo />
        <Button variant="secondary" density="panel">
          Find
        </Button>
      </Group>
      <Group of="Password, read-only and disabled inputs">
        <Input type="password" aria-label="API key" defaultValue="example-key" className="flex-1" />
        <Input aria-label="Machine address" defaultValue="127.0.0.1" readOnly className="flex-1" />
        <Input
          aria-label="Unavailable voice"
          placeholder="Voice unavailable"
          disabled
          className="flex-1"
        />
      </Group>
      <Group of="Switch">
        <SwitchDemo />
        <Switch label="Busy" isOn isBusy />
      </Group>
    </Sheet>
  ),
  play: async ({ canvas }) => {
    const input = canvas.getByRole('textbox', { name: 'Project name' });
    await userEvent.type(input, 'Companion');
    await expect(input).toHaveValue('Companion');
    const search = canvas.getByRole('searchbox', { name: 'Search output' });
    await userEvent.click(canvas.getByRole('button', { name: 'Clear search' }));
    await expect(search).toHaveValue('');
    await expect(search).toHaveFocus();
    await userEvent.type(search, 'gateway');
    await expect(search).toHaveValue('gateway');
    await userEvent.type(canvas.getByLabelText('Machine address'), 'changed');
    await expect(canvas.getByLabelText('Machine address')).toHaveValue('127.0.0.1');
    await expect(canvas.getByLabelText('Unavailable voice')).toBeDisabled();
    if (!matchMedia('(min-width: 640px) and (pointer: fine)').matches) {
      await userEvent.click(input.parentElement!);
      await expect(input).toHaveFocus();
    }
    const notifications = canvas.getByRole('switch', {
      name: /^Notify on this machine/,
    });
    await expect(notifications).toHaveAttribute('aria-checked', 'true');
    await userEvent.click(notifications);
    await expect(notifications).toHaveAttribute('aria-checked', 'false');
  },
};


/** A pick that owns which one is picked, because a sheet has to show both faces. */
function ChoiceRowDemo() {
  const [picked, setPicked] = useState('production');
  const [any, setAny] = useState<string[]>(['tests']);
  const [isAlone, setIsAlone] = useState(true);
  const toggle = (value: string) =>
    setAny((on) => (on.includes(value) ? on.filter((v) => v !== value) : [...on, value]));
  return (
    <div className="flex w-full flex-col gap-3">
      <ChoiceList role="radiogroup" aria-label="Environment">
        {['production', 'staging'].map((value) => (
          <ChoiceRow
            key={value}
            isOn={picked === value}
            role="radio"
            aria-checked={picked === value}
            mark={
              picked === value
                ? HUMAN_INPUT_CHOICE_MARKS.exclusiveOn
                : HUMAN_INPUT_CHOICE_MARKS.exclusiveOff
            }
            onClick={() => setPicked(value)}
          >
            {value}
          </ChoiceRow>
        ))}
      </ChoiceList>
      <ChoiceList role="group" aria-label="What to run">
        {['tests', 'lint'].map((value) => (
          <Checkbox key={value} isOn={any.includes(value)} onClick={() => toggle(value)}>
            {value}
          </Checkbox>
        ))}
        <Checkbox isOn={false} disabled>
          Request a signing key that is unavailable on this device
        </Checkbox>
      </ChoiceList>
      <ChoiceSegments
        aria-label="Environment, as a strip"
        options={[
          { value: 'production', label: 'Production' },
          { value: 'staging', label: 'Staging' },
        ]}
        value={picked}
        onValueChange={setPicked}
      />
      <Checkbox variant="bare" isOn={isAlone} onClick={() => setIsAlone((on) => !on)}>
        Tell me when it ends
      </Checkbox>
    </div>
  );
}

export const Selection: Story = {
  render: () => (
    <Sheet>
      <Group of="ChoiceList, ChoiceSegments and Checkbox — choose one or any">
        <ChoiceRowDemo />
      </Group>
      <Group of="Selected and unavailable choices">
        <ChoiceRow isOn mark={HUMAN_INPUT_CHOICE_MARKS.exclusiveOn} aria-pressed>
          Use this connection
        </ChoiceRow>
        <ChoiceRow isOn={false} mark={HUMAN_INPUT_CHOICE_MARKS.exclusiveOff} disabled>
          Connection unavailable
        </ChoiceRow>
      </Group>
      <Group of="ConfirmRow — the question, and what committing costs">
        <ConfirmRow
          question={`Delete ${STORY_SESSION.title}?`}
          cost="61 turns and every artifact go with it."
          confirmLabel="Delete"
          onKeep={noop}
          onConfirm={noop}
        />
      </Group>
    </Sheet>
  ),
  play: async ({ canvas }) => {
    const staging = canvas.getByRole('radio', { name: 'staging' });
    await userEvent.click(staging);
    await expect(staging).toHaveAttribute('aria-checked', 'true');

    const lint = canvas.getByRole('checkbox', { name: 'lint' });
    await userEvent.click(lint);
    await expect(lint).toHaveAttribute('aria-checked', 'true');
    await expect(
      canvas.getByRole('checkbox', {
        name: 'Request a signing key that is unavailable on this device',
      }),
    ).toBeDisabled();
  },
};

/** The production header's name edits in place. */


/** The machine whose first read of this run has not landed: the title explains the pending check. */
const STORY_CHECKING = STORY_MACHINES[1].name;

/** The story clock: each machine's last activity is `ageMinutes` before it. */
const STORY_NOW = Date.now();

function MachineSwitcherDemo() {
  const [on, setOn] = useState<string>(STORY_MACHINES[0].name);
  return (
    <MachineSwitcher>
      {STORY_MACHINES.map((machine) => {
        const isChecking = !machine.isDown && machine.name === STORY_CHECKING;
        return (
          <MachineTab
            key={machine.name}
            isOn={on === machine.name}
            unread={machine.unread}
            lastActivityAt={machine.isDown ? null : STORY_NOW - machine.ageMinutes * 60_000}
            isDown={machine.isDown}
            label={machine.isDown ? `Reconnect to ${machine.name}` : undefined}
            title={
              machine.isDown
                ? `${machine.name} is not answering`
                : isChecking
                  ? `Checking ${machine.name}…`
                  : undefined
            }
            onClick={() => {
              if (!machine.isDown) setOn(machine.name);
            }}
          >
            {machine.name}
          </MachineTab>
        );
      })}
    </MachineSwitcher>
  );
}

/**
 * The switcher is a strip of framed tabs: a dark frame on the chosen tab, a yellow news chip, error ink for retry.
 * A cached machine keeps its pending-check tooltip alongside any unread activity.
 */
export const Switcher: Story = {
  render: () => (
    <Sheet>
      <Group of="The switcher: news on one tile, one still being checked, one that is down">
        <MachineSwitcherDemo />
      </Group>
      <Group of="What a machine's footer offers">
        <NewSessionButton
          machine={STORY_MACHINES[0].name}
          where={STORY_SESSION.where}
          onPress={noop}
        />
        <NewSessionButton machine={STORY_MACHINES[0].name} isBusy onPress={noop} />
        <NewSessionButton machine={STORY_MACHINES[2].name} disabled onPress={noop} />
        <MachineProjectsButton machine={STORY_MACHINES[0].name} onPress={noop} />
      </Group>
    </Sheet>
  ),
  play: async ({ canvas }) => {
    const buttons = canvas.getAllByRole('button', { name: /^New session/ });
    await expect(buttons).toHaveLength(3);
    await expect(buttons[0]).toBeEnabled();
    await expect(buttons[1]).toBeDisabled();
    await expect(buttons[1]).toHaveAttribute('aria-busy', 'true');
    await expect(buttons[2]).toBeDisabled();

    const chosen = canvas.getByRole('button', { name: 'tower' });
    const unread = canvas.getByRole('button', { name: /^macbook-pro-16-work\s*4 unread$/ });
    const down = canvas.getByRole('button', { name: 'Reconnect to mini' });
    await expect(chosen).toHaveAttribute('aria-pressed', 'true');
    await expect(unread).toHaveAttribute('aria-pressed', 'false');
    await expect(down).not.toHaveAttribute('aria-pressed');

    await userEvent.click(unread);
    await expect(unread).toHaveAttribute('aria-pressed', 'true');
    await expect(chosen).toHaveAttribute('aria-pressed', 'false');

    await userEvent.click(down);
    await expect(down).not.toHaveAttribute('aria-pressed');
    await expect(unread).toHaveAttribute('aria-pressed', 'true');
  },
};

function SettingsChoiceDemo() {
  const [open, setOpen] = useState(true);
  const [engine, setEngine] = useState('piper');
  return (
    <div className="grid w-full grid-cols-1 divide-y divide-dialog-hint/30">
      <div className="grid bg-input">
        <SettingsChoiceDisclosure
          title="Piper (gateway)"
          sub="ready"
          isSelected={engine === 'piper'}
          isOpen={open}
          controls="story-piper-settings"
          onSelect={() => setEngine('piper')}
          onToggle={() => setOpen((one) => !one)}
        />
        {open && (
          <p id="story-piper-settings" className="px-3 py-2 font-mono text-meta text-dialog-hint">
            English · downloaded
          </p>
        )}
      </div>
      <div className="grid bg-input">
        <SettingsChoiceDisclosure
          title="This device"
          sub="system TTS"
          isSelected={engine === 'device'}
          isOpen={false}
          controls="story-device-settings"
          onSelect={() => setEngine('device')}
          onToggle={() => undefined}
        />
        <p id="story-device-settings" hidden>
          System voice settings
        </p>
      </div>
    </div>
  );
}

/** A SETTINGS PANEL IS ROWS, and a row is a question with its answer beside it. */
export const SettingRows: Story = {
  render: () => (
    <Sheet>
      <Group of="A setting that opens, and the value it already holds">
        <SettingsDisclosure label="Voice" value="Piper English" isOpen={false} className="w-full" />
      </Group>
      <Group of="A group of choices, one of them opened">
        <SettingsChoiceGroup label="TTS engines" isFramed>
          <SettingsChoiceDemo />
        </SettingsChoiceGroup>
      </Group>
      <Group of="The switch that speaks for one machine">
        <NotifyConnectionSwitch machine={STORY_MACHINES[0].name} isOn onClick={noop} />
        <NotifyConnectionSwitch
          machine={STORY_MACHINES[1].name}
          isOn={false}
          isChecking
          onClick={noop}
        />
      </Group>
    </Sheet>
  ),
  play: async ({ canvas }) => {
    for (const button of canvas.getAllByRole('button', { name: /^Settings for/ })) {
      await userEvent.click(button);
    }
    await userEvent.click(canvas.getByText('This device'));
    await expect(canvas.getByText('This device').closest('button')).toHaveAttribute(
      'aria-pressed',
      'true',
    );
    await expect(canvas.getByText('Piper (gateway)').closest('button')).toHaveAttribute(
      'aria-pressed',
      'false',
    );
  },
};

/**
 * EVERY SURFACE THAT OPENS OVER ANOTHER WEARS THE SAME BAND. There is one dialog
 * header in this app; a `fit` sheet is a SIZE of the same modal, not a second one.
 * These stories paint over the whole frame on purpose — a dialog photographed on
 * white paper never shows whether it reads as an interruption.
 */
export const Dialogs: Story = {
  render: () => (
    <Modal size="fit" onDismiss={noop}>
      <DialogFrame
        title="Delete this session?"
        subtitle={STORY_SESSION.title}
        actions={<BandButton isPrimary>Delete</BandButton>}
        closeLabel="Close the delete dialog"
        onClose={noop}
      >
        <div className="p-4">
          <ConfirmRow
            question={`Delete ${STORY_SESSION.title}?`}
            cost="61 turns and every artifact go with it."
            confirmLabel="Delete"
            onKeep={noop}
            onConfirm={noop}
          />
        </div>
      </DialogFrame>
    </Modal>
  ),
};

const reviewModes = [
  { value: 'off', label: 'Off' },
  { value: 'human', label: 'Governed by human' },
  { value: 'automatic', label: 'Automatic' },
];

/** Closed, saving, empty and unavailable choices use the same production picker. */
function ChoiceControls() {
  const [mode, setMode] = useState('human');
  return (
    <Sheet>
      <Group of="Select — review mode">
        <Input aria-label="Review name" defaultValue="Companion" className="min-w-0 flex-1" />
        <Select
          aria-label="Review mode"
          value={mode}
          onValueChange={setMode}
          options={reviewModes}
        />
        <Button variant="secondary">Save review</Button>
      </Group>
      <Group of="Select — saving">
        <Select
          aria-label="Saving review mode"
          value="human"
          onValueChange={noop}
          options={reviewModes}
          disabled
          aria-busy
        />
      </Group>
      <Group of="Select — no choices available">
        <Select aria-label="Unavailable model" value="" onValueChange={noop} options={[]} />
      </Group>
      <Group of="Select — one unavailable choice">
        <Select
          aria-label="Sample mode"
          value="auto"
          onValueChange={noop}
          options={[
            { value: 'auto', label: 'Automatic' },
            { value: 'safe', label: 'Safe · not installed', disabled: true },
            { value: '', label: 'Off' },
          ]}
        />
      </Group>
    </Sheet>
  );
}

export const OpenChoices: Story = {
  render: () => <ChoiceControls />,
  play: async ({ canvas, canvasElement }) => {
    const page = within(canvasElement.ownerDocument.body);
    const trigger = canvas.getByRole('combobox', { name: 'Review mode' });
    await userEvent.click(trigger);
    const option = page.getByRole('option', { name: 'Off' });
    await userEvent.hover(option);
    await expect(page.getByRole('option', { name: 'Governed by human' })).toHaveAttribute(
      'aria-selected',
      'true',
    );
    await expect(trigger).toHaveAttribute('aria-expanded', 'true');
  },
};

/** A long list must escape a clipped modal column and fit above a bottom-edge trigger. */
function LongChoicesInDialog() {
  const [value, setValue] = useState('');
  const [open, setOpen] = useState(true);
  return open ? (
    <Modal size="fit" onDismiss={() => setOpen(false)}>
      <DialogFrame title="Project defaults" onClose={() => setOpen(false)}>
        <div className="flex justify-end overflow-hidden p-4">
          <Select
            aria-label="Project"
            className="w-64"
            value={value}
            onValueChange={setValue}
            options={[
              { value: '', label: 'Unassigned' },
              ...Array.from({ length: 30 }, (_, index) => ({
                value: String(index),
                label: `Project ${index + 1} · /workspace/companion/accessibility-and-keyboard-navigation`,
              })),
            ]}
          />
        </div>
      </DialogFrame>
    </Modal>
  ) : (
    <Button onClick={() => setOpen(true)}>Open project defaults</Button>
  );
}

export const LongChoices: Story = {
  render: () => <LongChoicesInDialog />,
  play: async ({ canvasElement }) => {
    const page = within(canvasElement.ownerDocument.body);
    const trigger = page.getByRole('combobox', { name: 'Project' });
    await userEvent.click(trigger);
    await userEvent.keyboard('{End}{Enter}');
    await expect(trigger).toHaveTextContent('Project 30');
    await userEvent.click(trigger);
    await userEvent.keyboard('{Home}{Escape}');
    await expect(trigger).toHaveTextContent('Project 30');
    await expect(trigger).toHaveFocus();
    await expect(page.getByRole('dialog', { name: 'Project defaults' })).toBeVisible();
  },
};

/** A long task shows over its row, as tall as its area allows, and never leaves that area. */
export const HoverNotes: Story = {
  render: () => (
    <div data-hover-note-bounds className="m-4 flex h-[28rem] flex-col gap-3 border border-dashed border-dialog-edge p-4 font-mono text-ui">
      <HoverNote note="Short note.">
        <span className="font-bold underline">Short</span>
      </HoverNote>
      <button type="button" className="grid w-full grid-cols-[6rem_minmax(0,1fr)] gap-x-3 border border-dialog-edge px-3 py-1 text-left">
        <span className="uppercase text-role-verify">verify</span>
        <HoverNote
          className="min-w-0"
          note={
            <Markdown compact hardBreaks>
              {[
                '- Repo `~/vis`. Follow `~/vis/AGENTS.md`: **tests only** for user-visible decisions.',
                ...Array.from({ length: 30 }, (_, index) => `- Step ${index + 1}: check the review pane at 40, 80 and 120 columns.`),
              ].join('\n')}
            </Markdown>
          }
        >
          <span className="font-bold underline">TUI review: keys, sessions, speed</span>
        </HoverNote>
      </button>
    </div>
  ),
  play: async ({ canvas, canvasElement }) => {
    const page = within(canvasElement.ownerDocument.body);
    await userEvent.hover(canvas.getByText('TUI review: keys, sessions, speed'));
    await expect(await page.findByRole('tooltip')).toBeVisible();
  },
};
