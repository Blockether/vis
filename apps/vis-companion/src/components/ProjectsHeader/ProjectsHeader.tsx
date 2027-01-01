import { Button } from '@/components/Button/Button';
import { FolderPlusIcon, CollapseAllIcon, ExpandAllIcon, DropdownChevronIcon } from '@/components/Icons/Icons';
import { DropdownMenu } from '@/components/DropdownMenu/DropdownMenu';

/**
 * The caption over every project, with the list's own verbs beside it: its view options
 * and the plus that adds a project. The plus lives here, over the list it adds to.
 */
export function ProjectsHeader({
  onFoldAll,
  add,
}: {
  /** Fold or open every project on the list. */
  onFoldAll: (open: boolean) => void;
  /** The add-project button, when a machine can take one. */
  add?: { machine: string; open: (anchor: HTMLElement) => void };
}) {
  return (
    <div
      role="group"
      aria-label="Projects"
      className="flex project-row-height shrink-0 items-center gap-(--layout-xs) bg-panel pl-(--layout-gutter)"
    >
      <span className="flex min-w-0 flex-1 items-center">
        <DropdownMenu
          label="Project list options"
          variant="band"
          align="start"
          className="project-row-height gap-(--layout-xs) face-app type-navigation-section emphasis-label text-dialog-hint"
          icon={<span className="flex items-center gap-(--layout-xs)">Projects<DropdownChevronIcon className="size-(--icon-mark)!" /></span>}
          items={[
            { id: 'collapse', label: 'Collapse all projects', icon: <CollapseAllIcon className="size-(--icon-row)" /> },
            { id: 'expand', label: 'Expand all projects', icon: <ExpandAllIcon className="size-(--icon-row)" /> },
          ]}
          onSelect={(id) => onFoldAll(id === 'expand')}
        />
      </span>
      <span className="flex shrink-0 items-center pr-(--layout-gutter) row-reach">
        {add && (
          <Button
            size="icon"
            variant="plain"
            aria-label={`New project on ${add.machine}`}
            title={`New project on ${add.machine} — choose its folder`}
            onClick={event => add.open(event.currentTarget)}
          >
            <FolderPlusIcon className="size-(--icon-action)" />
          </Button>
        )}
      </span>
    </div>
  );
}
