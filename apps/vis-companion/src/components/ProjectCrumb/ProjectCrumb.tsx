import { type MouseEvent } from 'react';
import { FolderIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { LIST_MARK } from '@/lib/ui/navigator-style';

// Put the focus ring around the full project title cell.
const PROJECT_DISCLOSURE_CLASS =
  'absolute inset-0 focus-visible:outline-none focus-visible:ring-(length:--focus-thin-width) focus-visible:ring-inset focus-visible:ring-white';

/** The name is the whole title: never a path. */
export function ProjectCrumb({
  name,
  hasNews,
  disclosure,
}: {
  name: string;
  hasNews: boolean;
  /** The fold to expose, or null when this project has no session list. */
  disclosure: {
    isOpen: boolean;
    /** Takes the click, so a Shift or Command click can select the project instead. */
    onToggle: (event: MouseEvent<HTMLButtonElement>) => void;
    /** What the fold is called to a screen reader: `Collapse vis`. */
    label: string;
  } | null;
}) {
  return (
    <span className="relative flex min-w-0 flex-1 items-center py-(--layout-xs) pl-(--layout-gutter) pr-(--layout-xs)">
      {disclosure && (
        <Button
          variant="plain"
          nativeClick
          className={PROJECT_DISCLOSURE_CLASS}
          type="button"
          aria-expanded={disclosure.isOpen}
          aria-label={disclosure.label}
          onClick={disclosure.onToggle}
        />
      )}
      <span role={hasNews ? 'img' : undefined} aria-label={hasNews ? 'New' : undefined} aria-hidden={!hasNews}
        className={`pointer-events-none mr-(--layout-gap) ${LIST_MARK} [&_svg]:size-(--icon-row)`}>
        <FolderIcon open={disclosure?.isOpen ?? false} hasNews={hasNews} />
      </span>
      <span className="pointer-events-none relative mr-auto min-w-0 max-w-[var(--project-title-width)] flex-1 truncate type-navigation-detail emphasis-heading text-white" title={name}>
        {name}
      </span>
    </span>
  );
}
