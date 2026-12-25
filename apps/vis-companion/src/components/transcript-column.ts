/**
 * Centre the new-session cue instead of the turns. While the live phase line stands under the
 * transcript (`isLive`), the end keeps less space. At the end of the turn that line gives 35 px
 * back and the saved footer of the reply takes 24 px: the wider end takes the rest, so the lines
 * on screen stay where they are.
 */
export function transcriptColumnClass({ empty, isLive = false }: { empty: boolean; isLive?: boolean }): string {
  const end = isLive ? 'pb-(--layout-xs) sm:pb-(--layout-md)' : 'pb-(--layout-lg) sm:pb-(--layout-xxl)';
  return `transcript-column edge-reading edge-start edge-end mx-auto min-h-full w-full max-w-3xl mouse:max-w-6xl ${
    empty ? 'flex flex-col py-(--layout-lg) sm:py-(--layout-xxl)' : `flex flex-col ${end}`
  }`;
}
