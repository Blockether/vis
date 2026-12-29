/**
 * Centre the new-session cue instead of the turns. While the live phase line stands under the
 * transcript (`isLive`), the end keeps less space. The saved reply footer and the wider
 * end fill the gap when the phase line leaves.
 */
export function transcriptColumnClass({ empty, isLive = false }: { empty: boolean; isLive?: boolean }): string {
  const end = isLive ? 'pb-(--layout-xs) sm:pb-(--layout-md)' : 'pb-(--layout-lg) sm:pb-(--layout-xxl)';
  return `transcript-column edge-start edge-end bleed-area mx-auto min-h-full w-full max-w-3xl mouse:max-w-6xl ${
    empty ? 'flex flex-col py-(--layout-lg) sm:py-(--layout-xxl)' : `flex flex-col ${end}`
  }`;
}
