/** The saved footer replaces the live status line. Keep the same bottom inset through the swap. */
export function transcriptColumnClass({ empty }: { empty: boolean }): string {
  return `transcript-column edge-start edge-end bleed-area mx-auto min-h-full w-full max-w-3xl mouse:max-w-6xl ${
    empty ? 'flex flex-col py-(--layout-lg) sm:py-(--layout-xxl)' : 'flex flex-col pb-(--layout-lg) sm:pb-(--layout-xxl)'
  }`;
}
