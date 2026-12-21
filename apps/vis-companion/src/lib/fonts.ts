function pair(value: string, label: string, text: string, code: string, spacing: 'Sans' | 'Mono' = 'Sans') {
  return { value, label, text, code, spacing };
}

export const FONT_PAIRS = [
  pair('jetbrains-fira', 'Main', 'JetBrains Mono', 'Fira Code', 'Mono'),
  pair('braille-mono', 'Braille Mono', 'Atkinson Hyperlegible Mono', 'Atkinson Hyperlegible Mono', 'Mono'),
  pair('geist-mono', 'Vector', 'Geist Mono', 'Geist Mono', 'Mono'),
  pair('plex-mono', 'Relay', 'IBM Plex Mono', 'IBM Plex Mono', 'Mono'),
  pair('dm-mono', 'Signal', 'DM Mono', 'DM Mono', 'Mono'),
  pair('fira-code', 'Forge', 'Fira Code', 'Fira Code', 'Mono'),
  pair('braille', 'Braille', 'Atkinson Hyperlegible Next', 'Atkinson Hyperlegible Mono'),
  pair('geist', 'Geist', 'Geist Sans', 'Geist Mono'),
  pair('dm-fira', 'Ember', 'DM Sans', 'Fira Code'),
  pair('dm-jetbrains', 'Orbit', 'DM Sans', 'JetBrains Mono'),
  pair('dm-plex', 'Atlas', 'DM Sans', 'IBM Plex Mono'),
  pair('dm-sans', 'Studio', 'DM Sans', 'DM Mono'),
  pair('schibsted-grotesk', 'Gazette', 'Schibsted Grotesk', 'Geist Mono'),
  pair('manrope', 'Terminal', 'Manrope', 'JetBrains Mono'),
  pair('rubik', 'Arcade', 'Rubik', 'Fira Code'),
  pair('nunito', 'Journal', 'Nunito', 'IBM Plex Mono'),
];
