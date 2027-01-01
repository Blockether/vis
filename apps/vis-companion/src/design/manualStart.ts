import { themePalette, themeSelection } from '../lib/appearance';
import { referenceTheme } from './referenceTheme';

// The static document is readable with or without the interactive bundle.
const pref = referenceTheme();
const selection = themeSelection(pref);
const html = document.documentElement;
html.dataset.theme = themePalette(pref).id;
html.dataset.style = selection?.family.style ?? 'classic';
html.dataset.initialMode = selection?.family.Dark ? selection.mode : 'fixed';
