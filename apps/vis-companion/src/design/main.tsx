import { createRoot } from 'react-dom/client';
import { normalizeThemePref } from '../lib/storage';
import { followSystemTheme, paintThemePref } from '../lib/theme';
import { Design } from './Design';
import '../index.css';

const theme = normalizeThemePref(new URLSearchParams(location.search).get('theme'));
paintThemePref(theme);
followSystemTheme();
createRoot(document.getElementById('root')!).render(<Design initial={theme} />);
