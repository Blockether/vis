import { renderer } from './renderer';
import { sdkPages } from './sdkPages';

const page = sdkPages(JSON.parse(document.getElementById('catalog')!.textContent));
const render = renderer();
function show() { render(page(new URL(location.href))); }
window.addEventListener('hashchange', show);
show();
