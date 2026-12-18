import { JSDOM } from 'jsdom';
import { expect, it } from 'vitest';
import { VISUALIZATION_SHELL } from '../src/lib/visualization';

it('switches named variants without losing local edits', async () => {
  const dom = new JSDOM(VISUALIZATION_SHELL + `
    <section data-variant="Compact"><input></section>
    <section data-variant="Detailed">Details</section>`, {
    runScripts: 'dangerously',
    beforeParse(window) {
      window.ResizeObserver = class { observe() {} };
    },
  });
  const { document } = dom.window;
  try {
    await new Promise((resolve) => document.addEventListener('DOMContentLoaded', resolve));
    const [first, second] = document.querySelectorAll('section');
    const [previous, next] = document.querySelectorAll('button');
    const menu = document.querySelector('select');
    expect(dom.window.getComputedStyle(document.querySelector('nav')).borderRadius).toBe('0px');
    expect(second.hidden).toBe(true);
    first.querySelector('input').value = 'edited';
    next.click();
    expect(first.hidden).toBe(true);
    expect(second.hidden).toBe(false);
    expect(menu.value).toBe('Detailed');
    expect(document.querySelector('output').textContent).toBe('2 / 2');
    menu.selectedIndex = 0;
    menu.dispatchEvent(new dom.window.Event('change'));
    expect(first.hidden).toBe(false);
    expect(first.querySelector('input').value).toBe('edited');
    previous.click();
    expect(menu.value).toBe('Detailed');
  } finally {
    dom.window.close();
  }
});

it('keeps design settings local to each variant and resets the active group', async () => {
  const dom = new JSDOM(VISUALIZATION_SHELL + `
    <section data-variant="First" aria-label="Layout" id="sample"></section>
    <section data-variant="Second">Other</section>
    <script>
      const sample = document.getElementById('sample');
      const state = {size:16, color:'#168a86', bold:false, align:'left'};
      const t = new Tweak({container:sample, onChange:()=>sample.textContent=JSON.stringify(state)});
      t.addSlider(state,'size',{label:'Size',min:12,max:28,unit:'px'});
      t.addColorPicker(state,'color',{label:'Ink'});
      t.addToggle(state,'bold',{label:'Bold'});
      t.addSelect(state,'align',{label:'Align',options:['left','right']});
    </script>`, {
    runScripts: 'dangerously',
    beforeParse(window) {
      window.ResizeObserver = class { observe() {} };
    },
  });
  const { document } = dom.window;
  try {
    await new Promise((resolve) => document.addEventListener('DOMContentLoaded', resolve));
    const panel = document.querySelector('details');
    panel.querySelector('summary').click();
    const [range, color, toggle, select] = panel.querySelectorAll('input, select');
    range.value = '21';
    color.value = '#ff9922';
    toggle.checked = true;
    select.value = 'right';
    for (const input of [range, color, toggle, select]) input.dispatchEvent(new dom.window.Event('input'));
    const read = () => JSON.parse(document.querySelector('#sample').textContent);
    expect(read()).toEqual({size:21, color:'#ff9922', bold:true, align:'right'});
    document.querySelector('[aria-label="Next variant"]').click();
    expect(panel.hidden).toBe(true);
    document.querySelector('[aria-label="Previous variant"]').click();
    expect(panel.hidden).toBe(false);
    expect(range.value).toBe('21');
    panel.querySelector('button').click();
    expect(read()).toEqual({size:16, color:'#168a86', bold:false, align:'left'});
  } finally {
    dom.window.close();
  }
});
