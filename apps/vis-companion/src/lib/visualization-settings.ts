type Choice = { label: string; value: string };
export type VisualField = { id: number; label: string } & (
  | { type: 'toggle'; value: boolean }
  | { type: 'color'; value: string }
  | { type: 'range'; value: number; min: number; max: number; step: number; unit: string }
  | { type: 'select'; value: string; options: Choice[] }
);
export type VisualControls = {
  variants: string[];
  active: number;
  groups: { id: number; label: string; fields: VisualField[] }[];
};
export type VisualEdit = { variant: number } | { group: number; reset: true }
  | { group: number; field: number; value: VisualField['value'] };

const short = (value: unknown) => typeof value === 'string' && value.length <= 160;
function validField(field: VisualField) {
  if (!Number.isSafeInteger(field?.id) || !short(field.label)) return false;
  switch (field.type) {
    case 'toggle': return typeof field.value === 'boolean';
    case 'color': return short(field.value) && /^#[\da-f]{6}$/i.test(field.value);
    case 'range': return [field.value, field.min, field.max, field.step].every(Number.isFinite)
      && field.min < field.max && field.step > 0 && short(field.unit);
    case 'select': return short(field.value) && Array.isArray(field.options) && field.options.length <= 12
      && field.options.every(item => short(item?.label) && short(item?.value));
    default: return false;
  }
}

// Treat the frame like any other untrusted message source.
export function isVisualControls(data: unknown): data is VisualControls {
  const view = data as VisualControls;
  return Array.isArray(view?.variants) && view.variants.length <= 64 && view.variants.every(short)
    && Number.isInteger(view.active) && view.active >= 0 && view.active < Math.max(1, view.variants.length)
    && Array.isArray(view.groups) && view.groups.length <= 24
    && view.groups.every(group => Number.isSafeInteger(group?.id) && short(group.label)
      && Array.isArray(group.fields) && group.fields.length <= 12 && group.fields.every(validField));
}

// Only the sandbox holds the fragment's objects and callbacks.
export const VISUALIZATION_SETTINGS = `
(() => {
  const groups = [];
  let variants = [], active = 0, ready = false;
  const text = value => String(value).slice(0, 160);
  function publish() {
    if (!ready) return;
    const visible = groups.flatMap(({container, controls}, id) => {
      if (!controls.length || !container.isConnected || container.closest('section[data-variant][hidden]')) return [];
      const label = text(container.getAttribute('aria-label') || container.dataset.variant || '');
      return [{id, label, fields:controls.map(({field, obj, key}) => ({...field, value:obj[key]}))}];
    });
    parent.postMessage({visualControls:{
      variants:variants.map(section => text(section.dataset.variant)), active, groups:visible
    }}, '*');
  }
  function show(index) {
    active = index;
    variants.forEach((section, at) => { section.hidden = at !== active; });
    publish();
  }
  document.addEventListener('DOMContentLoaded', () => {
    variants = Array.from(document.querySelectorAll('body > section[data-variant]')).slice(0, 64);
    ready = true;
    show(0);
  });
  window.addEventListener('message', event => {
    const edit = event.data?.visualEdit;
    if (event.source !== parent || !edit) return;
    if (Number.isInteger(edit.variant) && variants[edit.variant]) return show(edit.variant);
    const group = groups[edit.group];
    if (!group) return;
    if (edit.reset) {
      for (const {obj,key,initial} of group.controls) obj[key] = initial;
    } else {
      const control = group.controls[edit.field];
      if (!control) return;
      control.obj[control.key] = edit.value;
    }
    group.onChange();
    publish();
  });
  window.Tweak = class {
    constructor({container, onChange}) {
      this.container = container;
      this.onChange = onChange;
      this.controls = [];
      groups.push(this);
    }
    addSlider(obj, key, options) {
      const {min, max, step = 1, unit = ''} = options;
      this.add(obj, key, options, {type:'range', min, max, step, unit:text(unit)});
    }
    addColorPicker(obj, key, options) { this.add(obj, key, options, {type:'color'}); }
    addToggle(obj, key, options) { this.add(obj, key, options, {type:'toggle'}); }
    addSelect(obj, key, options) {
      this.add(obj, key, options, {type:'select', options:options.options.slice(0, 12).map(item =>
        ({label:text(item.label ?? item), value:text(item.value ?? item)}))});
    }
    add(obj, key, options, field) {
      if (this.controls.length >= 12) return;
      field.id = this.controls.length;
      field.label = text(options?.label || key);
      this.controls.push({obj, key, initial:obj[key], field});
      publish();
    }
  };
})();
`;
