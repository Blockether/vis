// Runs in the main frame of an isolated browser world. Never return field values.
if (!window.isSecureContext || window !== window.top || document.visibilityState !== 'visible'
    || location.origin !== site || location.href !== address) return false;
const visible = field => !field.matches(':disabled') && !field.readOnly
  && (field.checkVisibility ? field.checkVisibility({ checkOpacity: true, checkVisibilityCSS: true, opacityProperty: true, visibilityProperty: true })
    : getComputedStyle(field).visibility === 'visible' && getComputedStyle(field).opacity !== '0')
  && field.getBoundingClientRect().width > 0 && field.getBoundingClientRect().height > 0;
const fields = [...document.querySelectorAll('input')].filter(visible);
const passwords = fields.filter(field => field.type === 'password');
if (passwords.length !== 1) return false;
const password = passwords[0];
const form = password.form;
if (!form || form.method !== 'post' || new URL(form.action, location.href).origin !== site
    || password.value || password.autocomplete.includes('new-password')) return false;
const users = fields.filter(field => field.form === form && ['email', 'text', 'tel'].includes(field.type)
  && !field.autocomplete.includes('one-time-code'));
const named = users.filter(field => field.autocomplete.includes('username') || field.type === 'email');
const choices = named.length ? named : users;
if (choices.length !== 1) return false;
const user = choices[0];
if (user.value && user.value !== login) return false;
if (user.maxLength >= 0 && user.maxLength < login.length) return false;
if (password.maxLength >= 0 && password.maxLength < secret.length) return false;
user.value = login;
password.value = secret;
for (const field of [user, password]) {
  field.dispatchEvent(new Event('input', { bubbles: true }));
  field.dispatchEvent(new Event('change', { bubbles: true }));
}
return true;
