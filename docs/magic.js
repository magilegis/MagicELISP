'use strict';
const el = id => document.getElementById(id);
const root = 'https://github.com/magilegis/MagicELISP/blob/v0.3.10.1/';
const media = window.matchMedia('(prefers-color-scheme: dark)');
function setTheme(theme) {
  document.documentElement.dataset.theme = theme;
  el('theme').setAttribute('aria-pressed', theme === 'dark');
}
const saved = document.documentElement.dataset.theme;
setTheme(saved || (media.matches ? 'dark' : 'light'));
let manual = !!saved;
media.addEventListener('change', () => {
  if (!manual) setTheme(media.matches ? 'dark' : 'light');
});
el('theme').onclick = () => {
  manual = true;
  const theme = document.documentElement.dataset.theme === 'dark' ? 'light' : 'dark';
  setTheme(theme);
  try { localStorage.setItem('magic-theme', theme); } catch {}
};

// Fixed examples illustrate short-circuit evaluation. No file or provider access.
let drawing = true, forBook = true;
function renderSorter() {
  const active = {ascii: drawing, png: !drawing, book: forBook, archive: !forBook};
  for (const [id, value] of Object.entries(active)) {
    el(id).setAttribute('aria-pressed', value);
  }
  el('known').classList.toggle('path', !drawing);
  el('fallback').classList.toggle('path', drawing);
  el('route').textContent = drawing ? 'Atom suggests' : 'Lisp returns · Atom skipped';
  el('destination').textContent = drawing && !forBook ? 'text/' : 'images/';
}
el('png').onclick = () => { drawing = false; renderSorter(); };
el('ascii').onclick = () => { drawing = true; renderSorter(); };
el('book').onclick = () => { forBook = true; renderSorter(); };
el('archive').onclick = () => { forBook = false; renderSorter(); };
renderSorter();

function copyForm(button, form) {
  el(button).onclick = async () => {
  try {
    await navigator.clipboard.writeText(el(form).textContent);
    el(button).textContent = 'Copied!';
  } catch {
    const selection = window.getSelection(), range = document.createRange();
    range.selectNodeContents(el(form));
    selection.removeAllRanges();
    selection.addRange(range);
    el(button).textContent = 'Selected · copy manually';
  }
};

}
copyForm('copy', 'form');
copyForm('copy-sample', 'sample');

function add(parent, tag, text) {
  const node = document.createElement(tag);
  if (text) node.textContent = text;
  parent.append(node);
  return node;
}
const filters = ['family', 'kind'];
for (const key of filters) {
  for (const value of [...new Set(data.map(d => d[key]))].sort()) {
    add(el(key), 'option', value).value = value;
  }
}
function appendOperation(d) {
  const item = add(el('rows'), 'details');
  item.className = 'op';
  const summary = add(item, 'summary'), label = add(summary, 'span');
  add(label, 'code', d.name);
  add(label, 'small', d.family + ' / ' + d.kind);
  add(summary, 'span', d.description);
  const detail = add(item, 'div');
  add(detail, 'pre', (d.kind === 'atom' ? 'Holes  ' : 'Arguments  ') +
    (d.args || '—') + (d.tier ? '\nTier   ' + d.tier : ''));
  add(detail, 'a', 'Read source').href = root + d.path;
  if (d.template) add(detail, 'a', 'Open template').href =
    root + 'library/templates/t_' + d.template + '/structure.jsonl';
}
let matches;
function display(all = false) {
  const start = el('rows').querySelectorAll('.op').length;
  const end = all ? matches.length : Math.min(12, matches.length);
  matches.slice(start, end).forEach(appendOperation);
  el('more').hidden = end === matches.length;
  el('more').textContent = 'Show all ' + matches.length + ' matches';
  el('total').textContent = end + ' of ' + matches.length + ' operations';
  if (all) el('rows').children[start]?.querySelector('summary')?.focus();
}
function show() {
  const words = el('q').value.toLowerCase().trim().split(/\s+/);
  matches = data.filter(d => filters.every(k => !el(k).value || el(k).value === d[k]) &&
    words.every(w => [d.name, d.args, d.description, d.family, d.kind, d.tier].join(' ').toLowerCase().includes(w)));
  el('rows').replaceChildren();
  if (!matches.length) add(el('rows'), 'p', 'No matches. Try “evidence”, “reply” or “source”.');
  display();
}
el('more').onclick = () => display(true);
for (const id of [...filters, 'q']) el(id).oninput = show;
el('reset').onclick = () => {
  for (const id of [...filters, 'q']) el(id).value = '';
  show();
  el('q').focus();
};
show();
