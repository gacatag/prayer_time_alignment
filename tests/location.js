const assert = require('node:assert/strict');
const vm = require('node:vm');
const source = ['cities','location'].map(file => require('node:fs').readFileSync('www/' + file + '.js', 'utf8')).join('\n');

function start(saved, result) {
  function element() {
    return {
      value: '', handlers: {}, children: [],
      addEventListener(name, fn) { (this.handlers[name] ??= []).push(fn); },
      fire(name, key) { this.handlers[name].forEach(fn => fn({key, preventDefault() {}})); },
      setAttribute() {}, removeAttribute() {}, replaceChildren() { this.children = []; },
      append(child) { this.children.push(child); }
    };
  }
  const elements = {};
  const getElementById = id => elements[id] ??= element();
  const field = getElementById('local-search');
  const status = getElementById('location-status');
  const button = getElementById('locate');
  const inputs = {};
  const geo = {getCurrentPosition(success, failure) { this.success = success; this.failure = failure; }};
  const storage = {getItem: () => saved, setItem(_, value) { this.saved = value; }};
  let requests = 0;
  vm.runInNewContext(source, {
    document: {getElementById, createElement: element},
    $: () => ({one: (_, fn) => fn(), val(value) { field.value = value; return this; }, trigger() {}}),
    Shiny: {setInputValue(id, place) { inputs[id] = place; }}, localStorage: storage, navigator: {geolocation: geo},
    fetch: async () => { requests++; return {ok: !!result, json: () => result}; },
    setTimeout, clearTimeout, AbortController,
    Intl: {DateTimeFormat: () => ({resolvedOptions: () => ({timeZone: 'Europe/Helsinki'})})}
  });
  return {field, elements, inputs, status, button, geo, storage, requests};
}

const city = {city: 'Rovaniemi', country: 'Finland'};
const ip = start(null, city);
const fallback = start();
const manual = start(null, city);
manual.field.value = 'Turku';
manual.field.fire('input');
manual.field.fire('blur');
const saved = start('Oulu');
assert.equal(saved.requests, 0);
assert.equal(saved.geo.success, undefined);
saved.button.fire('click');
saved.geo.failure({code: 1});
assert.equal(saved.field.value, 'Oulu');
assert.match(saved.status.textContent, /denied/);
for (const [code, reason] of [[2, /determine/], [3, /timed out/]]) {
  saved.button.fire('click');
  saved.geo.failure({code, message: 'Test detail'});
  assert.match(saved.status.textContent, reason);
  assert.match(saved.status.textContent, /Test detail/);
  assert.equal(saved.field.value, 'Oulu');
  assert.equal(saved.button.disabled, false);
}
saved.button.fire('click');
saved.geo.success({coords: {latitude: 66.50234, longitude: 25.72812}});
assert.equal(saved.field.value, '66.502, 25.728');
assert.equal(saved.storage.saved, undefined);
setImmediate(() => {
  assert.equal(ip.field.value, 'Rovaniemi, Finland');
  assert.equal(fallback.field.value, 'Helsinki, Finland');
  assert.equal(manual.field.value, 'Turku');
  assert.equal(manual.storage.saved, 'Turku');
});

const results = Array.from({length: 8}, (_, i) => ({
  name: 'Rovaniemi', admin1: 'Lapland', country: 'Finland', feature_code: 'PPLA',
  latitude: 66.5 + i, longitude: 25.7
}));
const search = start('Oulu', {results});
for (const id of ['local','reference']) {
  const field = search.elements[id + '-search'];
  field.value = 'Rova';
  field.fire('input');
}
assert.equal(search.inputs.local.query, 'Oulu');
setTimeout(() => {
  assert.equal(search.elements['local-options'].children.length, 5);
  search.field.fire('keydown', 'ArrowDown');
  search.field.fire('keydown', 'Enter');
  assert.equal(search.field.value, 'Rovaniemi, Lapland, Finland');
  assert.equal(search.inputs.local.query, '66.5, 25.7');
  assert.equal(start(search.storage.saved).inputs.local.query, '66.5, 25.7');
  search.elements['reference-options'].children[1].fire('click');
  assert.equal(search.inputs.reference.query, '67.5, 25.7');
}, 450);
