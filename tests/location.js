const assert = require('node:assert/strict');
const vm = require('node:vm');
const source = require('node:fs').readFileSync('www/location.js', 'utf8');

function start(saved, result) {
  const handlers = {};
  const field = {value: '', addEventListener(name, fn) { handlers[name] = fn; }};
  const status = {};
  const button = {addEventListener(name, fn) { this.click = fn; }};
  const geo = {getCurrentPosition(success, failure) { this.success = success; this.failure = failure; }};
  const storage = {getItem: () => saved, setItem(_, value) { this.saved = value; }};
  let requests = 0;
  vm.runInNewContext(source, {
    document: {getElementById: id => ({local: field, locate: button}[id] || status)},
    $: () => ({one: (_, fn) => fn(), val(value) { field.value = value; return this; }, trigger() {}}),
    Shiny: {setInputValue() {}}, localStorage: storage, navigator: {geolocation: geo},
    fetch: async () => { requests++; return {ok: !!result, json: () => result}; },
    setTimeout, clearTimeout, AbortController,
    Intl: {DateTimeFormat: () => ({resolvedOptions: () => ({timeZone: 'Europe/Helsinki'})})}
  });
  return {field, handlers, status, button, geo, storage, requests};
}

const city = {city: 'Rovaniemi', country: 'Finland'};
const ip = start(null, city);
const fallback = start();
const manual = start(null, city);
manual.field.value = 'Turku';
manual.handlers.input();
manual.handlers.change();
const saved = start('Oulu');
assert.equal(saved.requests, 0);
assert.equal(saved.geo.success, undefined);
saved.button.click();
saved.geo.failure({code: 1});
assert.equal(saved.field.value, 'Oulu');
assert.match(saved.status.textContent, /denied/);
for (const [code, reason] of [[2, /determine/], [3, /timed out/]]) {
  saved.button.click();
  saved.geo.failure({code, message: 'Test detail'});
  assert.match(saved.status.textContent, reason);
  assert.match(saved.status.textContent, /Test detail/);
  assert.equal(saved.field.value, 'Oulu');
  assert.equal(saved.button.disabled, false);
}
saved.button.click();
saved.geo.success({coords: {latitude: 66.50234, longitude: 25.72812}});
assert.equal(saved.field.value, '66.502, 25.728');
assert.equal(saved.storage.saved, undefined);
setImmediate(() => {
  assert.equal(ip.field.value, 'Rovaniemi, Finland');
  assert.equal(fallback.field.value, 'Helsinki, Finland');
  assert.equal(manual.field.value, 'Turku');
  assert.equal(manual.storage.saved, 'Turku');
});
