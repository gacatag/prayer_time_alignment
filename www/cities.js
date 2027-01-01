// Only committed places reach the schedule. The text field can hold an unfinished search.
function citySearch(id, remember) {
  const field = document.getElementById(id + '-search');
  const list = document.getElementById(id + '-options');
  const feedback = document.getElementById(id + '-feedback');
  let timer, pending, dirty = false, active = -1;
  let options = [];

  function close() {
    clearTimeout(timer);
    pending?.abort();
    pending = null;
    active = -1;
    options = [];
    list.replaceChildren();
    field.removeAttribute('aria-activedescendant');
    field.setAttribute('aria-expanded', 'false');
    feedback.textContent = '';
  }

  function setPlace(label, query = label) {
    close();
    dirty = false;
    field.value = label;
    Shiny.setInputValue(id, {label, query});
  }

  function commit(place = {label: field.value.trim(), query: field.value.trim()}) {
    setPlace(place.label, place.query);
    remember?.(place);
  }

  async function search(term) {
    const controller = new AbortController();
    pending = controller;
    const timeout = setTimeout(() => controller.abort(), 5000);
    try {
      const url = 'https://geocoding-api.open-meteo.com/v1/search?count=100&name=' + encodeURIComponent(term);
      const response = await fetch(url, {signal: controller.signal, credentials: 'omit', referrerPolicy: 'no-referrer'});
      if (!response.ok) throw new Error();
      const {results = []} = await response.json();
      if (pending !== controller) return;
      const normalize = s => s.normalize('NFD').replace(/\p{M}/gu, '').toLowerCase();
      const prefix = normalize(term);
      // The service also matches aliases. Prefer visible names matching the typed prefix.
      const rank = x => normalize(x.name) === prefix ? 0 : normalize(x.name).startsWith(prefix) ? 1 : 2;
      options = results.filter(x => x.feature_code?.startsWith('PPL') &&
        Number.isFinite(x.latitude) && Number.isFinite(x.longitude))
        .sort((a,b) => rank(a) - rank(b) || (b.population || 0) - (a.population || 0)).slice(0,5)
        .map(x => ({
          label: [...new Set([x.name, x.admin1, x.country].filter(Boolean))].join(', '),
          query: x.latitude + ', ' + x.longitude
        }));
      if (!options.length) {
        feedback.textContent = 'No matches. Press Enter to use your entry.';
        return;
      }
      options.forEach((place, i) => {
        const item = document.createElement('li');
        item.id = id + '-option-' + i;
        item.setAttribute('role','option');
        item.textContent = place.label;
        item.addEventListener('mousedown', e => e.preventDefault());
        item.addEventListener('click', () => commit(place));
        list.append(item);
      });
      field.setAttribute('aria-expanded','true');
    } catch {
      if (pending === controller) feedback.textContent = 'Search unavailable. Press Enter to use your entry.';
    } finally {
      clearTimeout(timeout);
    }
  }

  field.addEventListener('input', () => {
    close();
    dirty = true;
    const term = field.value.trim();
    if ([...term].length >= 3 && /\p{L}/u.test(term)) timer = setTimeout(() => search(term), 300);
  });
  field.addEventListener('keydown', e => {
    if (e.isComposing) return;
    if (e.key === 'Escape') close();
    if (e.key === 'Enter' && dirty) {
      e.preventDefault();
      commit(options[active]);
    }
    if (!options.length || !['ArrowUp','ArrowDown'].includes(e.key)) return;
    e.preventDefault();
    const down = e.key === 'ArrowDown';
    active = down ? (active + 1) % options.length : (active <= 0 ? options.length : active) - 1;
    options.forEach((_, i) => list.children[i].setAttribute('aria-selected', String(i === active)));
    field.setAttribute('aria-activedescendant', list.children[active].id);
  });
  field.addEventListener('blur', () => {
    if (dirty) commit();
  });
  return setPlace;
}
