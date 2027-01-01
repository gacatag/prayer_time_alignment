$(document).one('shiny:connected', function () {
  const field = document.getElementById('local-search');
  const button = document.getElementById('locate');
  const status = document.getElementById('location-status');
  const key = 'adhaan.homeCity';
  let revision = 0;

  const setHome = citySearch('local', save);
  citySearch('reference')('Mecca, Saudi Arabia');

  function select(value, message, query) {
    setHome(value, query);
    status.textContent = message;
  }

  // An edit supersedes any pending IP or browser result.
  field.addEventListener('input', () => {
    revision++;
    button.disabled = false;
    status.textContent = '';
  });
  function save({label: city, query}) {
    try {
      if (!city) localStorage.removeItem(key);
      else if (/[\p{L}]/u.test(city)) {
        localStorage.setItem(key, query === city ? city : JSON.stringify({label: city, query}));
        status.textContent = 'City saved in this browser.';
      }
    } catch {
      status.textContent = 'City preferences unavailable in this browser.';
    }
  }

  button.addEventListener('click', () => {
    if (!navigator.geolocation) {
      status.textContent = 'This browser cannot request location here. Use HTTPS or localhost.';
      return;
    }
    const current = ++revision;
    button.disabled = true;
    status.textContent = 'Finding your location…';
    navigator.geolocation.getCurrentPosition(({coords}) => {
      if (current !== revision) return;
      button.disabled = false;
      select(coords.latitude.toFixed(3) + ', ' + coords.longitude.toFixed(3),
        'Using browser coordinates for this visit.');
    }, error => {
      if (current !== revision) return;
      button.disabled = false;
      const reasons = {
        1: 'Permission denied. Check location access in your browser settings.',
        2: 'Your browser could not determine your position. Try another browser or enter your city.',
        3: 'Location lookup timed out after 30 seconds. Retry or enter your city.'
      };
      status.textContent = reasons[error.code] || 'Location lookup failed. Enter your city.';
      if (error.message) status.textContent += ' (' + error.message + ')';
    }, {timeout: 30000, maximumAge: 60000});
  });

  async function estimate() {
    const controller = new AbortController();
    const timer = setTimeout(() => controller.abort(), 3500);
    try {
      const response = await fetch('https://get.geojs.io/v1/ip/geo.json',
        {signal: controller.signal, credentials: 'omit', referrerPolicy: 'no-referrer'});
      if (!response.ok) throw new Error();
      const {city, country} = await response.json();
      if (!city || !country) throw new Error();
      if (!revision) select(city + ', ' + country, 'Estimated from your IP. Check the city.');
    } catch {
      if (revision) return;
      const zone = Intl.DateTimeFormat().resolvedOptions().timeZone || '';
      const city = zone.includes('/') && !zone.startsWith('Etc/') ?
        zone.split('/').pop().replace(/_/g, ' ') : '';
      select(city && city !== 'Helsinki' ? city : 'Helsinki, Finland',
        city ? 'Estimated from your time zone. Check the city.' : 'Default city. Enter your own city.');
    } finally {
      clearTimeout(timer);
    }
  }

  let saved;
  try { saved = localStorage.getItem(key); } catch {}
  if (field.value) setHome(field.value);
  else if (saved) {
    let place;
    try { place = JSON.parse(saved); } catch {} // Older versions saved plain city names.
    select(place?.label || saved, 'Saved city. Clear the field to forget it.', place?.query);
  }
  else estimate();
  Shiny.setInputValue('ready', new Date().toLocaleDateString('sv-SE'));
});
