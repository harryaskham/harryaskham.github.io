// The generated anchors are the directory and work without a viewer, too.
(() => {
  'use strict';
  const $ = (s, el = document) => el.querySelector(s);
  const $$ = (s, el = document) => [...el.querySelectorAll(s)];
  const body = document.body, q = $('#q'), view = $('#view'), atlas = $('#atlas');
  const homeTitle = document.title;
  const narrow = matchMedia('(max-width: 720px)');
  const store = {
    get(k) { try { return localStorage.getItem(k); } catch { return null; } },
    set(k, v) { try { localStorage.setItem(k, v); } catch { /* private window */ } }
  };
  const plain = e => !e.button && !e.metaKey && !e.ctrlKey && !e.altKey && !e.shiftKey;
  const normal = s => s.toLowerCase().normalize('NFKD').replace(/\p{M}/gu, '').replace(/[-_/]+/g, ' ').trim();
  const directory = new Map();
  for (const li of $$('.group li')) {
    const key = li.dataset.name;
    directory.set(key, {
      key, row: li, title: $('.path', li).textContent, url: $('.go', li).href,
      source: li.dataset.source, terms: normal(li.dataset.find)
    });
  }
  // Only materialise visible experiment rows, not hundreds of links on every visit.
  const experiments = Object.entries(JSON.parse($('#catalogue').textContent)).map(([slug, data]) => {
    const [title, group, summary] = data;
    const key = 'playground/' + slug;
    const entry = { key, title, group, summary, terms: normal([key, ...data].join(' ')), url: `https://a.skh.am/${key}/` };
    directory.set(key, entry);
    return entry;
  });
  const entries = [...directory.values()];
  for (const entry of entries) {
    entry.name = normal(entry.title);
    entry.identity = normal(entry.title + ' ' + entry.key);
    entry.slug = normal(entry.key.split('/').pop());
  }
  // Keep monograms usable without a network or a favicon.
  $('#lists').addEventListener('error', e => { if (e.target.matches('.ico img')) e.target.remove(); }, true);
  for (const img of $$('.ico img')) if (img.complete && !img.naturalWidth) img.remove();

  let current, collection = 'sites', matches = [], rendered = 0;
  const lists = $('#lists');
  function rowFor(entry) {
    if (entry.row) return entry.row.cloneNode(true);
    const li = document.createElement('li');
    li.dataset.name = entry.key;
    li.innerHTML = '<a class="go"><span class="ico"></span><span class="path"></span><span class="title"></span></a>';
    $('.go', li).href = entry.url;
    $('.go', li).title = entry.summary;
    $('.ico', li).dataset.letter = entry.title[0];
    $('.path', li).textContent = entry.title;
    $('.title', li).textContent = `${entry.group}  /  ${entry.summary}`;
    const out = $('.out', $('#sites')).cloneNode(true);
    out.href = entry.url;
    out.setAttribute('aria-label', `Open ${entry.title} in a new tab`);
    li.append(out);
    return li;
  }
  function appendPage() {
    const list = $(q.value.trim() ? '#results ul' : '#apps ul');
    const slice = matches.slice(rendered, rendered + 50);
    list.append(...slice.map(rowFor));
    rendered += slice.length;
    $('#more').hidden = rendered === matches.length;
  }
  $('#more').onclick = () => {
    const first = rendered;
    appendPage();
    visible()[first]?.focus();
  };
  function score(entry, query, words) {
    if (entry.key.toLowerCase() === q.value.trim().toLowerCase().replace(/^\//, '')) return 0;
    if (entry.key === 'omni-cli' && query === 'omni') return 0;
    if (entry.name === query || entry.slug === query) return 1;
    if (entry.name.startsWith(query) || entry.slug.startsWith(query)) return 2;
    if (entry.name.includes(query)) return 3;
    if (words.every(w => entry.identity.includes(w))) return 4;
    return entry.group ? 6 : 5;
  }
  function filter() {
    const query = normal(q.value);
    const active = q.value.trim() ? 'results' : collection;
    for (const name of ['sites', 'projects', 'apps', 'results']) $('#' + name).hidden = active !== name;
    for (const button of $$('[data-list]')) button.setAttribute('aria-pressed', button.dataset.list === active);
    lists.scrollTop = 0;
    $('#more').hidden = true;
    if (active === 'results' || active === 'apps') {
      const words = query.split(/\s+/);
      matches = active === 'apps' ? experiments : entries.filter(e => words.every(w => e.terms.includes(w)))
        .map(entry => ({entry, rank: score(entry, query, words)}))
        .sort((a, b) => a.rank - b.rank).map(match => match.entry);
      $('#results h2 span').textContent = matches.length;
      $('#none').hidden = matches.length !== 0;
      $('#' + active + ' ul').replaceChildren();
      rendered = 0;
      appendPage();
    }
    highlight();
  }
  function highlight() {
    for (const li of $$('li.on', lists)) li.classList.remove('on');
    if (!current) return;
    const selected = $$('.go', lists).find(a => a.parentElement.dataset.name === current.key && !a.closest('[hidden]'));
    if (selected) selected.parentElement.classList.add('on');
  }
  for (const button of $$('[data-list]')) button.onclick = () => {
    collection = button.dataset.list;
    q.value = '';
    filter();
  };
  $('#clear').onclick = () => { q.value = ''; filter(); q.focus(); };
  q.oninput = filter;
  function searchHint() { q.placeholder = narrow.matches ? 'Search' : 'Find a project…'; }
  narrow.addEventListener('change', searchHint);
  searchHint();
  q.onfocus = q.onclick = () => {
    if (narrow.matches && !current && location.hash !== '#search') location.hash = '#search';
  };
  function visible() { return $$('.go', lists).filter(a => !a.closest('[hidden]')); }
  q.addEventListener('keydown', e => {
    if (e.isComposing) return;
    if (e.key === 'ArrowDown' || e.key === 'Enter') {
      e.preventDefault();
      const first = visible()[0];
      if (!first) return;
      if (e.key === 'ArrowDown') first.focus();
      else if (e.metaKey || e.ctrlKey) window.open(first.href, '_blank', 'noopener');
      else first.click();
    } else if (e.key === 'Escape') {
      e.preventDefault();
      if (q.value) $('#clear').click();
      else q.blur();
    }
  });
  lists.addEventListener('keydown', e => {
    const li = e.target.closest('li');
    if (!li) return;
    if (e.key === 'ArrowDown' || e.key === 'ArrowUp') {
      e.preventDefault();
      const rows = visible(), i = rows.indexOf($('.go', li)), down = e.key === 'ArrowDown';
      if (down && i === rows.length - 1 && !$('#more').hidden) $('#more').click();
      else (rows[i + (down ? 1 : -1)] || (down ? null : q))?.focus();
    } else if (e.key.length === 1 && !e.metaKey && !e.ctrlKey && !e.altKey && e.key !== '[') {
      q.focus();
    }
  });

  // A stop is a normal public link plus a place in a route. No arbitrary URL from the hash.
  const chapters = $$('[data-chapter]'), journeys = $$('.journey');
  let chapter = chapters[0]?.dataset.chapter;
  const route = (id, step) => `#visit/${id}/${step}`;
  function choose(id) {
    const index = chapters.findIndex(a => a.dataset.chapter === id);
    if (index < 0) return [];
    chapter = id;
    chapters.forEach((a, i) => a.setAttribute('aria-current', i === index ? 'true' : 'false'));
    journeys.forEach((article, i) => { article.hidden = i !== index; });
    const article = journeys[index], stops = $$('[data-stop]', article);
    $('.start', article).dataset.visit = route(id, 1);
    stops.forEach((a, i) => { a.dataset.visit = route(id, i + 1); });
    $('#home').href = '#journey/' + id;
    return stops;
  }
  function tour(id, step, stops) {
    const set = (selector, n) => {
      const a = $(selector);
      const destination = stops[n - 1];
      a.href = destination ? route(id, n) : '#journey/' + id;
      a.title = destination ? $('b', destination).textContent : 'Return to journey';
    };
    set('#prev', step - 1);
    set('#next', step + 1);
    $('#return').href = '#journey/' + id;
    $('#return').textContent = `${step} / ${stops.length}`;
    $('#return').title = 'Return to journey';
  }

  // Replace rather than push the frame's own load: browser Back follows the atlas hash.
  function show(url) {
    view.dataset.url = url;
    try { view.contentWindow.location.replace(url); } catch { view.src = url; }
  }
  let previous = '', lastFocus;
  function select() {
    let hash;
    try { hash = decodeURIComponent(location.hash.slice(1)).replace(/\/+$/, ''); } catch { hash = ''; }
    const [kind, id, n] = hash.split('/');
    const valid = chapters.some(a => a.dataset.chapter === id);
    const stops = choose(valid && (kind === 'journey' || kind === 'visit') ? id : chapter);
    const stop = kind === 'visit' && valid && stops[Number(n) - 1];
    const entry = directory.get(stop ? stop.dataset.stop : hash.replace(/^\//, ''));
    const returning = current && !entry;
    if (entry && !current) {
      lastFocus = document.activeElement;
    }
    current = entry;
    body.classList.toggle('viewing', !!entry);
    body.classList.toggle('directory', kind === 'search');
    $('.tour').hidden = !stop;
    view.hidden = !entry;
    // Keep the atlas in the layout so browser Back preserves its scroll position.
    atlas.inert = !!entry;
    highlight();
    if (entry) {
      if (stop) tour(id, Number(n), stops);
      $('#where').href = $('#open').href = entry.url;
      $('#where-path').textContent = entry.title;
      $('#where-title').textContent = entry.row ? $('.title', entry.row).textContent : entry.summary;
      $('#source').hidden = !entry.source;
      $('#source').href = entry.source || '#';
      document.title = `${entry.title} · a.skh.am/all`;
      view.title = entry.title;
      if (view.dataset.url !== entry.url) {
        body.classList.add('loading');
        show(entry.url);
      }
      if (narrow.matches || atlas.contains(document.activeElement)) $('#back').focus({preventScroll:true});
      if (!narrow.matches) $('li.on', lists)?.scrollIntoView({block:'nearest'});
    } else {
      if (view.dataset.url && view.dataset.url !== 'about:blank') show('about:blank');
      body.classList.remove('loading');
      document.title = homeTitle;
      for (const [selector, active] of [['#cinema', kind === 'films'], ['#home', !['films','search'].includes(kind)]]) {
        $(selector).setAttribute('aria-current', active ? 'page' : 'false');
      }
      if (kind === 'films') $('#films').scrollIntoView({block:'start'});
      else if (!returning || previous.startsWith('#visit/')) atlas.scrollTop = 0;
      if (returning && lastFocus?.isConnected && (!narrow.matches || kind === 'search' || !$('#index').contains(lastFocus))) {
        lastFocus.focus({preventScroll:true});
      }
    }
    previous = location.hash || '#journeys';
  }
  // Mark only entries we pushed. A pasted deep link must not send Back offsite.
  let pushed = false;
  addEventListener('hashchange', () => {
    if (pushed) history.replaceState({atlasEntry:true}, '');
    pushed = false;
    select();
  });
  function navigate(hash) {
    if (location.hash === hash) return select();
    pushed = true;
    location.hash = hash;
  }
  for (const a of $$('.start, [data-stop], .tour a, #project')) {
    a.addEventListener('click', e => {
      if (!plain(e)) return;
      e.preventDefault();
      navigate(a.dataset.visit || a.hash);
    });
  }
  for (const a of $$('.guide a, .chapters a, .brand, .colophon a')) {
    a.addEventListener('click', e => { if (plain(e) && a.hash === location.hash) select(); });
  }
  lists.addEventListener('click', e => {
    const a = e.target.closest('.go');
    if (!a || !plain(e)) return;
    e.preventDefault();
    navigate('#/' + a.closest('li').dataset.name);
  });
  $('#back').onclick = () => {
    if (history.state?.atlasEntry) history.back();
    else navigate(!$('.tour').hidden ? '#journey/' + chapter : narrow.matches ? '#search' : '#journeys');
  };
  view.onload = () => {
    body.classList.remove('loading');
    if (!current) return;
    try {
      const url = view.contentWindow.location;
      if (url.href === 'about:blank') return;
      $('#open').href = $('#where').href = url.href;
      if (url.href !== current.url) $('#where-path').textContent = url.pathname;
      if (view.contentDocument.title) $('#where-title').textContent = view.contentDocument.title;
    } catch { /* local previews use the public links */ }
  };
  $('#reload').onclick = () => {
    body.classList.add('loading');
    try { view.contentWindow.location.reload(); } catch { view.src = view.dataset.url; }
  };

  const player = $('#player'), video = $('video', player);
  for (const film of $$('.film')) film.onclick = e => {
    if (!plain(e)) return;
    e.preventDefault();
    const project = directory.get(film.dataset.project);
    $('#project').href = '#/' + project.key;
    $('#project').textContent = `Explore ${project.title.replace(/^\//, '')} →`;
    $('#file').href = film.href;
    video.poster = $('img', film).src;
    video.src = film.href;
    video.setAttribute('aria-label', $('#film-title').textContent = $('b', film).textContent);
    player.showModal();
    video.play().catch(() => { /* native controls and direct link remain */ });
  };
  $('#close').onclick = $('#project').onclick = () => player.close();
  player.onclick = e => { if (e.target === player) player.close(); };
  player.onclose = () => { video.pause(); video.removeAttribute('src'); video.load(); };
  addEventListener('hashchange', () => { if (player.open) player.close(); });

  const dark = matchMedia('(prefers-color-scheme: dark)');
  function theme(choice) {
    const isDark = (choice || (dark.matches ? 'dark' : 'light')) === 'dark';
    document.documentElement.dataset.theme = isDark ? 'dark' : 'light';
    $('#theme use').setAttribute('href', isDark ? '#i-sun' : '#i-moon');
    $('#theme').title = isDark ? 'Light theme' : 'Dark theme';
  }
  $('#theme').onclick = () => {
    const choice = document.documentElement.dataset.theme === 'dark' ? 'light' : 'dark';
    store.set('all.theme', choice);
    theme(choice);
  };
  dark.onchange = () => theme(store.get('all.theme'));
  theme(store.get('all.theme'));

  // ── Index rail: collapse and resize ──
  function toggleRail(force) {
    const off = body.classList.toggle("norail", force);
    store.set("all.rail.hidden", off ? "1" : "");
    $("#rail").setAttribute("aria-expanded", String(!off));
  }
  $("#rail").addEventListener("click", () => toggleRail());

  const root = document.documentElement;
  const clamp = (w) => Math.round(Math.max(220, Math.min(w, 560, innerWidth - 320)));
  const setWidth = (w) => { root.style.setProperty("--rail", `${clamp(w)}px`); };
  addEventListener('resize', () => { if (!narrow.matches) setWidth(Number(store.get('all.rail.width')) || 304); });
  const saved = Number(store.get("all.rail.width"));
  if (saved) setWidth(saved);
  if (store.get("all.rail.hidden")) toggleRail(true);

  const split = $("#split");
  split.addEventListener("pointerdown", (e) => {
    e.preventDefault();
    split.setPointerCapture(e.pointerId);
    body.classList.add("dragging");
  });
  split.addEventListener("pointermove", (e) => { if (body.classList.contains("dragging")) setWidth(e.clientX); });
  const endDrag = () => {
    if (!body.classList.contains("dragging")) return;
    body.classList.remove("dragging");
    store.set("all.rail.width", parseInt(getComputedStyle(root).getPropertyValue("--rail"), 10));
  };
  split.addEventListener("pointerup", endDrag);
  split.addEventListener("pointercancel", endDrag);
  split.addEventListener("dblclick", () => { root.style.removeProperty("--rail"); store.set("all.rail.width", ""); });
  split.addEventListener("keydown", (e) => {
    if (e.key !== "ArrowLeft" && e.key !== "ArrowRight") return;
    e.preventDefault();
    const now = $(".index").getBoundingClientRect().width;
    setWidth(now + (e.key === "ArrowRight" ? 24 : -24));
    store.set("all.rail.width", parseInt(getComputedStyle(root).getPropertyValue("--rail"), 10));
  });


  addEventListener('keydown', e => {
    if (player.open || e.target.matches('input, textarea, [contenteditable]') || e.metaKey || e.ctrlKey || e.altKey) return;
    if (e.key === '/') {
      e.preventDefault();
      if (narrow.matches) location.hash = '#search';
      else if (body.classList.contains('norail')) toggleRail(false);
      requestAnimationFrame(() => { q.focus(); q.select(); });
    } else if (e.key === '[' && !narrow.matches) toggleRail();
  });
  body.classList.add('js'); // set in the page too; a cached older page has only this
  filter();
  select();
  if (!current && !narrow.matches && !('ontouchstart' in window)) q.focus({preventScroll:true});
})();
