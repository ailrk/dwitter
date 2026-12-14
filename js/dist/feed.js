// Shared feed, filtering, rendering (KaTeX + Mermaid), and SSE stream logic.

const mermaidTheme = window.matchMedia && window.matchMedia('(prefers-color-scheme: dark)').matches
  ? 'dark' : 'neutral';
mermaid.initialize({ startOnLoad: false, theme: mermaidTheme });

function esc(s) {
  return String(s)
    .replace(/&/g, '&amp;')
    .replace(/</g, '&lt;')
    .replace(/>/g, '&gt;')
    .replace(/"/g, '&quot;');
}

function reltime(ts) {
  const s = Math.floor(Date.now() / 1000 - ts);
  if (s < 5)      return 'just now';
  if (s < 60)     return s + 's ago';
  if (s < 3600)   return Math.floor(s / 60) + 'm ago';
  if (s < 86400)  return Math.floor(s / 3600) + 'h ago';
  return new Date(ts * 1000).toLocaleDateString(undefined, { month: 'short', day: 'numeric' });
}

function fulltime(ts) {
  return new Date(ts * 1000).toLocaleString();
}

function arg(v) {
  return esc(JSON.stringify(v));
}

const filters = { tags: new Set(), docs: new Set(), sources: new Set() };
const LIMIT = 20;
let oldest = null;
let loading = false;
let exhausted = false;
const incoming = [];
let incomingCount = 0;
let es = null;
let feedOpts = {
  getWorkspace: () => 1,
  canRead: () => true,
  isFeedActive: () => true,
  emptyHint: 'Content is on its way.',
  extraDweetActions: () => '',
  onStatus: null,
  onAuthRequired: () => { location.href = '/login'; },
  canOpenDocs: () => false,   // its workspace's members may open source documents
};

function withWs(url) {
  return url + (url.includes('?') ? '&' : '?') + 'workspace=' + feedOpts.getWorkspace();
}

function hasActiveFilters() {
  return filters.tags.size > 0 || filters.docs.size > 0 || filters.sources.size > 0;
}

function filtersToQuery() {
  const params = [];
  if (filters.tags.size > 0)
    params.push('tags=' + [...filters.tags].map(encodeURIComponent).join(','));
  if (filters.docs.size > 0)
    params.push('docs=' + [...filters.docs].map(encodeURIComponent).join(','));
  // one source= per source: a feed's label is a URL and may hold commas
  filters.sources.forEach(s => params.push('source=' + encodeURIComponent(s)));
  return params.length ? '&' + params.join('&') : '';
}

function matchesFilters(msg) {
  if (filters.tags.size) {
    const tags = msg.tags || [];
    for (const t of filters.tags) if (!tags.includes(t)) return false;
  }
  if (filters.docs.size) {
    const docs = (msg.source_docs || (msg.source_doc ? [msg.source_doc] : [])).map(d => d.toLowerCase());
    if (![...filters.docs].some(q => docs.some(d => d.includes(q.toLowerCase())))) return false;
  }
  if (filters.sources.size) {
    const srcs = msg.sources || (msg.source ? [msg.source] : []);
    if (!srcs.some(l => filters.sources.has(l))) return false;
  }
  return true;
}

function resetFeed() {
  const list = document.getElementById('list');
  const sentinel = document.getElementById('sentinel');
  const banner = document.getElementById('banner');
  oldest = null;
  exhausted = false;
  loading = false;
  incoming.length = 0;
  incomingCount = 0;
  banner.classList.remove('visible');
  list.innerHTML = '';
  sentinel.innerHTML = '<div class="spinner"></div>';
  loadMore();
}

function addTagFilter(tag) {
  if (filters.tags.has(tag)) return;
  filters.tags.add(tag);
  renderFilterBar();
  resetFeed();
}

function addDocFilter(doc) {
  if (filters.docs.has(doc)) return;
  filters.docs.add(doc);
  renderFilterBar();
  resetFeed();
}

function addSourceFilter(label) {
  if (filters.sources.has(label)) return;
  filters.sources.add(label);
  renderFilterBar();
  resetFeed();
}

function removeSourceFilter(label) {
  filters.sources.delete(label);
  renderFilterBar();
  resetFeed();
}

function removeTagFilter(tag) {
  filters.tags.delete(tag);
  renderFilterBar();
  resetFeed();
}

function removeDocFilter(doc) {
  filters.docs.delete(doc);
  renderFilterBar();
  resetFeed();
}

function clearFilters() {
  filters.tags.clear();
  filters.docs.clear();
  filters.sources.clear();
  renderFilterBar();
  resetFeed();
}

function renderFilterBar() {
  const tagChips = [...filters.tags].map(t =>
    `<span class="filter-chip">#${esc(t)}<button class="chip-remove" onclick="removeTagFilter(${arg(t)})">×</button></span>`
  );
  const docChips = [...filters.docs].map(d =>
    `<span class="filter-chip">${esc(d)}<button class="chip-remove" onclick="removeDocFilter(${arg(d)})">×</button></span>`
  );
  const sourceChips = [...filters.sources].map(s =>
    `<span class="filter-chip">from ${esc(s)}<button class="chip-remove" onclick="removeSourceFilter(${arg(s)})">×</button></span>`
  );
  document.getElementById('filter-chips').innerHTML = tagChips.concat(docChips, sourceChips).join('');
  document.getElementById('filter-clear').style.display = hasActiveFilters() ? '' : 'none';
}

// ---- Content rendering ----

const katexOpts = {
  delimiters: [
    { left: '$$', right: '$$', display: true  },
    { left: '\\(', right: '\\)', display: false },
    { left: '\\[', right: '\\]', display: true  },
    { left: '$',  right: '$',  display: false },
  ],
  preProcess: text => text.replace(/\$(\d[\d,\.]*)/g, '\\$$1'),
  throwOnError: false,
};

function renderInline(text) {
  let s = esc(text);
  s = s.replace(/\*\*([^*\n]+)\*\*/g, '<strong>$1</strong>');
  return s;
}

function buildContentHtml(content) {
  const regex = /```mermaid\s*([\s\S]*?)```/g;
  let result = '';
  let last = 0;
  let match;
  while ((match = regex.exec(content)) !== null) {
    if (match.index > last) result += renderInline(content.slice(last, match.index));
    result += `<div class="dweet-diagram"><div class="mermaid">${esc(match[1].trim())}</div></div>`;
    last = match.index + match[0].length;
  }
  if (last < content.length) result += renderInline(content.slice(last));
  return result;
}

// Diagrams are rendered with mermaid.render and unique ids, queued one at a time
// as they near the viewport.
let diagramSeq = 0;
let diagramQueue = Promise.resolve();
const diagramObserver = new IntersectionObserver(entries => entries.forEach(e => {
  if (!e.isIntersecting) return;
  diagramObserver.unobserve(e.target);
  diagramQueue = diagramQueue.then(() => renderDiagram(e.target));
}), { rootMargin: '600px' });

async function renderDiagram(node) {
  await new Promise(r => setTimeout(r));
  try {
    const { svg, bindFunctions } =
      await mermaid.render('dwitter-diagram-' + (++diagramSeq), node.textContent);
    node.innerHTML = svg;
    if (bindFunctions) bindFunctions(node);
  } catch (e) {
    (node.closest('.dweet-diagram') || node).remove();
  }
}

function renderDiagrams(root) {
  for (const node of root.querySelectorAll('.mermaid:not([data-processed])')) {
    node.setAttribute('data-processed', 'true');
    diagramObserver.observe(node);
  }
}

function applyRendering(el) {
  const contentEl = el.querySelector('.dweet-content');
  if (contentEl && typeof renderMathInElement === 'function')
    renderMathInElement(contentEl, katexOpts);
  renderDiagrams(el);
}

function shareUrl(type, id) {
  const ws = feedOpts.getWorkspace();
  return location.origin + '/?id=' + id
    + (type === 'synthesis' ? '&type=synthesis' : '')
    + (ws !== 1 ? '&workspace=' + ws : '');
}

function copyShare(btn, type, id) {
  navigator.clipboard.writeText(shareUrl(type, id)).then(() => {
    btn.textContent = '✓';
    btn.classList.add('copied');
    setTimeout(() => { btn.textContent = '⤢'; btn.classList.remove('copied'); }, 1500);
  });
}

function docPositionBar(pos) {
  if (pos == null) return '';
  const pct = Math.round(pos * 100);
  const tip = `~${pct}% through the document`;
  return `<div class="doc-position" data-tip="${tip}">` +
         `<div class="doc-position-fill" style="width:${pct}%"></div></div>`;
}

function sourceLinks(labels) {
  return labels.map(l =>
    ` <span class="from" onclick="addSourceFilter(${arg(l)})">· ${esc(l)}</span>`).join('');
}

// Where a post's point comes from: its quote, its page, and for those who
// may open the document (its workspace's members), a link to that page.
function pointCite(d) {
  const c = d.cite;
  if (!c) return '';
  const where = c.page ? `p. ${c.page}` : '';
  const open = feedOpts.canOpenDocs() && d.doc_id
    ? `<a class="cite-open" href="/api/doc?id=${d.doc_id}${c.page ? '#page=' + c.page : ''}" target="_blank" rel="noopener"
          title="Open the document${c.page ? ' at this page' : ''}">open${c.page ? ' at ' + where : ''} ↗</a>`
    : (where ? `<span class="cite-page">${where}</span>` : '');
  return `<div class="point-cite"><q>${esc(c.quote)}</q>${open}</div>`;
}

// The point's fields its mode declares, beyond prose: "Date March 2021",
// "People Ann Roe, Acme"...
function pointFields(fields) {
  if (!fields || !fields.length) return '';
  return `<dl class="point-fields">${fields.map(f =>
    `<div class="point-field f-${esc(f.name)}"><dt>${esc(f.label)}</dt><dd>${esc(f.value)}</dd></div>`).join('')}</dl>`;
}

function renderDweet(d, prepend) {
  const el = document.createElement('div');
  el.className = 'dweet' + (prepend ? ' new-item' : '');

  const tags = (d.tags || []).map(t =>
    `<span class="tag" onclick="addTagFilter(${arg(t)})">#${esc(t)}</span>`
  ).join('');
  const src = d.source_doc
    ? d.source_doc.replace(/^.*[\\/]/, '').replace(/\.[^.]+$/, '')
    : '';

  el.innerHTML = `
    ${src || d.source ? `<div class="dweet-source">${src ? `<span onclick="addDocFilter(${arg(src)})">${esc(src)}</span>` : ''}${sourceLinks(d.source ? [d.source] : [])}</div>` : ''}
    <div class="dweet-content">${buildContentHtml(d.content)}</div>
    ${d.diagram ? `<div class="dweet-diagram"><div class="mermaid">${esc(d.diagram)}</div></div>` : ''}
    ${pointFields(d.fields)}
    ${pointCite(d)}
    ${docPositionBar(d.doc_position)}
    <div class="dweet-footer">
      <div class="tags">${tags}</div>
      <div class="dweet-actions">
        <div class="meta" title="${esc(fulltime(d.created_at))}">${reltime(d.created_at)}</div>
        <button class="share-btn" title="Copy link" onclick="copyShare(this,'dweet',${d.id})">⤢</button>
        ${feedOpts.extraDweetActions(d)}
      </div>
    </div>
  `;
  return el;
}

function renderSynthesis(s, prepend) {
  const el = document.createElement('div');
  el.className = 'dweet is-synthesis' + (prepend ? ' new-item' : '');

  const tags = (s.tags || []).map(t =>
    `<span class="tag" onclick="addTagFilter(${arg(t)})">#${esc(t)}</span>`
  ).join('');
  const docsHtml = (s.source_docs || []).map(d => {
    const name = d.replace(/^.*[\\/]/, '').replace(/\.[^.]+$/, '');
    return `<span onclick="addDocFilter(${arg(name)})">${esc(name)}</span>`;
  }).join(' · ');

  el.innerHTML = `
    <div class="synthesis-label">synthesis</div>
    ${docsHtml ? `<div class="dweet-source">${docsHtml}${sourceLinks(s.sources || [])}</div>` : ''}
    <div class="dweet-content">${buildContentHtml(s.content)}</div>
    ${s.diagram ? `<div class="dweet-diagram"><div class="mermaid">${esc(s.diagram)}</div></div>` : ''}
    <div class="dweet-footer">
      <div class="tags">${tags}</div>
      <div class="dweet-actions">
        <div class="meta" title="${esc(fulltime(s.created_at))}">${reltime(s.created_at)}</div>
        <button class="share-btn" title="Copy link" onclick="copyShare(this,'synthesis',${s.id})">⤢</button>
      </div>
    </div>
  `;
  return el;
}

function renderItem(item, prepend) {
  return item.type === 'synthesis' ? renderSynthesis(item, prepend) : renderDweet(item, prepend);
}

// ---- Pagination & live stream ----

async function loadMore() {
  if (loading || exhausted || !feedOpts.canRead()) return;
  const list = document.getElementById('list');
  const sentinel = document.getElementById('sentinel');
  loading = true;
  try {
    const before = oldest ? '&before=' + encodeURIComponent(oldest) : '';
    const res = await fetch(withWs(`/api/feed?limit=${LIMIT}${before}${filtersToQuery()}`));
    if (res.status === 401) { feedOpts.onAuthRequired(); return; }
    const data = await res.json();

    if (data.length === 0) {
      exhausted = true;
      sentinel.innerHTML = oldest === null ? '' : '<span>All caught up</span>';
      if (oldest === null) {
        list.innerHTML = `
          <div class="empty">
            <h2>Nothing here yet</h2>
            <p>${hasActiveFilters() ? 'No posts match the active filters.' : feedOpts.emptyHint}</p>
          </div>`;
      }
      loading = false;
      return;
    }

    data.forEach(d => {
      const el = renderItem(d, false);
      list.appendChild(el);
      applyRendering(el);
    });
    oldest = data[data.length - 1].cursor;
    if (data.length < LIMIT) {
      exhausted = true;
      sentinel.innerHTML = '<span>All caught up</span>';
    }
  } catch {
    sentinel.innerHTML = '<span>Failed to load — retrying…</span>';
    setTimeout(() => {
      sentinel.innerHTML = '<div class="spinner"></div>';
      loading = false;
      loadMore();
    }, 3000);
    return;
  }
  loading = false;
}

function connectStream() {
  if (es) es.close();
  es = new EventSource(withWs('/api/stream'));
  es.onmessage = e => {
    const msg = JSON.parse(e.data);
    if (msg.type === 'status') {
      if (feedOpts.onStatus) feedOpts.onStatus(msg);
      return;
    }
    if (msg.type !== 'dweet' && msg.type !== 'synthesis') return;
    if (!feedOpts.isFeedActive()) return;
    if (!matchesFilters(msg)) return;
    incoming.unshift(msg);
    incomingCount++;
    const banner = document.getElementById('banner');
    banner.textContent = `${incomingCount} new item${incomingCount !== 1 ? 's' : ''} — click to show`;
    banner.classList.add('visible');
  };
}

// ---- Random & shared spotlight ----

function dismissRandom() {
  const spot = document.getElementById('random-spotlight');
  const btn = document.querySelector('.random-btn');
  spot.style.display = 'none';
  if (btn) btn.classList.remove('active');
}

async function loadSharedItem() {
  const params = new URLSearchParams(location.search);
  const id = params.get('id');
  const type = params.get('type') || 'dweet';
  if (!id) return;
  try {
    const item = await fetch(`/api/item?id=${encodeURIComponent(id)}&type=${encodeURIComponent(type)}`).then(r => r.json());
    if (!item || item.error) return;
    const spot = document.getElementById('random-spotlight');
    const el = renderItem(item, false);
    el.classList.add('shared-item');
    spot.innerHTML = '';
    spot.appendChild(el);
    applyRendering(el);
    spot.style.display = '';
  } catch { /* ignore */ }
}

async function pickRandom() {
  const spot = document.getElementById('random-spotlight');
  const btn = document.querySelector('.random-btn');
  if (spot.style.display !== 'none') { dismissRandom(); return; }
  try {
    const item = await fetch(withWs('/api/random')).then(r => r.json());
    if (!item) return;
    const el = renderItem(item, false);
    spot.innerHTML = '';
    spot.appendChild(el);
    applyRendering(el);
    spot.style.display = '';
    if (btn) btn.classList.add('active');
    spot.scrollIntoView({ behavior: 'smooth', block: 'nearest' });
  } catch { /* ignore */ }
}

// ---- Filter search dropdown ----

let _filterSearchTimer = null;

function onFilterSearch(q) {
  clearTimeout(_filterSearchTimer);
  const drop = document.getElementById('filter-search-dropdown');
  if (q.trim().length < 2) { drop.style.display = 'none'; return; }
  _filterSearchTimer = setTimeout(() => doFilterSearch(q.trim()), 200);
}

async function doFilterSearch(q) {
  const drop = document.getElementById('filter-search-dropdown');
  try {
    const res = await fetch(withWs('/api/filter-search?q=' + encodeURIComponent(q)));
    const data = await res.json();
    renderFilterSearchResults(data, drop);
  } catch { drop.style.display = 'none'; }
}

function renderFilterSearchResults({ docs, tags, sources = [] }, drop) {
  if (!docs.length && !tags.length && !sources.length) {
    drop.innerHTML = '<div class="fsd-empty">no matches</div>';
    drop.style.display = '';
    return;
  }
  let html = '';
  if (docs.length) {
    html += '<div class="fsd-section">titles</div>';
    docs.forEach(d => {
      const name = d.replace(/^.*[\\/]/, '').replace(/\.[^.]+$/, '');
      html += `<div class="fsd-item fsd-doc" onmousedown="addDocFilter(${arg(d)});closeFilterSearch()">📄 ${esc(name)}</div>`;
    });
  }
  if (sources.length) {
    html += '<div class="fsd-section">sources</div>';
    sources.forEach(s => {
      html += `<div class="fsd-item fsd-doc" onmousedown="addSourceFilter(${arg(s)});closeFilterSearch()">📡 ${esc(s)}</div>`;
    });
  }
  if (tags.length) {
    html += '<div class="fsd-section">tags</div>';
    tags.forEach(t => {
      html += `<div class="fsd-item fsd-tag" onmousedown="addTagFilter(${arg(t)});closeFilterSearch()"># ${esc(t)}</div>`;
    });
  }
  drop.innerHTML = html;
  drop.style.display = '';
}

function closeFilterSearch() {
  const drop = document.getElementById('filter-search-dropdown');
  const input = document.getElementById('filter-search-input');
  if (drop) drop.style.display = 'none';
  if (input) input.value = '';
}

function scheduleSearchClose() {
  setTimeout(closeFilterSearch, 150);
}

function initFeed(opts) {
  feedOpts = { ...feedOpts, ...opts };
  const sentinel = document.getElementById('sentinel');
  const banner = document.getElementById('banner');
  const list = document.getElementById('list');

  const io = new IntersectionObserver(entries => {
    if (entries[0].isIntersecting) loadMore();
  }, { rootMargin: '300px' });
  io.observe(sentinel);

  banner.addEventListener('click', () => {
    incoming.forEach(msg => {
      const el = renderItem(msg, true);
      list.prepend(el);
      applyRendering(el);
    });
    incoming.length = 0;
    incomingCount = 0;
    banner.classList.remove('visible');
    window.scrollTo({ top: 0, behavior: 'smooth' });
  });

  // The filter bar sticks under the header: at its real height, fractions
  // and all (offsetHeight rounds, and on a scaled screen a rounded-up
  // height leaves a seam the feed shows through).
  const header = document.querySelector('header');
  if (header && typeof ResizeObserver !== 'undefined') {
    new ResizeObserver(([e]) => document.documentElement.style.setProperty(
      '--header-h', e.target.getBoundingClientRect().height + 'px')).observe(header);
  }

  document.addEventListener('keydown', e => {
    if (e.key !== 'Escape') return;
    const drop = document.getElementById('filter-search-dropdown');
    if (drop && drop.style.display !== 'none') closeFilterSearch();
    else dismissRandom();
  });
}
