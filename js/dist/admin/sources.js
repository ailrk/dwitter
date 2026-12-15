// The admin panel: a workspace's sources.

// ---- Sources ----
// One card per source, built once per set of sources and then updated in
// place (state line, open file lists), so a refresh never clears what is
// being typed, dropped or read.

let sourcesData = null;        // last /api/sources
const srcCards = new Map();    // name -> { el, src, open, filter, files, filesKey }

function fmtBytes(n) {
  const u = ['B', 'KB', 'MB', 'GB'];
  let i = 0;
  while (n >= 1024 && i < u.length - 1) { n /= 1024; i++; }
  return (i ? n.toFixed(1) : n) + ' ' + u[i];
}

function fmtInterval(s) {
  return s < 60 ? s + 's' : s < 3600 ? Math.round(s / 60) + ' min' : Math.round(s / 3600) + ' h';
}

function srcState(src) {
  if (!src.watched) return [src.docs + ' docs · not watched', false];
  if (src.error)    return ['listing failed: ' + src.error, true];
  return [[src.docs + ' docs', src.last_ok ? 'listed ' + reltime(src.last_ok) : 'listing…',
           'every ' + fmtInterval(src.interval)].join(' · '), false];
}

async function loadSources() {
  let data;
  try { data = await fetch(withWs('/api/sources')).then(r => r.json()); } catch { return; }
  sourcesData = data;
  const offline = data.serve_mode
    ? 'This instance runs with --serve: it shows the feed but watches no sources, so feeds can\'t be added.'
    : null;
  setOff(document.getElementById('feed-url'), offline);
  setOff(document.getElementById('feed-add'), offline);
  if (offline) setFeedMsg(offline, '');
  document.getElementById('sources-sub').textContent = `Where ${wsName(workspace)}'s documents come from`;
  const list  = document.getElementById('sources-list');
  const names = data.sources.map(s => s.name).join('\n');
  if (list.dataset.names !== names) {
    list.dataset.names = names;
    list.innerHTML = data.sources.length ? '' : emptyState('No sources yet', 'Add a feed above; a folder or bucket is set when dwitter starts.');
    for (const name of [...srcCards.keys()])
      if (!data.sources.some(s => s.name === name)) srcCards.delete(name);
    data.sources.forEach(src => {
      if (!srcCards.has(src.name))
        srcCards.set(src.name, { el: buildSourceCard(src), open: false, filter: '' });
      list.appendChild(srcCards.get(src.name).el);
    });
  }
  data.sources.forEach(src => {
    const card = srcCards.get(src.name);
    card.src = src;
    const [text, error] = srcState(src);
    const line = card.el.querySelector('.src-state');
    line.textContent = text;
    line.classList.toggle('error', error);
    card.el.querySelector('.src-head .dot').className =
      'dot ' + (!src.watched ? '' : error ? 'warn' : src.last_ok ? 'ok' : 'info');
    if (card.open) loadSourceFiles(src.name);
  });
}

function buildSourceCard(src) {
  const { kind, short } = sourceParts(src.name);
  const el = document.createElement('div');
  el.className = 'card';
  el.innerHTML = `
    <div class="src-head">
      <span class="dot"></span>
      <span class="badge">${esc(kind)}</span>
      <span class="stat-label source-name" title="${esc(src.name)}">${esc(short)}</span>
      ${src.removable ? `<button class="src-btn danger">Remove</button>` : ''}
    </div>
    <div class="src-state"></div>
    ${src.uploadable ? `
      <div class="dropzone" tabindex="0">
        ${icon('cloud', 'drop-ic')}
        Drop files here, or <u>choose files</u>
        <span class="hint">${kind === 's3' ? 'PDFs only · ' : ''}up to ${fmtBytes(sourcesData.max_upload)} each</span>
      </div>
      <input type="file" multiple hidden ${kind === 's3' ? 'accept=".pdf,application/pdf"' : ''}>
      <div class="uploads"></div>` : ''}
    <button class="files-toggle">▸ show ${kind === 'rss' ? 'items' : 'files'}</button>
    <div class="files-box" style="display:none">
      <input class="files-filter src-input" type="search" placeholder="Filter files…" aria-label="Filter files">
      <div class="files"></div>
    </div>`;
  const name = src.name;
  const rm = el.querySelector('.danger');
  if (rm) rm.onclick = () => removeSource(rm, name);
  el.querySelector('.files-toggle').onclick = () => toggleFiles(name);
  el.querySelector('.files-filter').oninput = e => {
    srcCards.get(name).filter = e.target.value.toLowerCase();
    renderSourceFiles(name);
  };
  const dz = el.querySelector('.dropzone');
  if (dz) {
    const input = el.querySelector('input[type=file]');
    dz.onclick = () => input.click();
    dz.onkeydown = e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); input.click(); } };
    input.onchange = () => { uploadFiles(name, [...input.files]); input.value = ''; };
    dz.ondragenter = dz.ondragover = e => { e.preventDefault(); dz.classList.add('over'); };
    dz.ondragleave = e => { if (!dz.contains(e.relatedTarget)) dz.classList.remove('over'); };
    dz.ondrop = e => { e.preventDefault(); dz.classList.remove('over'); uploadFiles(name, [...e.dataTransfer.files]); };
  }
  return el;
}

// A file dropped outside a drop zone must not make the browser open it
// (and leave the admin page).
window.addEventListener('dragover', e => e.preventDefault());
window.addEventListener('drop', e => e.preventDefault());

function toggleFiles(name) {
  const card = srcCards.get(name);
  card.open = !card.open;
  card.el.querySelector('.files-box').style.display = card.open ? '' : 'none';
  const btn = card.el.querySelector('.files-toggle');
  btn.textContent = (card.open ? '▾ hide' : '▸ show') + btn.textContent.slice(btn.textContent.lastIndexOf(' '));
  if (card.open) loadSourceFiles(name);
}

async function loadSourceFiles(name) {
  const card = srcCards.get(name);
  let files;
  try {
    files = await fetch(withWs('/api/sources/files?source=' + encodeURIComponent(name))).then(r => r.json());
  } catch { return; }
  // refreshed every 2 s: redraw only on a change, so the list holds still
  const key = JSON.stringify(files);
  if (key === card.filesKey) return;
  card.filesKey = key;
  card.files = files;
  renderSourceFiles(name);
}

const FILES_SHOWN = 1000;   // in a scrolling box; the filter finds the rest

function renderSourceFiles(name) {
  const card = srcCards.get(name);
  const box  = card.el.querySelector('.files');
  const all  = card.files || [];
  let rows = card.filter ? all.filter(x => x.name.toLowerCase().includes(card.filter)) : all;
  if (sourceParts(name).kind !== 'rss') rows = [...rows].sort((a, b) => a.name.localeCompare(b.name));
  card.el.querySelector('.files-filter').style.display = all.length > 10 ? '' : 'none';
  const top = box.scrollTop;
  box.innerHTML = !all.length ? '<div class="files-more">nothing here yet</div>' :
    rows.slice(0, FILES_SHOWN).map(x => `
      <div class="stat-row">
        <span class="stat-label" title="${esc(x.name)}">${esc(x.name)}</span>
        <span class="files-more">${x.posts ? x.posts + ' posts' : ''}</span>
        <span class="file-status ${esc(x.status)}">${esc(x.status)}</span>
      </div>`).join('') +
    (rows.length > FILES_SHOWN ? `<div class="files-more">${rows.length - FILES_SHOWN} more — filter to find one</div>` : '') +
    (card.filter && !rows.length ? '<div class="files-more">no match</div>' : '');
  box.scrollTop = top;
}

// Uploads go one at a time per source, each with its own progress row.
const uploadQueues = new Map();   // name -> the tail of its queue (a Promise)

function uploadFiles(name, files) {
  const box = srcCards.get(name).el.querySelector('.uploads');
  files.forEach(file => {
    const row = document.createElement('div');
    row.innerHTML = `<div class="stat-row"><span class="stat-label"></span><span class="src-state">waiting</span></div>
                     <div class="upload-bar"><div></div></div>`;
    row.querySelector('.stat-label').textContent = file.name;
    box.appendChild(row);
    uploadQueues.set(name, (uploadQueues.get(name) || Promise.resolve()).then(() => uploadOne(name, file, row)));
  });
}

function uploadOne(name, file, row) {
  const status = row.querySelector('.src-state');
  const bar    = row.querySelector('.upload-bar');
  const end = (msg, ok) => {
    status.textContent = msg;
    status.title = msg;   // the row is one line: the whole message on hover
    status.classList.add(ok ? 'ok' : 'error');
    bar.remove();
    if (ok) setTimeout(() => row.remove(), 15000);
  };
  if (file.size === 0) return end('empty file');
  if (file.size > sourcesData.max_upload) return end('too large');
  return new Promise(resolve => {
    const xhr = new XMLHttpRequest();   // fetch can't report upload progress
    xhr.open('PUT', withWs('/api/sources/upload?source=' + encodeURIComponent(name) +
                           '&file=' + encodeURIComponent(file.name)));
    xhr.upload.onprogress = e => {
      if (!e.lengthComputable) return;
      bar.firstChild.style.width = (100 * e.loaded / e.total).toFixed(1) + '%';
      status.textContent = fmtBytes(e.loaded) + ' / ' + fmtBytes(e.total);
    };
    xhr.onload = () => {
      if (xhr.status === 401) { window.location.href = '/login'; return; }
      let msg = 'failed (HTTP ' + xhr.status + ')';
      try { msg = JSON.parse(xhr.responseText).error || msg; } catch {}
      if (xhr.status === 201) end('uploaded · appears on the next listing', true);
      else end(msg);
      resolve();
    };
    xhr.onerror = () => { end('connection lost'); resolve(); };
    status.textContent = 'uploading…';
    xhr.send(file);
  });
}

function setFeedMsg(text, cls) {
  const m = document.getElementById('feed-msg');
  m.textContent = text;
  m.className = 'src-msg' + (cls ? ' ' + cls : '');
}

async function addFeed(e) {
  e.preventDefault();
  const input = document.getElementById('feed-url');
  const btn   = document.getElementById('feed-add');
  btn.disabled = true;
  setFeedMsg('Reading the feed…', '');
  try {
    const res  = await fetch(withWs('/api/sources/feed'), { method: 'POST', body: input.value.trim() });
    const data = await res.json();
    if (res.ok) {
      input.value = '';
      setFeedMsg('Added. Its items show up below in a moment.', 'ok');
      setTimeout(loadSources, 500);
    } else setFeedMsg(data.error || 'failed', 'error');
  } catch { setFeedMsg('connection lost', 'error'); }
  btn.disabled = false;
}

async function removeSource(btn, name) {
  const ok = await openModal({
    title: 'Remove source',
    body: `Stop watching ${name}?\n\nIts documents are removed unless another source holds them; their posts stay.`,
    confirmLabel: 'Remove source',
    danger: true,
  });
  if (!ok) return;
  btn.disabled = true;
  const res = await fetch(withWs('/api/sources/remove?source=' + encodeURIComponent(name)), { method: 'POST' })
    .catch(() => null);
  if (!res || !res.ok) {
    const data = res ? await res.json().catch(() => ({})) : {};
    toast(data.error || 'Failed to remove source', 'error');
    btn.disabled = false;
    return;
  }
  toast('Source removed', 'ok');
  setTimeout(loadSources, 500);
}
