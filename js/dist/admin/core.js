// The admin panel: what every part uses: requests, who one is and the workspace shown,
// toasts and dialogs, loading and empty states; and the start.

// ---- Shared ----

// Redirect to login on any 401; only redirect 403 to /setup when no owner exists yet
const _origFetch = window.fetch;
window.fetch = async function(...args) {
  const res = await _origFetch.apply(this, args);
  if (res.status === 401) { window.location.href = '/login'; }
  if (res.status === 403) {
    const data = await res.clone().json().catch(() => null);
    if (data && typeof data.error === 'string' && data.error.includes('no owner yet'))
      window.location.href = '/setup';
  }
  return res;
};


// static markup names its icon: <button data-icon="plus">
const placeIcons = (root = document) =>
  root.querySelectorAll('[data-icon]:not([data-iconed])').forEach(el => {
    el.insertAdjacentHTML('afterbegin', icon(el.dataset.icon));
    el.dataset.iconed = '1';
  });

// ---- Workspace ----
// The workspace the panel shows: chosen in the header, remembered in this
// browser.  Every request about content names it (withWs).
let workspace = Number(localStorage.getItem('dwitter.workspace')) || 1;

// Who is using the panel (/api/me): role and the workspaces it may see,
// with its access to each.  What the panel offers follows (body classes).
let me = null;
const rank = { reader: 1, editor: 2, manager: 3 };
const accessHere = () => (me?.workspaces.find(w => w.id === workspace) || {}).access;
const canRead = () => !!accessHere();

function toast(msg, kind = '') {
  const host = document.getElementById('toast-host');
  const el = document.createElement('div');
  el.className = 'toast' + (kind ? ' ' + kind : '');
  el.textContent = msg;
  host.appendChild(el);
  setTimeout(() => el.remove(), 3500);
}

function openModal({ title, body = '', mode = 'confirm', inputType = 'text', placeholder = '', minLength = 0, confirmLabel = 'Confirm', danger = false }) {
  return new Promise(resolve => {
    const bd = document.getElementById('modal-backdrop');
    const titleEl = document.getElementById('modal-title');
    const bodyEl = document.getElementById('modal-body');
    const form = document.getElementById('modal-form');
    const inp = document.getElementById('modal-input');
    const ta = document.getElementById('modal-textarea');
    const okBtn = document.getElementById('modal-confirm');
    const cancelBtn = document.getElementById('modal-cancel');

    titleEl.textContent = title;
    bodyEl.textContent = body;
    bodyEl.style.display = body ? '' : 'none';
    inp.style.display = mode === 'input' ? '' : 'none';
    ta.style.display = mode === 'textarea' ? '' : 'none';
    inp.value = '';
    ta.value = '';
    inp.type = inputType;
    inp.placeholder = placeholder;
    ta.placeholder = placeholder;
    inp.minLength = minLength;
    inp.required = mode === 'input' && minLength > 0;
    okBtn.textContent = confirmLabel;
    okBtn.className = 'src-btn ' + (danger ? 'danger' : 'primary');
    okBtn.style.marginLeft = '0';

    const close = val => {
      bd.classList.remove('open');
      document.removeEventListener('keydown', onKey);
      bd.onclick = null;
      cancelBtn.onclick = null;
      form.onsubmit = null;
      resolve(val);
    };
    const onKey = e => { if (e.key === 'Escape') { e.stopPropagation(); close(null); } };
    document.addEventListener('keydown', onKey);
    bd.onclick = e => { if (e.target === bd) close(null); };
    cancelBtn.onclick = () => close(null);
    form.onsubmit = e => {
      e.preventDefault();
      if (mode === 'input') close(inp.value);
      else if (mode === 'textarea') close(ta.value);
      else close(true);
    };

    bd.classList.add('open');
    setTimeout(() => {
      if (mode === 'input') inp.focus();
      else if (mode === 'textarea') ta.focus();
      else okBtn.focus();
    }, 10);
  });
}

function applyAccess() {
  const acc = accessHere();
  const a = rank[acc] || 0, cls = document.body.classList;
  cls.toggle('can-read', a >= 1);
  cls.toggle('can-edit', a >= 2);
  cls.toggle('can-manage', a >= 3);
  cls.toggle('is-owner', me.role === 'owner');
  cls.toggle('manages-accounts', me.manages_users);
  cls.toggle('can-create', me.creates_workspaces);
  const pill = document.getElementById('ws-access-pill');
  // who one is here: the owner is that everywhere, else one's access to
  // the workspace shown
  if (pill) {
    const owner = me.role === 'owner';
    pill.textContent = owner ? 'owner' : acc || '';
    pill.title = owner ? 'You own this instance' : `Your access to ${wsName(workspace)}`;
    pill.style.display = owner || acc ? '' : 'none';
  }
  // the account menu; its feed link opens this workspace's feed
  renderAccountMenu(document.getElementById('account'), me, {
    here: 'admin',
    feed: canRead() ? (workspace === 1 ? '/' : '/?workspace=' + workspace) : null,
  });
  if (routed && !routeAllowed()) renderRoute();   // what one may open may have changed
}

let currentView = 'feed';
const scrollPositions = {};
let cacheReady = false;
let feedDirty = false;

initFeed({
  getWorkspace: () => workspace,
  canRead: () => canRead(),
  isFeedActive: () => currentView === 'feed',
  emptyHint: 'Posts appear here as the pipeline writes them.',
  canOpenDocs: () => !!(me && me.workspaces.some(w => w.id === workspace && w.member)),
  extraDweetActions: d => `<button class="flag-btn editor-only" title="Flag this dweet" onclick="flagDweet(this, ${d.id})">⚑</button>`,
  onStatus: () => {
    cacheReady = true;
    if (currentView === 'pipeline')      loadPipeline();
    if (currentView === 'adminstats')    loadStats();
    if (currentView === 'stats')         loadWsStats();
    if (currentView === 'adminpipeline') loadAdminPipeline();
    if (currentView === 'sources')       loadSources();
  },
});

async function start() {
  placeIcons();
  await loadMe();
  if (!canRead() && me.workspaces.length) workspace = me.workspaces[0].id;
  fillWorkspaceSelect();
  routed = true;
  window.addEventListener('hashchange', renderRoute);
  applyAccess();
  renderRoute();
  if (canRead()) { connectStream(); loadMore(); loadSharedItem(); }
}

// a count, with the reader's thousands separator
const fmtNum = n => Number(n || 0).toLocaleString();

// ---- Loading and empty ----
// What a list looks like before its first answer: grey shapes where its
// rows will be, so the page doesn't jump when they come.
const bar = (w, cls = '') => `<span class="sk ${cls}" style="width:${w}"></span>`;
const skRow = () => `<div class="row">${bar('30px', 'round')}<div class="row-main">${bar('38%')}${bar('22%', 'thin')}</div></div>`;
const SKELETONS = {
  rows: () => Array(4).fill(0).map(skRow).join(''),
  cards: () => Array(2).fill(0).map(() => `<div class="card sk-card">${bar('30%')}${bar('55%', 'thin')}${bar('100%', 'tall')}</div>`).join(''),
  jobs: () => `<div class="block"><div class="job-list">${Array(4).fill(0).map(() =>
    `<div class="job">${bar('45%')}${bar('100%', 'thin')}${bar('30%', 'thin')}</div>`).join('')}</div></div>`,
  stats: () => `<div class="block"><div class="kpi-grid">${Array(6).fill(0).map(() =>
    `<div class="kpi">${bar('50%', 'thin')}${bar('40%', 'tall')}</div>`).join('')}</div></div>
    <div class="block"><div class="row-list">${SKELETONS.rows()}</div></div>`,
};
const skeleton = kind => `<div class="sk-wrap" aria-busy="true" aria-label="Loading">${SKELETONS[kind]()}</div>`;
document.querySelectorAll('[data-skeleton]').forEach(el => { el.innerHTML = skeleton(el.dataset.skeleton); });

// Nothing to show: a title, what to do about it.
const emptyState = (title, text) => `
  <div class="empty-state">
    <div class="empty-icon" aria-hidden="true">◌</div>
    <div class="empty-title">${title}</div>
    ${text ? `<p>${text}</p>` : ''}
  </div>`;

function kpi(label, value, hint = '', cls = '') {
  return `<div class="kpi ${cls}">
    <div class="kpi-label">${label}</div>
    <div class="kpi-value">${fmtNum(value)}</div>
    <div class="kpi-hint" title="${esc(hint)}">${esc(hint) || '&nbsp;'}</div>
  </div>`;
}

// One bar split into parts [label, count, color], with its legend.
function splitBar(parts) {
  const total = parts.reduce((n, [, count]) => n + count, 0) || 1;
  const shown = parts.filter(([, count]) => count > 0);
  return `<div class="split-bar">${shown.map(([label, count, color]) =>
      `<div style="width:${(100 * count / total).toFixed(2)}%;background:${color}" title="${label}: ${fmtNum(count)}"></div>`).join('')}</div>
    <div class="legend">${parts.map(([label, count, color]) =>
      `<span><span class="swatch" style="background:${color}"></span>${label} <b>${fmtNum(count)}</b></span>`).join('')}</div>`;
}

// One row per LLM backend: its breaker state, the full reason on hover.
function backendRow(b) {
  const up = b.state === 'up';
  const probing = b.state === 'probing';
  const short = up ? 'up' : b.state.split(':')[0];
  return `<div class="row" title="${esc(b.state)}">
    <span class="dot ${up ? 'ok' : probing ? 'info' : 'warn'}"></span>
    <div class="row-main"><div class="row-title">${esc(b.url.replace(/^https?:\/\//, ''))}</div>
      ${up ? '' : `<div class="row-sub">${esc(b.state)}</div>`}</div>
    <span class="badge ${up ? 'ok' : probing ? 'info' : 'warn'}">${esc(short)}</span>
  </div>`;
}

// One row per source, with its workspace: its docs and listing state.
function sourceRow(src) {
  const { kind, short } = sourceParts(src.name);
  const [state, failed] = srcState(src);
  const dot = !src.watched ? '' : failed ? 'warn' : src.last_ok ? 'ok' : 'info';
  return `<div class="row" title="${esc(src.name)}">
    <span class="dot ${dot}"></span>
    <div class="row-main">
      <div class="row-title"><span class="badge">${esc(kind)}</span> ${esc(short)}</div>
      <div class="row-sub">${esc(state)}</div>
    </div>
    <span class="badge">${esc(wsName(src.workspace))}</span>
  </div>`;
}

function renderStats(s, { servers = true } = {}) {
  const removed = s.doc_removed || 0;
  const docPending = Math.max(0, s.doc_total - s.doc_processing - s.doc_done - s.doc_failed - removed);
  const sources = s.sources || [];
  const backends = s.llm_backends || [];
  return `
    <div class="block">
      <div class="kpi-grid">
        ${kpi('Documents', s.doc_total, `${fmtNum(s.doc_processing)} in progress`)}
        ${kpi('Posts', s.dweet_posted, `${fmtNum(s.dweet_queued)} queued`)}
        ${kpi('Syntheses', s.synth_count)}
        ${kpi('Points of interest', s.poi_count)}
        ${kpi('Tasks waiting', s.task_pending, `${fmtNum(s.task_running)} running`, s.task_pending + s.task_running > 0 ? 'active' : '')}
        ${kpi('Failed tasks', s.task_failed, s.doc_failed ? `${fmtNum(s.doc_failed)} documents` : 'none', s.task_failed > 0 ? 'warn' : '')}
      </div>
    </div>
    <div class="block">
      <div class="block-head"><div class="stats-heading">Documents</div></div>
      <div class="card">
        ${splitBar([
          ['in progress', s.doc_processing, 'var(--info)'],
          ['done', s.doc_done, 'var(--accent)'],
          ['waiting', docPending, 'var(--progress-fill)'],
          ['failed', s.doc_failed, 'var(--warn)'],
          ['removed', removed, 'var(--line-ctrl)'],
        ])}
        ${s.dweet_flagged ? `<div class="view-sub" style="margin-top:10px">${fmtNum(s.dweet_flagged)} posts flagged for a correction</div>` : ''}
      </div>
      ${s.task_failed > 0 ? `<button class="src-btn" style="margin-top:10px" onclick="retryDoc(this,null)">↻ Retry all failed tasks</button>` : ''}
    </div>
    ${servers && backends.length ? `
    <div class="block">
      <div class="block-head"><div class="stats-heading">Model servers</div></div>
      <div class="row-list">${backends.map(backendRow).join('')}</div>
    </div>` : ''}
    ${sources.length ? `
    <div class="block">
      <div class="block-head"><div class="stats-heading">Sources · every workspace</div></div>
      <div class="row-list">${sources.map(sourceRow).join('')}</div>
    </div>` : ''}
  `;
}

const KIND_COLORS = {
  extract:        '#a6a39d',
  render:         '#c09030',
  ocr_page:       '#d07040',
  compile_chunk:  '#2a7abf',
  generate_dweet: '#7a2abf',
  synthesize:     '#bf6a2a',
};
const KIND_LABELS = {
  extract:        'extract',
  render:         'render',
  ocr_page:       'OCR',
  compile_chunk:  'compile',
  generate_dweet: 'generate',
  synthesize:     'synthesize',
};

function renderLeaderboard(rows) {
  if (!rows || rows.length === 0) return '';
  const legendHtml = Object.entries(KIND_LABELS).map(([k, label]) =>
    `<span class="lb-legend-item">
       <span class="lb-swatch" style="background:${KIND_COLORS[k] || '#aaa'}"></span>
       ${label}
     </span>`
  ).join('');

  const rowsHtml = rows.map((r, i) => {
    const total = r.total || 1;
    const segments = Object.entries(r.kinds).map(([k, n]) => {
      const pct = (n / total * 100).toFixed(1);
      const color = KIND_COLORS[k] || '#aaa';
      return `<div class="lb-segment" style="width:${pct}%;background:${color}" title="${KIND_LABELS[k]||k}: ${n}"></div>`;
    }).join('');
    return `
      <div class="lb-row">
        <span class="lb-rank">${i + 1}</span>
        <span class="lb-name" title="${esc(r.name)}">${esc(r.name)}</span>
        <div class="lb-bar-wrap">${segments}</div>
        <span class="lb-total">${r.total}</span>
      </div>`;
  }).join('');

  return `
    <div class="lb-section">
      <div class="stats-heading">Docs by tasks completed</div>
      <div class="lb-legend">${legendHtml}</div>
      <div class="lb-scroll">${rowsHtml}</div>
    </div>`;
}

async function loadStats() {
  const page = document.getElementById('stats-page');
  if (!cacheReady) {
    page.innerHTML = skeleton('stats');
    return;
  }
  try {
    const [s, lb] = await Promise.all([
      fetch('/api/stats').then(r => r.json()),
      fetch('/api/leaderboard').then(r => r.json()),
    ]);
    page.innerHTML = renderStats(s, { servers: false }) + renderLeaderboard(lb);
  } catch {
    page.innerHTML = `<div class="block">${emptyState('Couldn\'t load the numbers', 'They are tried again in a moment.')}</div>`;
  }
}
