// The admin panel: a workspace's pipeline, and Admin → Pipeline: every workspace and the
// machine they share.

// ---- Pipeline ----

function kindStyle(kind) {
  switch (kind) {
    case 'extract':        return 'extract';
    case 'render':         return 'rendering';
    case 'ocr_page':       return 'ocring';
    case 'compile_chunk':  return 'compiling';
    case 'generate_dweet': return 'generating';
    case 'synthesize':     return 'synthesizing';
    default:               return 'ready';
  }
}

function kindLabel(kind) {
  switch (kind) {
    case 'extract':        return 'extracting';
    case 'render':         return 'rendering';
    case 'ocr_page':       return 'OCR';
    case 'compile_chunk':  return 'compiling';
    case 'generate_dweet': return 'generating';
    case 'synthesize':     return 'synthesizing';
    default:               return kind || 'pending';
  }
}

function cardStyle(j) {
  if (j.doc_status === 'done')        return 'done';
  if (j.doc_status === 'failed')      return 'failed';
  if (j.doc_status === 'removed')     return 'removed';
  if (j.doc_status === 'processing')  return kindStyle(j.active_kind);
  return 'ready';
}

function stageProgress(j) {
  if (j.doc_status === 'done')   return 1;
  if (j.doc_status === 'failed') return 1;
  if (j.doc_status === 'pending') return 0.03;
  const total = j.pending + j.running + j.done;
  return total > 0 ? Math.max(0.05, j.done / total) : 0.05;
}

function stageDetail(j) {
  if (j.doc_status === 'done')    return 'complete';
  if (j.doc_status === 'failed')  return 'failed';
  if (j.doc_status === 'removed') return 'source removed — posts kept';
  if (j.doc_status === 'pending') return 'queued';
  const total = j.pending + j.running + j.done;
  const suffix = j.failed > 0 ? ` · ${j.failed} failed` : '';
  const runStr = j.running > 0 ? `${j.running} running · ` : '';
  return `${runStr}${j.done} / ${total} tasks${suffix}`;
}

function dotClass(j) {
  if (j.doc_status === 'done')    return 'dot-done';
  if (j.doc_status === 'failed')  return 'dot-failed';
  if (j.doc_status === 'removed') return 'dot-removed';
  if (j.doc_status === 'pending') return 'dot-ready';
  return j.running > 0 ? 'dot-active' : 'dot-ready';
}

function countsText(j) {
  const parts = [];
  if (j.poi_count > 0)   parts.push(`${j.poi_count} POIs`);
  if (j.dweet_count > 0) parts.push(`${j.dweet_count} dweets`);
  return parts.join(' · ') || '—';
}

const KIND_ORDER = ['extract','render','ocr_page','compile_chunk','generate_dweet','synthesize'];

function renderBar(j) {
  if (j.doc_status === 'done')   return `<div class="progress-track"><div class="progress-seg p-done" style="width:100%"></div></div>`;
  if (j.doc_status === 'failed') return `<div class="progress-track"><div class="progress-seg p-failed" style="width:100%"></div></div>`;
  if (j.doc_status === 'removed') return `<div class="progress-track"></div>`;
  const total = j.pending + j.running + j.done;
  if (total === 0) return `<div class="progress-track"></div>`;
  const segs = [];
  if (j.done > 0)
    segs.push(`<div class="progress-seg p-done" style="width:${j.done/total*100}%"></div>`);
  const kinds = {};
  (j.pending_kinds || []).forEach(({k, n}) => { kinds[k] = n; });
  KIND_ORDER.forEach(k => {
    const n = kinds[k] || 0;
    if (n > 0) segs.push(`<div class="progress-seg p-${kindStyle(k)}" style="width:${n/total*100}%"></div>`);
  });
  return `<div class="progress-track">${segs.join('')}</div>`;
}

// "dir:/srv/papers" -> { kind: 'dir', short: 'papers' }; other kinds keep
// their whole target ("s3:bucket/inbox" -> 's3', 'bucket/inbox').
function sourceParts(src) {
  const i = src.indexOf(':');
  if (i < 0) return { kind: '', short: src };
  const kind = src.slice(0, i), target = src.slice(i + 1);
  return { kind, short: kind === 'dir' ? target.replace(/\/+$/, '').split('/').pop() : target };
}

// "dir:/srv/papers" -> "dir papers"
function sourceLabel(src) {
  const { kind, short } = sourceParts(src);
  return kind ? kind + ' ' + short : short;
}

const expandedErrors = new Set();

function toggleJobError(el, docId) {
  if (expandedErrors.has(docId)) expandedErrors.delete(docId);
  else expandedErrors.add(docId);
  el.classList.toggle('expanded', expandedErrors.has(docId));
}

// A document: its place in the queue, name and stage; its progress; what
// it has made; its last error, folded.  [rank]: null outside the queue.
function renderJobCard(j, rank) {
  const style   = cardStyle(j);
  const label   = j.doc_status === 'processing' ? kindLabel(j.active_kind) : j.doc_status;
  const name    = j.file_name.replace(/\.[^.]+$/, '');
  const canBump = j.doc_status === 'processing' || j.doc_status === 'pending';
  const runningNow = j.doc_status === 'processing' && j.running > 0;
  const bumped  = j.boost === 'up', dropped = j.boost === 'down';
  const retry   = j.failed > 0 && j.doc_status !== 'removed'
    ? `<button class="retry-btn" onclick="retryDoc(this,${j.doc_id})" title="Run its failed tasks again">↻ retry ${j.failed}</button>`
    : '';
  const moves = canBump ? `
    <button class="bump-btn${bumped ? ' bumped' : ''}" onclick="bumpDoc(this,${j.doc_id})" title="${bumped ? 'Back to its normal place' : 'Ahead of the others'}">${bumped ? '↑ bumped' : '↑ bump'}</button>
    <button class="drop-btn${dropped ? ' dropped' : ''}" onclick="dropDoc(this,${j.doc_id})" title="${dropped ? 'Back to its normal place' : 'Behind the others'}">${dropped ? '↓ dropped' : '↓ drop'}</button>` : '';
  const meta = [
    j.source ? `<span class="job-source" title="${esc(j.source)}">${esc(sourceLabel(j.source))}</span>` : '',
    `<span>${stageDetail(j)}</span>`,
    `<span class="job-counts">${countsText(j)}</span>`,
  ].filter(Boolean).join('<span class="sep">·</span>');
  return `
    <div class="job${runningNow ? ' running-now' : ''}" data-doc-id="${j.doc_id}">
      <div class="job-top">
        ${rank != null ? `<span class="job-rank" title="Place in the queue">${rank}</span>` : ''}
        <span class="job-dot ${dotClass(j)}"></span>
        <div class="job-name" title="${esc(j.file_name)}">${esc(name)}</div>
        ${j.llm_active ? `<span class="llm-badge" title="A model is working on it now">LLM</span>` : ''}
        <span class="stage-badge s-${style}">${esc(label)}</span>
        ${moves || retry ? `<div class="job-actions">${moves}${retry}</div>` : ''}
      </div>
      ${renderBar(j)}
      <div class="job-meta">
        <span class="job-detail">${meta}</span>
        <span class="job-time" title="${esc(new Date(j.updated_at * 1000).toLocaleString())}">${reltime(j.updated_at)}</span>
      </div>
      ${j.error ? `<button class="job-error${expandedErrors.has(j.doc_id) ? ' expanded' : ''}" title="Show all of it" onclick="toggleJobError(this,${j.doc_id})">${esc(j.error)}</button>` : ''}
    </div>`;
}

// How many documents are where: running, queued, done, failed, removed.
function pipelineCounts(jobs) {
  const count = pred => jobs.filter(pred).length;
  return {
    running: count(j => jobGroup(j) === 0),
    queued:  count(j => jobGroup(j) === 1),
    done:    count(j => j.doc_status === 'done'),
    failed:  count(j => j.doc_status === 'failed'),
    removed: count(j => j.doc_status === 'removed'),
  };
}

function renderPipelineKpis(jobs) {
  const c = pipelineCounts(jobs);
  const failedTasks = jobs.reduce((n, j) => n + (j.doc_status === 'removed' ? 0 : j.failed), 0);
  document.getElementById('pipeline-kpis').innerHTML = `
    <div class="kpi-grid four">
      ${kpi('Running', c.running, 'tasks at work now', c.running ? 'active' : '')}
      ${kpi('Queued', c.queued, 'waiting their turn')}
      ${kpi('Done', c.done, c.removed ? `${fmtNum(c.removed)} removed at source` : 'every task finished')}
      ${kpi('Failed', c.failed, failedTasks ? `${fmtNum(failedTasks)} tasks to retry` : 'none', c.failed || failedTasks ? 'warn' : '')}
    </div>`;
}

// [id]: the instance's pause (pause-btn) or this workspace's (ws-pause-btn)
function setPauseBtn(paused, id = 'pause-btn') {
  const btn = document.getElementById(id);
  if (!btn) return;
  btn.innerHTML = icon(paused ? 'play' : 'pause') + (paused ? 'Resume' : 'Pause') + (id === 'pause-btn' ? ' all' : ' workspace');
  btn.classList.toggle('paused', paused);
  btn.classList.toggle('running', !paused);
}

// A POST that must succeed: its error, else a generic one, thrown.
async function postOk(url) {
  const res = await fetch(url, { method: 'POST' });
  if (!res.ok) throw new Error((await res.json().catch(() => ({}))).error || 'Failed');
}

// A bump or drop button, on or off.
function setMove(btn, on) {
  const up = btn.classList.contains('bump-btn');
  btn.classList.toggle(up ? 'bumped' : 'dropped', on);
  btn.textContent = up ? (on ? '↑ bumped' : '↑ bump') : (on ? '↓ dropped' : '↓ drop');
}

async function bumpDoc(btn, docId) {
  const isBumped = btn.classList.contains('bumped');
  btn.disabled = true;
  try {
    if (isBumped) {
      await postOk(`/api/reset-boost?id=${docId}`);
      setMove(btn, false);
    } else {
      await postOk(`/api/bump?id=${docId}`);
      setMove(btn, true);
      // to the head of its list, at once (the next poll orders the rest)
      const card = btn.closest('.job');
      card.parentElement.prepend(card);
      card.classList.remove('bump-flash');
      void card.offsetWidth;
      card.classList.add('bump-flash');
      const drop = card.querySelector('.drop-btn');
      if (drop) setMove(drop, false);
    }
    lastPipelineKey = '';
  } catch (e) { toast(e.message || 'Failed to update document priority', 'error'); }
  btn.disabled = false;
}

async function retryDoc(btn, docId) {
  btn.disabled = true;
  try {
    const res = await fetch(docId != null ? `/api/retry?id=${docId}` : '/api/retry', { method: 'POST' });
    if (res.ok) {
      btn.textContent = '↻ queued';
      lastPipelineKey = '';
      toast('Failed tasks requeued', 'ok');
    } else {
      btn.disabled = false;
      toast('Could not requeue tasks', 'error');
    }
  } catch { btn.disabled = false; toast('Connection lost', 'error'); }
}

async function dropDoc(btn, docId) {
  const isDropped = btn.classList.contains('dropped');
  btn.disabled = true;
  try {
    if (isDropped) {
      await postOk(`/api/reset-boost?id=${docId}`);
      setMove(btn, false);
    } else {
      await postOk(`/api/drop?id=${docId}`);
      setMove(btn, true);
      const card = btn.closest('.job');
      card.parentElement.append(card);
      const bump = card.querySelector('.bump-btn');
      if (bump) setMove(bump, false);
    }
    lastPipelineKey = '';
  } catch (e) { toast(e.message || 'Failed to update document priority', 'error'); }
  btn.disabled = false;
}

let allPausedState = false;
let wsPausedState = false;

function updatePauseBanner() {
  const banner = document.getElementById('pipeline-pause-banner');
  const text = document.getElementById('pipeline-pause-text');
  if (!banner || !text) return;
  // the control shown is the one that changes the state one is in: while the
  // whole instance is paused, this workspace's own switch changes nothing
  const owner = me && me.role === 'owner';
  const wsBtn = document.getElementById('ws-pause-btn'), allBtn = document.getElementById('ws-resume-all');
  if (wsBtn) wsBtn.style.display = !serveMode && !allPausedState ? '' : 'none';
  if (allBtn) allBtn.style.display = !serveMode && allPausedState && owner ? '' : 'none';
  if (serveMode) { banner.classList.remove('visible'); return; }
  if (allPausedState) {
    text.textContent = owner
      ? 'Everything is paused: no workspace reads or writes anything until you resume it.'
      : "Everything is paused: no workspace reads or writes anything until the instance's owner resumes it.";
    banner.classList.add('visible');
  } else if (wsPausedState) {
    text.textContent = 'This workspace is paused: its tasks wait while the others go on.';
    banner.classList.add('visible');
  } else {
    banner.classList.remove('visible');
  }
}

async function toggleWsPause() {
  const paused = document.getElementById('ws-pause-btn').classList.contains('paused');
  try {
    await postJSON('/api/workspaces/pause', { id: workspace, on: !paused });
    wsPausedState = !paused;
    setPauseBtn(wsPausedState, 'ws-pause-btn');
    updatePauseBanner();
    toast(wsPausedState ? 'Workspace paused' : 'Workspace resumed', 'ok');
  } catch (e) { toast(e.message || 'Failed to toggle workspace pause', 'error'); }
}

// From a workspace's Pipeline: the whole instance resumed, the owner's.
async function resumeAll() {
  try {
    const data = await postJSON('/api/resume', {});
    allPausedState = !!data.paused;
    setPauseBtn(allPausedState);
    updatePauseBanner();
    toast('Resumed: every workspace runs again', 'ok');
    if (currentView === 'pipeline') loadPipeline();
  } catch (e) { toast(e.message || "Couldn't resume", 'error'); }
}

async function togglePause() {
  const btn    = document.getElementById('pause-btn');
  const paused = btn && btn.classList.contains('paused');
  try {
    const res  = await fetch(paused ? '/api/resume' : '/api/pause', { method: 'POST' });
    const data = await res.json();
    allPausedState = !!data.paused;
    setPauseBtn(allPausedState);
    updatePauseBanner();
    toast(allPausedState ? 'All workspaces paused' : 'Pipeline resumed', 'ok');
  } catch { toast('Failed to update pause state', 'error'); }
}

let pipelineSortAsc = true;
let pipelineSearch  = '';
let lastJobs = null;
let lastPipelineKey = '';

function toggleSort() {
  pipelineSortAsc = !pipelineSortAsc;
  document.getElementById('sort-btn').textContent =
    pipelineSortAsc ? '↑ priority' : '↓ priority';
  lastPipelineKey = '';
  if (lastJobs) renderPipelineJobs(lastJobs);
}

function onPipelineSearch(val) {
  pipelineSearch = val.trim().toLowerCase();
  lastPipelineKey = '';
  if (lastJobs) renderPipelineJobs(lastJobs);
}

// up, normal, down: the order the queue serves docs in
const BOOST_ORDER = { up: 0, normal: 1, down: 2 };

function jobGroup(j) {
  if (j.doc_status === 'processing' && j.running > 0) return 0; // actively running
  if (j.doc_status === 'processing' || j.doc_status === 'pending') return 1; // queued
  return 2;                                                        // done / failed
}

function sortJobs(jobs) {
  const dir = pipelineSortAsc ? 1 : -1;
  return [...jobs].sort((a, b) => {
    const ga = jobGroup(a), gb = jobGroup(b);
    if (ga !== gb) return ga - gb;
    if (ga <= 1) return dir * ((BOOST_ORDER[a.boost] ?? 1) - (BOOST_ORDER[b.boost] ?? 1)
                               || a.queue_priority - b.queue_priority);
    return b.updated_at - a.updated_at;
  });
}

const SECTION_LABELS = { 0: 'Running', 1: 'Queued', 2: 'Finished' };

let serveMode = false;

function setPipelineMode(isServe) {
  ['pipeline-actions', 'pipeline-kpis', 'pipeline-tools'].forEach(id => {
    document.getElementById(id).style.display = isServe ? 'none' : '';
  });
}

function renderServeMode() {
  document.getElementById('pipeline-pause-banner').classList.remove('visible');
  document.getElementById('pipeline-list').innerHTML = `
    <div class="block">${emptyState('Serve-only mode', 'This instance runs with --serve: it shows the feed, and runs no pipeline.')}</div>`;
}

// Removed docs are hidden unless asked for: nothing more happens to them.
let showRemoved = false;

function toggleRemoved() {
  showRemoved = !showRemoved;
  lastPipelineKey = '';
  if (lastJobs) renderPipelineJobs(lastJobs);
}

function renderPipelineJobs(jobs) {
  const key = JSON.stringify([workspace, pipelineSortAsc, pipelineSearch, showRemoved, jobs]);
  if (key === lastPipelineKey) return;
  lastPipelineKey = key;

  const removed = jobs.filter(j => j.doc_status === 'removed').length;
  const btn = document.getElementById('removed-btn');
  btn.style.display = removed ? '' : 'none';
  btn.textContent = (showRemoved ? 'hide' : 'show') + ` removed (${removed})`;
  const shown = showRemoved ? jobs : jobs.filter(j => j.doc_status !== 'removed');
  const filtered = pipelineSearch
    ? shown.filter(j => j.file_name.toLowerCase().includes(pipelineSearch))
    : shown;
  const sorted = sortJobs(filtered);
  // the queue's places count across running and queued
  let rank = 1;
  const ranked = sorted.map(j => [j, jobGroup(j) <= 1 ? rank++ : null]);
  const section = g => {
    const rows = ranked.filter(([j]) => jobGroup(j) === g);
    if (!rows.length) return '';
    return `
      <div class="block">
        <div class="block-head"><div class="stats-heading">${SECTION_LABELS[g]} <span class="count">${rows.length}</span></div></div>
        <div class="job-list">${rows.map(([j, r]) => renderJobCard(j, r)).join('')}</div>
      </div>`;
  };
  const empty = pipelineSearch
    ? ['Nothing matches', `No document's name contains "${esc(pipelineSearch)}".`]
    : ['No documents yet', 'Upload files or add a feed in Sources; they show up here as they are read.'];
  document.getElementById('pipeline-list').innerHTML =
    [0, 1, 2].map(section).join('') || `<div class="block">${emptyState(...empty)}</div>`;
  renderPipelineKpis(jobs);
  document.getElementById('pipeline-sub').textContent = pipelineSearch
    ? `${filtered.length} of ${jobs.length} documents in ${wsName(workspace)}`
    : `How ${wsName(workspace)}'s documents become posts`;
}

async function loadPipeline() {
  try {
    const [resp, state, { workspaces }] = await Promise.all([
      fetch(withWs('/api/jobs')).then(r => r.json()),
      fetch('/api/paused').then(r => r.json()),
      fetch('/api/workspaces').then(r => r.json()),
    ]);
    const ws = workspaces.find(w => w.id === workspace) || {};
    serveMode = resp.serve_mode;
    setPipelineMode(serveMode);
    if (serveMode) {
      lastJobs = [];
      lastPipelineKey = '';
      renderServeMode();
    } else {
      lastJobs = resp.jobs;
      document.getElementById('pipeline-setup').classList.toggle('visible', !ws.mode);
      allPausedState = !!state.paused;
      wsPausedState = !!ws.paused;
      setPauseBtn(allPausedState);
      setPauseBtn(wsPausedState, 'ws-pause-btn');
      updatePauseBanner();
      const stratSel = document.getElementById('strategy-select');
      if (stratSel) stratSel.value = stratSel.dataset.prev = ws.strategy || 'spread';
      const delSel = document.getElementById('delivery-select');
      if (delSel) delSel.value = delSel.dataset.prev = ws.delivery || 'drip';
      renderPipelineJobs(lastJobs);
    }
  } catch {
    document.getElementById('pipeline-list').innerHTML = `<div class="block">${emptyState('Couldn\'t load the pipeline', 'It is tried again in a moment.')}</div>`;
  }
}

async function setDelivery(next) {
  const sel = document.getElementById('delivery-select');
  const prev = sel.dataset.prev || sel.value;
  try {
    await postJSON('/api/workspaces/delivery', { id: workspace, delivery: next });
    sel.dataset.prev = next;
    toast(`Delivery set to ${next === 'at_once' ? 'all at once' : 'drip'}`, 'ok');
  } catch (e) {
    sel.value = prev;
    toast(e.message || 'Failed to update delivery', 'error');
  }
}

async function setStrategy(next) {
  const sel = document.getElementById('strategy-select');
  const prev = sel.dataset.prev || sel.value;
  try {
    await postJSON('/api/workspaces/strategy', { id: workspace, strategy: next });
    sel.dataset.prev = next;
    toast(`Strategy set to ${next}`, 'ok');
  } catch (e) {
    sel.value = prev;
    toast(e.message || 'Failed to update strategy', 'error');
  }
}

// The pipeline's recent log: filtered as asked; kept at its end while
// following, else left where it was scrolled to.
let logEntries = [];

async function loadLogs() {
  try { logEntries = await fetch('/api/logs').then(r => r.json()); } catch { return; }
  renderLogs();
}

const isErrorLog = e => /error|failed|dead/i.test(e.tag + ' ' + e.msg);

function renderLogs() {
  const container = document.getElementById('log-entries');
  const panel = document.getElementById('log-panel');
  const q = document.getElementById('log-filter').value.trim().toLowerCase();
  const errorsOnly = document.getElementById('log-errors').checked;
  const follow = document.getElementById('log-follow').checked;
  const matches = e =>
    (!errorsOnly || isErrorLog(e)) &&
    (!q || (e.doc + ' ' + e.tag + ' ' + e.msg).toLowerCase().includes(q));
  const shown = logEntries.filter(matches);
  const top = panel.scrollTop;
  container.innerHTML = shown.length
    ? shown.map(e => `<div class="log-entry${isErrorLog(e) ? ' is-error' : ''}">
        <span class="log-doc" title="${esc(e.doc)}">${esc(e.doc)}</span><span class="log-tag">${esc(e.tag)}</span><span class="log-msg">${esc(e.msg)}</span>
      </div>`).join('')
    : `<div class="log-empty">${logEntries.length ? 'nothing matches' : 'nothing logged yet'}</div>`;
  panel.scrollTop = follow ? panel.scrollHeight : top;
}


// ---- Rewind & Force post ----

async function confirmResetFeed() {
  const ok = await openModal({
    title: 'Rewind feed?',
    body: "Queue this workspace's posts again? Its feed starts over from the beginning.",
    confirmLabel: 'Rewind feed',
    danger: true,
  });
  if (!ok) return;
  const btn = document.getElementById('rewind-btn');
  if (!btn || btn.disabled) return;
  btn.disabled = true;
  try {
    const res = await fetch(withWs('/api/reset-feed'), { method: 'POST' });
    if (!res.ok) throw new Error((await res.json().catch(() => ({}))).error);
    resetFeed();
    toast('Feed rewound', 'ok');
  } catch (err) { toast(err.message || 'Failed to rewind feed', 'error'); }
  setTimeout(() => { btn.disabled = false; }, 1500);
}

async function forcePost() {
  const btn = document.getElementById('more-btn');
  if (!btn || btn.disabled) return;
  btn.disabled = true;
  btn.classList.remove('empty');
  try {
    const res  = await fetch(withWs('/api/post'), { method: 'POST' });
    const data = await res.json();
    if (!res.ok) {
      toast(data.error || 'Failed to post', 'error');
    } else if (data.ok) {
      toast('Posted next item', 'ok');
    } else {
      btn.classList.add('empty');
      btn.textContent = 'Nothing queued';
      setTimeout(() => { btn.textContent = 'Post next'; btn.classList.remove('empty'); }, 2000);
    }
  } catch { toast('Failed to post', 'error'); }
  setTimeout(() => { btn.disabled = false; }, 1500);
}

// ---- Admin → Pipeline: every workspace, and the machine they share ----
async function loadAdminPipeline() {
  const box = document.getElementById('adminpipe-page');
  if (!cacheReady) { box.innerHTML = skeleton('stats'); return; }
  let s, state, data;
  try {
    [s, state, data] = await Promise.all([
      fetch('/api/stats').then(r => r.json()),
      fetch('/api/paused').then(r => r.json()),
      fetch('/api/workspaces').then(r => r.json()),
    ]);
  } catch {
    box.innerHTML = `<div class="block">${emptyState('Couldn\'t load the pipeline', 'It is tried again in a moment.')}</div>`;
    return;
  }
  allPausedState = !!state.paused;
  setPauseBtn(allPausedState);
  const backends = s.llm_backends || [];
  const live = data.workspaces.filter(w => !w.deleted_at);
  const row = w => `
    <div class="row">
      <div class="row-main">
        <div class="row-title"><a href="#/workspaces/${w.id}/pipeline">${esc(w.name)}</a></div>
        <div class="row-sub">${w.mode ? esc(w.mode.name) : 'not started'} · ${w.docs} docs</div>
      </div>
      <label class="pipeline-ctrl-group share" title="Its share of the machine's turns against the other workspaces">Share
        <input type="number" class="src-input" min="1" max="100" value="${w.weight}" style="width:72px" onchange="setWeight(${w.id}, this.value)">
      </label>
      <button class="src-btn" onclick="setWorkspacePaused(${w.id}, ${!w.paused})">${w.paused ? 'Resume' : 'Pause'}</button>
    </div>`;
  box.innerHTML = `
    <div class="block">
      <div class="kpi-grid three">
        ${kpi('Running', s.task_running, 'tasks at work now', s.task_running > 0 ? 'active' : '')}
        ${kpi('Waiting', s.task_pending, 'for their turn')}
        ${kpi('Failed', s.task_failed, 'none', s.task_failed > 0 ? 'warn' : '')}
      </div>
      ${s.task_failed > 0 ? `<button class="src-btn" style="margin-top:10px" onclick="retryDoc(this,null)">↻ Retry all failed tasks</button>` : ''}
    </div>
    <div class="block">
      <div class="block-head"><div class="stats-heading">Workspaces</div></div>
      <div class="row-list">${live.map(row).join('') || '<div class="row-empty">No workspace.</div>'}</div>
    </div>
    ${backends.length ? `
    <div class="block">
      <div class="block-head"><div class="stats-heading">Model servers</div></div>
      <div class="row-list">${backends.map(backendRow).join('')}</div>
    </div>` : ''}`;
  loadLogs();
}
