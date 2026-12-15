// The admin panel: a workspace's mode, read in a panel; the library of modes; a new
// workspace from one.

// ---- Mode ----
// A workspace in setup reads its documents' text and nothing more; started
// with a mode from the library, that mode is its for good.

let modeData = null;   // /api/mode for the workspace shown

async function loadMode() {
  try {
    const res = await fetch(withWs('/api/mode'));
    const data = await res.json();
    if (!res.ok) throw new Error(data.error || 'Failed');
    modeData = data;
  } catch (e) {
    toast(e.message || "Couldn't load the mode", 'error');
    return;
  }
  renderMode();
  if (!modeData.mode && accessHere() === 'manager') loadLab();
  else document.getElementById('mode-lab').hidden = true;
}

// ---- A mode, read in a panel: who made it, and its three instructions ----

const MODE_TABS = {
  compile:   'What it takes from each part of a document as a point.',
  post:      'How each point is written up as a post.',
  synthesis: 'How related points are written up together.',
  fields:    'What every point carries besides its claim and tags. Dates, people, sums and choices also show under its post.',
};

// where a synthesis takes its points from
const FROM_NAMES = {
  this_document:   "The point's own document",
  other_documents: "The workspace's other documents",
};
const FROM_LINES = {
  this_document:   "Its points come from the document of the point it starts from: the parts nearest to it.",
  other_documents: "Its points come from the workspace's other documents: those nearest in meaning to the point it starts from.",
};

const KIND_NAMES = {
  text: 'text', number: 'number', date: 'date', amount: 'amount of money', entities: 'people, organisations, places',
  choice: 'one of', yes_no: 'yes or no', list: 'list',
};

// A mode's fields, as a list a person reads.
const fieldList = m => m.fields.length ? m.fields.map(f => `
  <div class="mode-field">
    <div class="mode-field-head">
      <span class="mode-field-label">${esc(f.label)}</span>
      <span class="badge">${esc(KIND_NAMES[f.kind] || f.kind)}${f.kind === 'choice' ? ': ' + esc(f.choices.join(', ')) : ''}</span>
      ${f.required ? '<span class="badge ink">always</span>' : ''}
    </div>
    <div class="mode-field-about">${esc(f.description)}</div>
  </div>`).join('') : '<div class="row-empty">No fields: a point is its claim and its tags.</div>';
let panelMode = null, panelOpener = null;

// A library mode (or the workspace's) in the panel; managers of a workspace
// in setup can start with it from there.
function openModePanel(id, opener) {
  const { mode, library } = modeData;
  const m = (mode && mode.id === id) ? mode : library.find(m => m.id === id);
  const canStart = !mode && accessHere() === 'manager';
  showModePanel(m, {
    opener,
    badges: (mode && mode.id === m.id ? '<span class="badge ok">in use</span> ' : '') + (m.built_in ? '<span class="badge">built in</span>' : ''),
    action: canStart ? { label: `Start with ${m.name}`, run: () => startWorkspace(m.id) } : null,
  });
}

// Any mode in the panel, with one action (or none).
function showModePanel(m, { opener, badges = '', action = null } = {}) {
  panelMode = m;
  panelOpener = opener || document.activeElement;
  document.getElementById('mode-panel-name').textContent = m.name;
  document.getElementById('mode-panel-badges').innerHTML = badges;
  document.getElementById('mode-panel-by').textContent =
    `by ${m.author} · version ${m.version}${m.saved_by ? ` · saved by ${m.saved_by}` : ''}`;
  document.getElementById('mode-panel-about').textContent = m.about;
  const act = document.getElementById('mode-panel-start');
  act.style.display = action ? '' : 'none';
  if (action) {
    act.textContent = action.label;
    act.onclick = () => { closeModePanel(); action.run(); };
  }
  showModeTab('compile');
  document.getElementById('mode-panel').classList.add('open');
  document.addEventListener('keydown', modePanelKey);
  document.querySelector('#mode-panel [role=tab]').focus();
}

function showModeTab(k) {
  document.querySelectorAll('#mode-panel [role=tab]').forEach(t => {
    const on = t.dataset.ins === k;
    t.classList.toggle('active', on);
    t.setAttribute('aria-selected', String(on));
    t.tabIndex = on ? 0 : -1;
  });
  document.getElementById('mode-panel-hint').textContent =
    k === 'synthesis' ? MODE_TABS.synthesis + ' ' + FROM_LINES[panelMode.synthesis_from || 'this_document'] : MODE_TABS[k];
  const text = document.getElementById('mode-panel-text');
  const fields = document.getElementById('mode-panel-fields');
  text.hidden = k === 'fields';
  fields.hidden = k !== 'fields';
  if (k === 'fields') fields.innerHTML = fieldList(panelMode);
  else text.textContent = panelMode.instructions[k];
  text.scrollTop = fields.scrollTop = 0;
}

function closeModePanel() {
  document.getElementById('mode-panel').classList.remove('open');
  document.removeEventListener('keydown', modePanelKey);
  panelOpener?.focus?.();
}

// Escape closes; arrows move between the tabs.
function modePanelKey(e) {
  if (e.key === 'Escape') { e.stopPropagation(); closeModePanel(); return; }
  if (!e.target.matches('#mode-panel [role=tab]') || !['ArrowLeft', 'ArrowRight'].includes(e.key)) return;
  const tabs = [...document.querySelectorAll('#mode-panel [role=tab]')];
  const next = tabs[(tabs.indexOf(e.target) + (e.key === 'ArrowRight' ? 1 : tabs.length - 1)) % tabs.length];
  showModeTab(next.dataset.ins);
  next.focus();
}

document.getElementById('mode-panel').addEventListener('click', e => {
  if (e.target.id === 'mode-panel') closeModePanel();
});

function renderMode() {
  const { mode, library } = modeData;
  const manage = accessHere() === 'manager';
  document.getElementById('mode-sub').textContent = mode
    ? `How ${wsName(workspace)} reads its documents and writes its posts`
    : `${wsName(workspace)} hasn't started yet`;
  document.getElementById('mode-current').innerHTML = mode ? `
    <div class="card mode-current">
      <div class="in-use">
        <span class="in-use-label">In use</span>
        <span class="in-use-name">${esc(mode.name)}</span>
        <span class="in-use-meta">by ${esc(mode.author)} · version ${esc(mode.version)}</span>
      </div>
      <p class="mode-about">${esc(mode.about)}</p>
      <p class="mode-fixed">A workspace's mode is chosen once, when it starts, and stays: every point and post here was made the same way.</p>
      <div class="mode-card-actions">
        <button class="src-btn" onclick="openModePanel('${mode.id}', this)">Read its instructions</button>
        <button class="src-btn creator-only manager-only" onclick="cloneWorkspace(${workspace})"
                title="Same sources, a mode chosen afresh">Want a different mode? A new workspace from this one</button>
      </div>
    </div>` : `
    <div class="card mode-setup">
      <div class="mode-setup-title">Not started</div>
      <p>${esc(wsName(workspace))} watches its sources and reads their text, but makes no points and no posts until it has a mode.
         ${manage ? 'Try modes in the lab first: see the points and posts one makes from a few of your documents, change it until it suits you, then start. <b>A mode can\'t be changed once the workspace starts.</b>'
                  : 'Its managers choose one.'}</p>
    </div>`;
  document.getElementById('mode-library-head').textContent = mode ? 'All modes' : 'Choose a mode';
  document.getElementById('mode-library').innerHTML = library.map(m => `
    <div class="card mode-card${mode && mode.id === m.id ? ' in-use-card' : ''}">
      <div class="mode-card-head">
        <span class="mode-name">${esc(m.name)}</span>
        ${mode && mode.id === m.id ? '<span class="badge ok">in use</span>' : ''}
        ${m.built_in ? '<span class="badge">built in</span>' : ''}
      </div>
      <p class="mode-about">${esc(m.about)}</p>
      <div class="mode-by">by ${esc(m.author)} · version ${esc(m.version)}${m.saved_by ? ` · saved by ${esc(m.saved_by)}` : ''} · ${m.fields.length ? m.fields.map(f => esc(f.label)).join(', ') : 'no fields'}</div>
      <div class="mode-card-actions">
        <button class="src-btn" onclick="openModePanel('${m.id}', this)">View</button>
        <button class="src-btn" onclick="exportMode('${m.id}')" title="Download it as JSON, to keep or share">${icon('download')}Export</button>
        ${m.saved_by && (me.role === 'owner' || m.saved_by === me.name) ? `<button class="src-btn danger" onclick="deleteMode('${m.id}')">Delete</button>` : ''}
        ${!mode && manage ? `<button class="src-btn" onclick="tryInLab('${m.id}')">${icon('flask')}Try in the lab</button>
        <button class="src-btn primary mode-start" onclick="startWorkspace('${m.id}')">Start with ${esc(m.name)}</button>` : ''}
      </div>
    </div>`).join('');
}

// ---- The library: kept, shared, brought in ----

// A mode as its JSON, without what the library adds (origin, built in).
function modeDocument(m) {
  const { built_in, saved_by, saved_at, ...doc } = m;
  return doc;
}

function exportMode(id) {
  const m = modeData.library.find(m => m.id === id) || (modeData.mode && modeData.mode.id === id ? modeData.mode : null);
  const blob = new Blob([JSON.stringify(modeDocument(m), null, 2) + '\n'], { type: 'application/json' });
  const a = Object.assign(document.createElement('a'), { href: URL.createObjectURL(blob), download: `${m.id}.dwitter-mode.json` });
  document.body.append(a);
  a.click();
  a.remove();
  setTimeout(() => URL.revokeObjectURL(a.href), 1000);
}

async function saveToLibrary(mode, what) {
  try {
    await postJSON('/api/modes', { mode });
    toast(`${what} is saved as the mode "${mode.name}": it is in the list of modes`, 'ok');
    loadMode();
    return true;
  } catch (e) { toast(e.message || "Couldn't save it", 'error'); return false; }
}

const saveDraftToLibrary = () => saveToLibrary(modeDocument(labData.draft), 'The draft');

async function deleteMode(id) {
  const m = modeData.library.find(m => m.id === id);
  const ok = await openModal({
    title: `Delete "${m.name}" from the library?`,
    body: 'Workspaces started with it keep their own copy; it is only no longer offered.',
    confirmLabel: 'Delete it', danger: true,
  });
  if (!ok) return;
  try {
    await postJSON('/api/modes/delete', { id });
    toast(`"${m.name}" deleted from the library`, 'ok');
    loadMode();
  } catch (e) { toast(e.message || "Couldn't delete it", 'error'); }
}

// A mode from elsewhere: pasted or a file, read whole in the panel before
// it is added (its instructions decide what gets written).
async function importMode() {
  const text = await openModal({
    title: 'Import a mode',
    body: 'Paste a mode\'s JSON (an exported .dwitter-mode.json). You read all of it before it is added.',
    mode: 'textarea', placeholder: '{ "format": 2, "id": ..., "instructions": ..., "fields": ... }', confirmLabel: 'Read it',
  });
  if (!text) return;
  let m;
  try { m = JSON.parse(text); } catch { toast("That isn't JSON", 'error'); return; }
  if (!m || typeof m !== 'object' || !m.instructions || !Array.isArray(m.fields)) {
    toast("That isn't a mode: it has no instructions or fields", 'error');
    return;
  }
  m.reject_phrases = m.reject_phrases || [];
  showModePanel(m, {
    badges: '<span class="badge warn">not in the library yet</span>',
    action: { label: 'Add to library', run: () => saveToLibrary(m, 'The mode') },
  });
}

// ---- A new workspace from one: same sources, a mode chosen afresh ----

async function cloneWorkspace(id) {
  const from = wsName(id);
  const name = await openModal({
    title: `A new workspace from ${from}`,
    body: `It watches ${from}'s sources and gets its inbox files (linked, not copied), and starts in setup: try modes in its lab and choose one. ${from} stays as it is.`,
    mode: 'input', placeholder: `${from}, again`, confirmLabel: 'Make it',
  });
  if (!name || !name.trim()) return;
  try {
    const { id: made, not_carried } = await postJSON('/api/workspaces/clone', { id, name: name.trim() });
    toast(not_carried.length ? `Made; not carried over: ${not_carried.join('; ')}` : `Made "${name.trim()}": choose its mode`, not_carried.length ? 'error' : 'ok');
    await loadMe();
    fillWorkspaceSelect();
    wsInfo = {};
    go('workspaces/' + made + '/mode');
  } catch (e) { toast(e.message || "Couldn't make it", 'error'); }
}

async function startWorkspace(id) {
  const m = modeData.library.find(m => m.id === id);
  const ok = await openModal({
    title: `Start ${wsName(workspace)} with ${m.name}?`,
    body: `Its documents are read with the ${m.name} mode, and the feed fills from them. Once started, the mode can't be changed.`,
    confirmLabel: `Start with ${m.name}`,
  });
  if (!ok) return;
  try {
    const { queued } = await postJSON('/api/workspaces/start', { id: workspace, mode: id });
    toast(queued ? `Started: reading ${queued} document${queued === 1 ? '' : 's'}` : 'Started: documents are read as they arrive', 'ok');
    loadMode();
  } catch (e) { toast(e.message || 'Failed to start', 'error'); }
}

// A workspace's Mode tab, from its card.
function openMode(id) { go('workspaces/' + id + '/mode'); }
