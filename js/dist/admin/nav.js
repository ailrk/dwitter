// The admin panel: where one is, from the address; the tabs and the views they show.

// ---- Where one is ----
// The panel is a small tree, and the address says where one is:
//   #/feed[/<workspace>]                one workspace's feed
//   #/workspaces                        the list
//   #/workspaces/<id>[/<tab>]           one workspace: pipeline · sources · mode · stats · audit · settings
//   #/users
//   #/admin[/<tab>]                     pipeline · stats · audit, of every workspace together
const WS_TABS = [
  ['pipeline', 'Pipeline', 'manager'], ['sources', 'Sources', 'editor'], ['mode', 'Mode', 'editor'],
  ['stats', 'Stats', 'manager'], ['audit', 'Audit', 'manager'], ['settings', 'Settings', 'manager'],
];   // each tab's icon is its key
const ADMIN_TABS = [['pipeline', 'Pipeline'], ['stats', 'Stats'], ['audit', 'Audit']];
const VIEW_EL = {
  feed: 'view-feed', workspaces: 'view-workspaces', users: 'view-users',
  pipeline: 'view-pipeline', sources: 'view-sources', mode: 'view-mode', stats: 'view-wsstats',
  audit: 'view-audit', settings: 'view-settings',
  adminpipeline: 'view-adminpipeline', adminstats: 'view-adminstats', adminaudit: 'view-audit',
};
let routed = false, routing = false, routeAgain = false;

// Whether the leaf shown is one the user may open now.
function routeAllowed() {
  if (currentView === 'feed') return canRead();
  if (currentView === 'workspaces') return true;
  if (currentView === 'users') return me.manages_users;
  if (currentView.startsWith('admin')) return me.role === 'owner';
  return mayOpen(currentView);
}
let wsInfo = {};   // /api/workspaces by id: what decides where a workspace opens

const go = path => { if (location.hash === '#/' + path) renderRoute(); else location.hash = '#/' + path; };
// the workspace picked in a crumb: the same tab of the other one
const pickWorkspace = id => go('workspaces/' + id + '/' + (parseRoute().tab || ''));
// a leaf of the tree by its old name: the workspace shown, that tab
const showView = view => go(WS_TABS.some(t => t[0] === view) ? 'workspaces/' + workspace + '/' + view : view);

function parseRoute() {
  const p = location.hash.replace(/^#\/?/, '').split('/').filter(Boolean);
  const top = ['feed', 'workspaces', 'users', 'admin'].includes(p[0]) ? p[0] : 'feed';
  if (top === 'workspaces' && Number(p[1])) return { top, ws: Number(p[1]), tab: p[2] || null };
  if (top === 'feed' && Number(p[1])) return { top, ws: Number(p[1]) };
  if (top === 'admin') return { top, tab: p[1] || null };
  return { top };
}

// Whether one may open a workspace's tab: by one's access to it.
const mayOpen = tab => {
  const need = (WS_TABS.find(t => t[0] === tab) || [])[2];
  return !!need && (rank[accessHere()] || 0) >= rank[need];
};

// Where a workspace opens: its mode while it is not started, else the first tab one may use.
function defaultTab() {
  const w = wsInfo[workspace];
  if (w && !w.mode && !w.deleted_at) {
    const first = w.docs ? 'mode' : 'sources';   // documents first, then a mode
    if (mayOpen(first)) return first;
  }
  return WS_TABS.map(t => t[0]).find(mayOpen) || null;
}

async function renderRoute() {
  if (!routed || !me) return;
  if (routing) { routeAgain = true; return; }   // the address changed while one was being opened
  routing = true;
  try {
    let r = parseRoute(), rewritten = null;
    if (r.top === 'users' && !me.manages_users) { r = { top: 'feed' }; rewritten = 'feed'; }
    if (r.top === 'admin' && me.role !== 'owner') { r = { top: 'feed' }; rewritten = 'feed'; }
    if (r.top === 'feed' && !r.ws && !me.workspaces.some(w => w.id === workspace)) { r = { top: 'workspaces' }; rewritten = 'workspaces'; }
    if ((r.top === 'workspaces' || r.top === 'feed') && r.ws && !me.workspaces.some(w => w.id === r.ws)) {
      r = { top: r.top }; rewritten = r.top;
    }
    if (r.ws && r.ws !== workspace) switchWorkspace(r.ws, true);
    if (r.top === 'workspaces' && r.ws) {
      if (!wsInfo[r.ws]) { try { wsInfo = Object.fromEntries((await fetch('/api/workspaces').then(x => x.json())).workspaces.map(w => [w.id, w])); } catch {} }
      if (!r.tab || !mayOpen(r.tab)) {
        r.tab = defaultTab();
        if (!r.tab) { r = { top: 'workspaces' }; rewritten = 'workspaces'; }
        else rewritten = 'workspaces/' + r.ws + '/' + r.tab;
      }
    }
    if (r.top === 'admin' && !ADMIN_TABS.some(t => t[0] === r.tab)) { r.tab = 'pipeline'; rewritten = 'admin/pipeline'; }
    if (rewritten !== null) history.replaceState(null, '', '#/' + rewritten);
    const leaf = r.top === 'workspaces' ? (r.ws ? r.tab : 'workspaces')
               : r.top === 'admin' ? 'admin' + r.tab : r.top;
    showLeaf(leaf);
    renderNav(r);
  } finally { routing = false; }
  if (routeAgain) { routeAgain = false; renderRoute(); }
}

function renderNav(r) {
  document.querySelectorAll('#nav-top .nav-btn').forEach(b => b.classList.toggle('active', b.dataset.top === r.top));
  const sub = document.getElementById('subnav');
  const inWorkspace = r.top === 'workspaces' && r.ws, inAdmin = r.top === 'admin';
  sub.hidden = !(inWorkspace || inAdmin);
  sub.classList.toggle('bare', !!inAdmin);
  document.body.classList.toggle('in-sub', !!(inWorkspace || inAdmin));
  document.getElementById('crumb').style.display = inWorkspace ? '' : 'none';
  const tabs = inWorkspace ? WS_TABS.filter(t => mayOpen(t[0])).map(t => [t[0], t[1], 'workspaces/' + r.ws + '/' + t[0]])
                           : inAdmin ? ADMIN_TABS.map(t => [t[0], t[1], 'admin/' + t[0]]) : [];
  document.getElementById('subtabs').innerHTML = tabs.map(([k, label, path]) =>
    `<button role="tab" class="sub-btn${k === r.tab ? ' active' : ''}" aria-selected="${k === r.tab}" onclick="go('${path}')">${icon(k)}${label}</button>`).join('');
  document.querySelector('#subtabs .active')?.scrollIntoView({ block: 'nearest', inline: 'nearest' });
}

function showLeaf(leaf) {
  scrollPositions[currentView] = window.scrollY;
  const changed = leaf !== currentView;
  currentView = leaf;
  // (two leaves may share one element: hide them all, then show the one)
  for (const id of new Set(Object.values(VIEW_EL))) document.getElementById(id).style.display = 'none';
  document.getElementById(VIEW_EL[leaf]).style.display = '';
  window.scrollTo(0, changed ? scrollPositions[leaf] || 0 : window.scrollY);
  if (leaf === 'pipeline')      loadPipeline();
  if (leaf === 'adminpipeline') loadAdminPipeline();
  if (leaf === 'stats')         loadWsStats();
  if (leaf === 'adminstats')    loadStats();
  if (leaf === 'sources')       loadSources();
  if (leaf === 'mode')          loadMode();
  if (leaf === 'settings')      loadSettings();
  if (leaf === 'users')         loadUsers();
  if (leaf === 'workspaces')    loadWorkspaces();
  if (leaf === 'audit' || leaf === 'adminaudit') loadAudit();
  if (leaf === 'feed') {
    dismissRandom();
    if (feedDirty) { feedDirty = false; clearFilters(); }
  }
}

async function flagDweet(btn, id) {
  const comment = await openModal({
    title: 'Flag post',
    body: 'Optionally provide a correction to guide re-compilation of this document.',
    mode: 'textarea',
    placeholder: 'Optional correction (leave blank to just flag)…',
    confirmLabel: 'Flag post',
    danger: true,
  });
  if (comment === null) return;
  try {
    const res = await fetch(`/api/flag?id=${id}`, {
      method: 'POST',
      headers: { 'Content-Type': 'text/plain' },
      body: comment,
    });
    if (!res.ok) {
      const data = await res.json().catch(() => ({}));
      toast(data.error || 'Could not flag post', 'error');
      return;
    }
    btn.closest('.dweet').remove();
    toast('Post flagged — document queued for re-pass', 'ok');
  } catch { toast('Connection lost', 'error'); }
}
