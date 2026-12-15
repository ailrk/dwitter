// The admin panel: the workspaces: the list, one's settings and stats, and the changes
// made to them.

// ---- Workspaces ----

// The header's choice of workspace, and the Workspaces tab.
async function loadWorkspaces() {
  let data;
  try { [data] = await Promise.all([fetch('/api/workspaces').then(r => r.json()), loadMe()]); } catch { return; }
  wsInfo = Object.fromEntries(data.workspaces.map(w => [w.id, w]));
  fillWorkspaceSelect();
  document.getElementById('ws-list').innerHTML = data.workspaces.map(w => {
    const pills = [
      w.deleted_at
        ? `<span class="ws-pill warn">deleted · restorable until ${esc(new Date(w.purge_at * 1000).toLocaleDateString())}</span>`
        : `<span class="ws-pill">${w.docs} docs</span>`,
      w.paused && !w.deleted_at ? '<span class="ws-pill warn">paused</span>' : '',
      w.legal_hold ? '<span class="ws-pill gold">legal hold</span>' : '',
    ].filter(Boolean).join('');
    const sub = `<div class="src-state">${w.mode ? esc(w.mode.name) : 'Not started'}</div>`;
    if (w.deleted_at) return `
      <div class="ws-card is-deleted opens">
        <div class="ws-card-main"><div class="ws-card-title"><span class="ws-card-name">${esc(w.name)}</span>${pills}</div>${sub}</div>
        ${w.manageable ? `<button class="src-btn" onclick="workspaceAction('restore', ${w.id})">Restore</button>` : ''}
      </div>`;
    return `
      <div class="ws-card opens" onclick="go('workspaces/${w.id}')">
        <div class="ws-card-main">
          <div class="ws-card-title"><span class="ws-card-name"><a href="#/workspaces/${w.id}">${esc(w.name)}</a></span>${pills}</div>
          ${sub}
        </div>
        ${icon('chevron', 'chev-right')}
      </div>`;
  }).join('') || '<div class="row-empty">No workspace yet.</div>';
}

// ---- A workspace's settings: who reads it, who works in it, and what can be done with it ----
async function loadSettings() {
  const box = document.getElementById('settings-page');
  let w;
  try { w = (await fetch('/api/workspaces').then(r => r.json())).workspaces.find(x => x.id === workspace); } catch { return; }
  if (!w) return;
  document.getElementById('settings-sub').textContent = `Who reads ${w.name}, and who works in it`;
  const owner = me.role === 'owner';
  const actions = [
    me.creates_workspaces ? `<button class="src-btn" onclick="cloneWorkspace(${w.id})">New workspace from this one…</button>` : '',
    owner && !w.default ? `<button class="src-btn" onclick="workspaceAction('hold', ${w.id}, ${!w.legal_hold})">${w.legal_hold ? 'Release legal hold' : 'Place legal hold'}</button>` : '',
    !w.default ? (w.legal_hold
      ? '<button class="src-btn" disabled title="Release the legal hold first">Delete workspace</button>'
      : `<button class="src-btn danger ws-delete" onclick="deleteWorkspace(${w.id}, ${esc(JSON.stringify(w.name))})">Delete workspace…</button>`) : '',
  ].filter(Boolean).join('');
  box.innerHTML = `
    <div class="block">
      <div class="card setting-row">
        <div><div class="setting-name">Visibility</div><div class="setting-help">Who reads its feed besides its members</div></div>
        <select class="src-input" aria-label="Visibility" onchange="setVisibility(${w.id}, this.value)">
          ${[['private', 'Members only'], ['internal', 'Signed-in users'], ['public', 'Anyone']].map(([v, l]) =>
            `<option value="${v}"${v === w.visibility ? ' selected' : ''}>${l}</option>`).join('')}
        </select>
      </div>
    </div>
    <div class="block">
      <div class="block-head"><div class="stats-heading">Members</div></div>
      <div class="perm-line">Reader: reads its feed and documents · Editor: also adds documents and flags posts · Manager: also runs it</div>
      <div id="members-${w.id}" class="members card"></div>
    </div>
    ${actions ? `<div class="block"><div class="block-head"><div class="stats-heading">This workspace</div></div>
      <div class="user-actions">${actions}</div></div>` : ''}`;
  loadMembers(w.id);
}

// ---- A workspace's stats ----
async function loadWsStats() {
  const page = document.getElementById('wsstats-page');
  document.getElementById('wsstats-sub').textContent = `${wsName(workspace)}: documents, work and posts`;
  try {
    page.innerHTML = renderStats(await fetch(withWs('/api/workspace-stats')).then(r => r.json()));
  } catch {
    page.innerHTML = `<div class="block">${emptyState('Couldn\'t load the numbers', 'They are tried again in a moment.')}</div>`;
  }
}

// A workspace's members, for the owner and its managers: existing accounts,
// plus workspace-scoped invite links (available to workspace managers too).
const openMembers = new Set();

function toggleMembers(id, btn) {
  if (openMembers.has(id)) openMembers.delete(id); else openMembers.add(id);
  btn?.setAttribute('aria-expanded', String(openMembers.has(id)));
  const box = document.getElementById('members-' + id);
  box.style.display = openMembers.has(id) ? '' : 'none';
  if (openMembers.has(id)) loadMembers(id);
}

async function loadMembers(id) {
  const box = document.getElementById('members-' + id);
  if (!box) return;
  box.style.display = '';
  let members, users, invites;
  try {
    [members, { users, invites }] = await Promise.all([
      fetch('/api/workspaces/members?id=' + id).then(r => r.json()),
      fetch('/api/users').then(r => r.json())]);
  } catch { return; }
  const access = (a, onchange) => `<select class="src-input user-role" onchange="${onchange}">` +
    ['reader', 'editor', 'manager'].map(x => `<option${x === a ? ' selected' : ''}>${x}</option>`).join('') + '</select>';
  const others = users.filter(u => u.role === 'user' && !members.some(m => m.id === u.id));
  const wsInvites = (invites || []).filter(i => i.workspace === id);

  box.innerHTML = `
    <div class="members-subhead">Members</div>
    ${members.length ? members.map(m => `
      <div class="stat-row">
        <span class="stat-label">${esc(m.name)}</span>
        <span class="user-actions">
          ${access(m.access, `memberAction('set', ${id}, ${m.id}, this.value)`)}
          <button class="src-btn danger" style="margin-left:0" onclick="memberAction('remove', ${id}, ${m.id})">Remove</button>
        </span>
      </div>`).join('')
      : '<div class="files-more">No members yet (owners always have access).</div>'}
    ${others.length ? `
      <div class="src-add-row" style="margin-top:8px">
        <select id="add-member-${id}" class="src-input user-role">
          ${others.map(u => `<option value="${u.id}">${esc(u.name)}</option>`).join('')}</select>
        <select id="add-access-${id}" class="src-input user-role">
          <option>reader</option><option>editor</option><option>manager</option></select>
        <button class="src-btn" onclick="memberAction('set', ${id},
          Number(document.getElementById('add-member-${id}').value),
          document.getElementById('add-access-${id}').value)">Add member</button>
      </div>` : ''}
    <div class="members-subhead">Invite a new user to this workspace</div>
    <div class="src-add-row">
      <select id="ws-invite-access-${id}" class="src-input user-role">
        <option>reader</option><option>editor</option><option>manager</option>
      </select>
      <button class="src-btn" onclick="createWorkspaceInvite(${id})">${icon('link')}Create invite link</button>
    </div>
    <div id="ws-invite-out-${id}" class="src-add-row" style="display:none; margin-top:8px">
      <input id="ws-invite-link-${id}" class="src-input" readonly onclick="this.select()">
      <button class="src-btn" onclick="copyWsInvite(${id})">Copy</button>
    </div>
    ${wsInvites.length ? `
      <div class="members-subhead">Pending workspace invites</div>
      ${wsInvites.map(i => `
        <div class="stat-row">
          <span class="stat-label">${esc(i.access)} · created ${reltime(i.created_at)}</span>
          <span class="user-actions">
            <span class="src-state">expires ${esc(new Date(i.expires_at * 1000).toLocaleDateString())}</span>
            <button class="src-btn danger" style="margin-left:0" onclick="revokeWorkspaceInvite(${id}, ${i.id})">Revoke</button>
          </span>
        </div>`).join('')}` : ''}
  `;
}

async function createWorkspaceInvite(id) {
  const access = document.getElementById(`ws-invite-access-${id}`).value;
  try {
    const { link } = await postJSON('/api/invites', { role: 'user', workspace: id, access });
    await loadMembers(id);
    const out = document.getElementById(`ws-invite-out-${id}`);
    const inp = document.getElementById(`ws-invite-link-${id}`);
    if (out && inp) {
      inp.value = location.origin + link;
      out.style.display = '';
    }
    toast('Invite link created (valid 7 days)', 'ok');
  } catch (err) {
    toast(err.message || 'Failed to create invite', 'error');
  }
}

function copyWsInvite(id) {
  const input = document.getElementById(`ws-invite-link-${id}`);
  if (input) copyText(input.value, input);
}

async function revokeWorkspaceInvite(wsId, inviteId) {
  try {
    await postJSON('/api/invites/delete', { id: inviteId });
    toast('Invite revoked', 'ok');
    loadMembers(wsId);
  } catch (err) { toast(err.message || 'Failed to revoke invite', 'error'); }
}

const setWorkspacePaused = (id, on) => workspaceChange('pause', { id, on }, on ? 'Workspace paused' : 'Workspace resumed');
const setWorkspaceSetting = (kind, id, value) => workspaceChange(kind, { id, [kind]: value }, `${kind.charAt(0).toUpperCase() + kind.slice(1)} updated`);

async function memberAction(action, id, user, access) {
  try {
    await postJSON('/api/workspaces/members/' + action, { id, user, access });
    toast(action === 'remove' ? 'Member removed' : 'Member access updated', 'ok');
  } catch (err) { toast(err.message || 'Failed', 'error'); }
  loadMembers(id);
}

function switchWorkspace(id, quiet = false) {
  workspace = Number(id);
  localStorage.setItem('dwitter.workspace', workspace);
  document.getElementById('ws-select').value = workspace;
  document.getElementById('feed-ws-select').value = workspace;
  applyAccess();
  // everything shown belonged to the other workspace
  srcCards.clear();
  document.getElementById('sources-list').dataset.names = '';
  dismissRandom();
  connectStream();
  feedDirty = currentView !== 'feed';
  if (currentView === 'feed') clearFilters();
  if (!quiet) renderRoute();
}

async function createWorkspace() {
  const name = await openModal({
    title: 'New workspace', mode: 'input', placeholder: 'A name: a client, a case, a subject', confirmLabel: 'Create',
  });
  if (!name || !name.trim()) return;
  try {
    const { id } = await postJSON('/api/workspaces/add', { name: name.trim() });
    toast(`Created ${name.trim()}`, 'ok');
    await loadMe();
    fillWorkspaceSelect();
    wsInfo = {};
    go('workspaces/' + id);
  } catch (err) { toast(err.message || 'Failed', 'error'); }
}

async function deleteWorkspace(id, name) {
  const ok = await openModal({
    title: `Delete workspace "${name}"?`,
    body: 'Its sources stop and its posts leave the feed.\nIt can be restored for 7 days, then everything in it is deleted for good.',
    confirmLabel: 'Delete workspace',
    danger: true,
  });
  if (ok) workspaceAction('delete', id);
}

// A change to a workspace; say how it went; show the workspaces as they are now.
async function workspaceChange(path, body, done) {
  try {
    await postJSON('/api/workspaces/' + path, body);
    if (done) toast(done, 'ok');
  } catch (err) { toast(err.message || 'Failed', 'error'); }
  wsInfo = {};
  if (currentView === 'workspaces')    loadWorkspaces();
  if (currentView === 'settings')      loadSettings();
  if (currentView === 'adminpipeline') loadAdminPipeline();
}

const setWeight = (id, weight) => workspaceChange('weight', { id, weight: Number(weight) }, 'Weight updated');
const setVisibility = (id, visibility) => workspaceChange('visibility', { id, visibility }, 'Visibility updated');

function workspaceAction(action, id, on) {
  const done = {
    delete: 'Workspace deleted: restorable for 7 days',
    restore: 'Workspace restored',
    hold: on ? 'Legal hold placed' : 'Legal hold lifted',
  }[action];
  return workspaceChange(action, { id, on }, done);
}
