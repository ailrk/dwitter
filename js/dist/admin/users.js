// The admin panel: the accounts and what each may do.

// ---- Users ----
// Accounts and invites; an admin's own account is changed on /profile.

async function postJSON(url, body) {
  const res  = await fetch(url, { method: 'POST', body: JSON.stringify(body) });
  const data = await res.json().catch(() => ({}));
  if (!res.ok) throw new Error(data.error || 'failed');
  return data;
}

// The two permissions a user may be granted (the owner has both).
const PERMISSIONS = [['manage_users', 'Manage users'], ['create_workspaces', 'Create workspaces']];
const ACCESS_NAMES = { reader: 'Reader', editor: 'Editor', manager: 'Manager' };

// Who is using the panel: what they may do, and the workspaces they manage
// (all of them for the owner): those they may invite someone into.
async function loadMe() {
  me = await fetch('/api/me').then(r => r.json());
  me.manages_users = me.permissions.includes('manage_users');
  me.creates_workspaces = me.permissions.includes('create_workspaces');
  me.managed = me.workspaces.filter(w => w.access === 'manager');
  return me;
}

function fillWorkspaceSelect() {
  const options = me.workspaces.map(w =>
    `<option value="${w.id}"${w.id === workspace ? ' selected' : ''}>${esc(w.name)}</option>`).join('');
  document.getElementById('ws-select').innerHTML = options;
  document.getElementById('feed-ws-select').innerHTML = options;
  document.querySelector('.feed-ws').style.display = me.workspaces.length > 1 ? '' : 'none';
}

// Copy [text]; on a plain-HTTP address the clipboard API is missing, so
// fall back to selecting [input] and copying the selection.
async function copyText(text, input) {
  try {
    if (navigator.clipboard && window.isSecureContext) await navigator.clipboard.writeText(text);
    else {
      input.focus();
      input.select();
      if (!document.execCommand('copy')) throw new Error('copy refused');
    }
    toast('Link copied', 'ok');
  } catch {
    input?.select();
    toast('Select the link and copy it by hand', 'error');
  }
}

// A control turned on, or off with the reason shown in its field's hint
// (and on hover): one that can't be used always says why.
function setOff(el, reason) {
  el.disabled = !!reason;
  el.dataset.title ??= el.title;
  el.title = reason || el.dataset.title;
  const hint = el.closest('.form-field')?.querySelector('.field-hint');
  if (hint) hint.textContent = reason || '';
}

const initial = name => (name || '?').trim().charAt(0) || '?';
const shortDate = t => new Date(t * 1000).toLocaleDateString(undefined, { year: 'numeric', month: 'short', day: 'numeric' });
const wsName = id => (me?.workspaces.find(w => w.id === id) || { name: 'workspace #' + id }).name;

let usersData = null;   // last /api/users

async function loadUsers() {
  let data;
  try { [data] = await Promise.all([fetch('/api/users').then(r => r.json()), loadMe()]); } catch { return; }
  usersData = data;
  const wsSel = document.getElementById('invite-ws'), keep = wsSel.value;
  wsSel.innerHTML = '<option value="">none: an account only</option>' +
    me.managed.map(w => `<option value="${w.id}">${esc(w.name)}</option>`).join('');
  wsSel.value = me.managed.some(w => String(w.id) === keep) ? keep : '';
  inviteWsChanged();
  renderUsers();
  renderInvites();
}

// Is [u] the account using the panel?  The built-in owner has no account.
const isMe = u => me.fixed_password ? !!u.builtin : (!u.builtin && u.name === me.name);

function userRow(u) {
  const owner = u.builtin || u.role === 'owner';
  const you = isMe(u) ? ' <span class="badge info">you</span>' : '';
  const member = owner ? 'every workspace'
    : u.workspaces.length ? u.workspaces.map(w => `${esc(w.name)} · ${ACCESS_NAMES[w.access]}`).join(', ') : 'no workspace yet';
  const sub = u.builtin ? 'password set by --owner-password' : `since ${shortDate(u.created_at)} · ${member}`;
  const perms = owner ? '<span class="badge ink">Owner</span>'
    : PERMISSIONS.map(([k, l]) => `
        <label class="check perm-check${u.changeable ? '' : ' fixed'}">
          <input type="checkbox"${u.permissions.includes(k) ? ' checked' : ''}${u.changeable ? '' : ' disabled'}
                 onchange="setPermission(${u.id}, '${k}', this.checked)"> ${l}</label>`).join('');
  const actions = owner ? '' : [
    usersData.resets_passwords ? `<button class="src-btn" onclick="resetPassword(${u.id}, ${esc(JSON.stringify(u.name))})">${icon('key')}Set password</button>` : '',
    u.changeable ? `<button class="src-btn danger" onclick="deleteUser(${u.id}, ${esc(JSON.stringify(u.name))})">Delete</button>` : '',
  ].join('');
  return `
    <div class="row">
      <span class="avatar">${esc(initial(u.name))}</span>
      <div class="row-main">
        <div class="row-title">${esc(u.name)}${you}</div>
        <div class="row-sub">${sub}</div>
      </div>
      <div class="row-actions">${perms}${actions}</div>
    </div>`;
}

function renderUsers() {
  if (!usersData) return;
  const q = document.getElementById('users-filter').value.trim().toLowerCase();
  const builtin = usersData.owner_password_account ? [{ builtin: true, name: 'owner', role: 'owner' }] : [];
  const rows = [...builtin, ...usersData.users].filter(u => !q || u.name.toLowerCase().includes(q));
  document.getElementById('users-list').innerHTML = rows.length
    ? rows.map(userRow).join('')
    : `<div class="row-empty">${q ? 'No account matches.' : 'No accounts yet.'}</div>`;
}

function inviteRow(i) {
  const what = i.workspace ? `Into ${wsName(i.workspace)} as ${ACCESS_NAMES[i.access]}` : 'An account';
  return `
    <div class="row">
      <span class="avatar">✉</span>
      <div class="row-main">
        <div class="row-title">${esc(what)}</div>
        <div class="row-sub">created ${esc(reltime(i.created_at))} · expires ${esc(shortDate(i.expires_at))}</div>
      </div>
      <div class="row-actions"><button class="src-btn danger" onclick="deleteInvite(${i.id})">Revoke</button></div>
    </div>`;
}

function renderInvites() {
  const invites = usersData?.invites || [];
  document.getElementById('invites-section').style.display = invites.length ? '' : 'none';
  document.getElementById('invites-list').innerHTML = invites.map(inviteRow).join('');
}

// Run a change; say how it went; show the accounts as they are now.
// -> whether it worked.
async function act(fn, done) {
  try {
    await fn();
    if (done) toast(done, 'ok');
    return true;
  } catch (e) {
    toast(e.message || 'Failed', 'error');
    return false;
  } finally {
    loadUsers();
  }
}

// One permission given or taken: the user's whole set is sent.
function setPermission(id, permission, on) {
  const u = usersData.users.find(x => x.id === id);
  const set = new Set(u.permissions);
  if (on) set.add(permission); else set.delete(permission);
  act(() => postJSON('/api/users/permissions', { id, permissions: [...set].join(',') }), 'Permissions changed');
}
const deleteInvite = id => act(() => postJSON('/api/invites/delete', { id }), 'Invite revoked');

async function resetPassword(id, name) {
  const password = await openModal({
    title: `Set password for ${name}`,
    body: 'Choose a new password (at least 8 characters). Their active sessions will be signed out.',
    mode: 'input',
    inputType: 'password',
    placeholder: 'At least 8 characters',
    minLength: 8,
    confirmLabel: 'Update password',
  });
  if (password) act(() => postJSON('/api/users/password', { id, password }), `Password updated for ${name}`);
}

async function deleteUser(id, name) {
  const ok = await openModal({
    title: `Delete ${name}?`,
    body: 'This removes the account and signs out its sessions.',
    confirmLabel: 'Delete account',
    danger: true,
  });
  if (ok) act(() => postJSON('/api/users/delete', { id }), `Deleted ${name}`);
}

async function addUser(e) {
  e.preventDefault();
  const name = document.getElementById('nu-name'), pw = document.getElementById('nu-pw');
  const who = name.value.trim();
  const added = await act(
    () => postJSON('/api/users/add', { name: who, password: pw.value }),
    `Added ${who}: give them the password; they can change it on their profile`);
  if (added) name.value = pw.value = '';
}

// Into a workspace, the access is chosen; otherwise it is an account only.
function inviteWsChanged() {
  setOff(document.getElementById('invite-access'), document.getElementById('invite-ws').value ? null : 'choose a workspace first');
}

async function createInvite() {
  const ws = document.getElementById('invite-ws').value;
  const body = ws ? { workspace: Number(ws), access: document.getElementById('invite-access').value } : {};
  const made = await act(async () => {
    const { link } = await postJSON('/api/invites', body);
    document.getElementById('invite-link').value = location.origin + link;
    document.getElementById('invite-out').style.display = '';
  }, 'Invite link created: it works once, for a week');
  if (made) document.getElementById('invite-link').select();
}

function copyInvite() {
  const input = document.getElementById('invite-link');
  copyText(input.value, input);
}
