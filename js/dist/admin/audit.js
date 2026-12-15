// The admin panel: the audit log.

// ---- Audit ----

// The log of the workspace shown (the owner: everyone's, if chosen),
// newest first, fifty at a time; filtered here, by outcome and text.
let auditEntries = [];
let auditOldest = null;
const auditScope = () => currentView === 'adminaudit' ? 'all' : workspace;


// "id=2 visibility=internal" -> "#2 · visibility: internal"; free text (a
// flag's comment, a feed's link) stays as it is.
function auditTarget(target) {
  const pair = /^([a-z_]+)=(.*)$/;
  const segments = [];
  for (const word of target.split(' ')) {
    const m = word.match(pair);
    if (m) segments.push(m[1] === 'id' ? '#' + m[2] : `${m[1].replace('_', ' ')}: ${m[2]}`);
    else if (segments.length) segments[segments.length - 1] += ' ' + word;   // a value with spaces, or free text
    else segments.push(word);
  }
  return segments.join(' · ');
}

async function loadAudit(older = false) {
  const before = older && auditOldest ? '&before=' + auditOldest : '';
  let entries;
  try {
    const res = await fetch(`/api/audit?workspace=${auditScope()}&limit=50${before}`);
    entries = await res.json();
    if (!res.ok) throw new Error(entries.error || 'failed');
  } catch (err) {
    auditEntries = [];
    document.getElementById('audit-list').innerHTML = `<div class="row-empty">${esc(err.message)}</div>`;
    document.getElementById('audit-older').style.display = 'none';
    return;
  }
  auditEntries = older ? auditEntries.concat(entries) : entries;
  auditOldest = auditEntries.length ? auditEntries[auditEntries.length - 1].id : null;
  document.getElementById('audit-older').style.display = entries.length === 50 ? '' : 'none';
  document.getElementById('audit-sub').textContent = auditScope() === 'all'
    ? 'Every workspace, and the instance itself, newest first'
    : `${wsName(workspace)}: changes to accounts, access, settings and sources; sign-ins and exports. Newest first`;
  renderAudit();
}

function auditRow(e) {
  const where = auditScope() === 'all' && e.workspace_name ? ` · ${e.workspace_name}` : '';
  const outcome = e.outcome === 'ok' ? '' : ` <span class="badge warn">${esc(e.outcome)}</span>`;
  return `
    <div class="audit-row">
      <span class="when" title="${esc(new Date(e.at * 1000).toLocaleString())}">${esc(reltime(e.at))}</span>
      <div class="body">
        <div class="what" title="${esc(e.action)}">${esc(e.label)}${outcome}</div>
        ${e.target || where ? `<div class="target">${esc(auditTarget(e.target))}${esc(where)}</div>` : ''}
        ${e.detail ? `<div class="why">${esc(e.detail)}</div>` : ''}
      </div>
      <span class="who" title="${esc(e.actor || 'not signed in')}">${esc(e.actor || 'not signed in')}</span>
    </div>`;
}

function renderAudit() {
  const q = document.getElementById('audit-filter').value.trim().toLowerCase();
  const outcome = document.getElementById('audit-outcome').value;
  const text = e => [e.actor, e.action, e.label, e.target, e.detail, e.workspace_name].join(' ').toLowerCase();
  const shown = auditEntries.filter(e => (!outcome || e.outcome === outcome) && (!q || text(e).includes(q)));
  const filtering = q || outcome;
  document.getElementById('audit-list').innerHTML = shown.length
    ? shown.map(auditRow).join('')
    : `<div class="row-empty">${filtering ? 'Nothing matches in what is loaded.' : 'Nothing recorded yet.'}</div>`;
}

function exportAudit(e) {
  e.preventDefault();
  location.href = `/api/audit?workspace=${auditScope()}&format=csv`;
}
