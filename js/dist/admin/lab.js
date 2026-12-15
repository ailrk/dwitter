// The admin panel: the lab: a mode tried on a few documents, changed, tried again.

// ---- The lab: a mode tried on a few documents, changed, tried again ----

let labData = null;        // /api/lab
let labTrial = null;       // /api/lab/trial: the trial shown
let labEdit = null;        // the draft as being edited, not yet saved
let labTab = 'about';
let labStage = 'points';   // which stage of the trial is shown: points, posts, syntheses
let labSettled = null;     // the trial looked at once more after it finished
let labPoll = null;
const labPicked = new Set();

async function loadLab() {
  try {
    const res = await fetch(withWs('/api/lab'));
    const data = await res.json();
    if (!res.ok) throw new Error(data.error || 'Failed');
    labData = data;
  } catch (e) { toast(e.message || "Couldn't load the lab", 'error'); return; }
  // a choice of documents no longer there is dropped
  [...labPicked].forEach(id => { if (!labData.docs.some(d => d.id === id)) labPicked.delete(id); });
  if (labTrial && !labData.trials.some(t => t.id === labTrial.id)) labTrial = null;
  if (!labTrial && labData.trials.length) await loadTrial(labData.trials[0].id);
  renderLab();
}

const labDirty = () => !!labEdit && JSON.stringify(labEdit) !== JSON.stringify(labData.draft);

function renderLab() {
  const box = document.getElementById('mode-lab');
  box.hidden = false;
  const d = labData.draft;
  box.innerHTML = `
    <div class="block-head"><div class="stats-heading">Lab</div></div>
    ${!d ? `<div class="card lab-empty">
        <b>Nothing in the lab yet.</b> Pick a mode below and choose <b>Try in the lab</b>: you can change its instructions
        and fields, try it on a few documents, and read the points, posts and syntheses it makes, stage by stage. Nothing is published.
      </div>` : `
    <div class="card lab-draft">
      <div class="lab-draft-head">
        <div>
          <div class="mode-card-head"><span class="mode-name">${esc(d.name)}</span><span class="badge info">draft</span></div>
          <div class="mode-by">${esc(d.about)}</div>
          <div class="mode-by">fields: ${d.fields.length ? d.fields.map(f => esc(f.label)).join(', ') : 'none'}</div>
        </div>
        <div class="lab-draft-actions">
          <button class="src-btn" onclick="toggleLabEditor()">${labEdit ? 'Close the editor' : 'Edit'}</button>
          <button id="lab-to-library" class="src-btn" onclick="saveDraftToLibrary()" title="Add this draft to the list of modes below: to start other workspaces with it, or export it">Save as a mode</button>
          <button id="lab-start" class="src-btn primary" onclick="startFromDraft()">${icon('play')}Start with this draft</button>
        </div>
      </div>
      <div id="lab-editor"></div>
    </div>
    <div class="card lab-try">
      <div class="lab-try-head">
        <div class="stats-heading">Try it</div>
        <div class="lab-pick-tools">
          <input id="lab-doc-filter" class="src-input" type="search" placeholder="Filter documents…" aria-label="Filter documents" oninput="renderLabDocs()">
          <button class="src-btn" onclick="pickAllLabDocs(true)">Select all</button>
          <button class="src-btn" onclick="pickAllLabDocs(false)">Clear</button>
        </div>
      </div>
      <div class="dropzone lab-drop" tabindex="0" id="lab-drop">
        ${icon('cloud', 'drop-ic')}
        Drop test files here, or <u>choose files</u>
        <span class="hint">PDF or text. They are read at once and used only by trials here: they are not this workspace's documents, and they are deleted when it starts.</span>
        <input type="file" multiple hidden id="lab-file-input">
      </div>
      <div id="lab-docs" class="lab-docs"></div>
      <div class="lab-try-actions">
        <label class="pipeline-ctrl-group">Of each
          <select id="lab-chunks">
            <option value="1">the first part</option><option value="2">the first 2 parts</option>
            <option value="3">the first 3 parts</option><option value="0">all of it</option>
          </select>
        </label>
        <span id="lab-try-hint" class="edit-state"></span>
        <button id="lab-run" class="src-btn primary" onclick="runTrial()">${icon('flask')}Run trial</button>
      </div>
    </div>
    ${labData.trials.length ? `
    <div class="block-head lab-trials-head"><div class="stats-heading">Trials</div></div>
    <div class="row-list">${labData.trials.map(trialRow).join('')}</div>
    <div id="lab-results"></div>` : ''}`}`;
  if (d) {
    renderLabEditor();
    renderLabDocs();
    wireLabDrop();
    renderTrialResults();
  }
}

function trialRow(t) {
  const state = t.pending ? `<span class="badge info">running · ${t.pending} to go</span>`
              : t.failed ? `<span class="badge warn">${t.failed} failed</span>`
              : '<span class="badge ok">done</span>';
  return `
    <button class="row lab-trial${labTrial && labTrial.id === t.id ? ' chosen' : ''}" onclick="loadTrial(${t.id}).then(renderLab)">
      <div class="row-main">
        <div class="row-title">Trial ${t.id} · ${esc(t.mode || '?')}</div>
        <div class="row-sub">${t.docs.length} document${t.docs.length === 1 ? '' : 's'} · ${t.chunks ? `first ${t.chunks} part${t.chunks === 1 ? '' : 's'} each` : 'all of each'} · ${t.points} points · ${t.syntheses} syntheses · ${esc(reltime(t.at))}${t.by ? ' by ' + esc(t.by) : ''}</div>
      </div>
      ${state}
    </button>`;
}

// --- the editor: the draft's every part, changed in place, saved whole ---

function toggleLabEditor() {
  labEdit = labEdit ? null : JSON.parse(JSON.stringify(labData.draft));
  renderLab();
}

const LAB_TABS = [['about', 'About'], ['compile', 'Points'], ['post', 'Posts'], ['synthesis', 'Syntheses'], ['fields', 'Fields'], ['reject', 'Rejects']];
const FIELD_KINDS = ['text', 'number', 'date', 'amount', 'entities', 'choice', 'yes_no', 'list'];

function renderLabEditor() {
  const box = document.getElementById('lab-editor');
  if (!labEdit) { box.innerHTML = ''; return; }
  const e = labEdit;
  const body = {
    about: () => `
      <div class="form-grid lab-about">
        ${[['name', 'Name'], ['id', 'Id (a-z, 0-9, -)'], ['author', 'Author'], ['version', 'Version']].map(([k, l]) => `
          <div class="form-field"><label>${l}</label><input class="src-input" value="${esc(e[k])}" oninput="labEdit['${k}'] = this.value; labEdited()"></div>`).join('')}
      </div>
      <div class="form-field"><label>About</label><input class="src-input" value="${esc(e.about)}" oninput="labEdit.about = this.value; labEdited()"></div>`,
    compile: () => labText('compile', MODE_TABS.compile),
    post: () => labText('post', MODE_TABS.post),
    synthesis: () => `
      <div class="lab-from">
        <label for="lab-from">Where its points come from</label>
        <select id="lab-from" class="src-input" onchange="setLabFrom(this.value)">
          ${Object.entries(FROM_NAMES).map(([k, l]) => `<option value="${k}"${(e.synthesis_from || 'this_document') === k ? ' selected' : ''}>${esc(l)}</option>`).join('')}
        </select>
        <div class="mode-tab-hint">${esc(FROM_LINES[e.synthesis_from || 'this_document'])}
          Try it below: a trial writes a few syntheses, so you can read what each kind of group makes.</div>
      </div>
      ${labText('synthesis', MODE_TABS.synthesis)}
      <div><button class="src-btn" onclick="useSuggestedSynthesis()">Use the suggested instructions for this source</button></div>`,
    fields: () => `
      <div class="mode-tab-hint">${MODE_TABS.fields} Up to 12; a name is lower-case letters, digits and _.</div>
      <div class="lab-fields">${e.fields.map(fieldRow).join('')}</div>
      <button class="src-btn" onclick="addLabField()" ${e.fields.length >= 12 ? 'disabled' : ''}>Add a field</button>`,
    reject: () => `
      <div class="mode-tab-hint">Phrases a point's claim must not contain, one per line: a point that has one is dropped.</div>
      <textarea class="edit-text" oninput="labEdit.reject_phrases = this.value.split('\\n').map(s => s.trim()).filter(Boolean); labEdited()">${esc(e.reject_phrases.join('\n'))}</textarea>`,
  };
  box.innerHTML = `
    <div class="mode-tabs" role="tablist">${LAB_TABS.map(([k, l]) =>
      `<button role="tab" class="${k === labTab ? 'active' : ''}" aria-selected="${k === labTab}" onclick="labTab='${k}'; renderLabEditor()">${l}</button>`).join('')}</div>
    <div class="lab-tab">${body[labTab]()}</div>
    <div class="edit-actions">
      <span id="lab-edit-state" class="edit-state"></span>
      <button class="src-btn" onclick="labEdit = JSON.parse(JSON.stringify(labData.draft)); renderLabEditor(); labEdited()">Discard changes</button>
      <button id="lab-save" class="src-btn primary" onclick="saveDraft()">Save the draft</button>
    </div>`;
  labEdited();
}

const labText = (k, hint) => `
  <div class="mode-tab-hint">${hint}</div>
  <textarea class="edit-text lab-ins" oninput="labEdit.instructions['${k}'] = this.value; labEdited()">${esc(labEdit.instructions[k])}</textarea>
  ${labData.prompts && labData.prompts[k] ? `<details class="lab-prompt"><summary>What the model is told (as saved): these instructions, then what dwitter adds</summary>
    <pre>${esc(labData.prompts[k])}</pre></details>` : ''}`;

// A synthesis's source changed: if its instructions were still the suggested ones for the old source, they follow.
function setLabFrom(to) {
  const was = labEdit.synthesis_from || 'this_document';
  if (labEdit.instructions.synthesis.trim() === (labData.suggested[was] || '').trim()) {
    labEdit.instructions.synthesis = labData.suggested[to];
  }
  labEdit.synthesis_from = to;
  renderLabEditor();
}

function useSuggestedSynthesis() {
  labEdit.instructions.synthesis = labData.suggested[labEdit.synthesis_from || 'this_document'];
  renderLabEditor();
}

function fieldRow(f, i) {
  const set = (k, v) => `labEdit.fields[${i}]['${k}'] = ${v}; labEdited()`;
  return `
    <div class="lab-field">
      <input class="src-input" value="${esc(f.name)}" placeholder="name" aria-label="Name" oninput="${set('name', 'this.value')}">
      <input class="src-input" value="${esc(f.label)}" placeholder="Label" aria-label="Label" oninput="${set('label', 'this.value')}">
      <select class="src-input" aria-label="Kind" onchange="${set('kind', 'this.value')}; renderLabEditor()">
        ${FIELD_KINDS.map(k => `<option value="${k}"${k === f.kind ? ' selected' : ''}>${esc(KIND_NAMES[k])}</option>`).join('')}
      </select>
      <label class="check"><input type="checkbox"${f.required ? ' checked' : ''} onchange="${set('required', 'this.checked')}"> always</label>
      <button class="src-btn icon danger" aria-label="Remove the field" title="Remove" onclick="labEdit.fields.splice(${i}, 1); renderLabEditor()">×</button>
      <input class="src-input lab-field-about" value="${esc(f.description)}" placeholder="What to put in it: the model reads this" aria-label="Description" oninput="${set('description', 'this.value')}">
      ${f.kind === 'choice' ? `<input class="src-input lab-field-about" value="${esc((f.choices || []).join(', '))}" placeholder="The choices, separated by commas"
         aria-label="Choices" oninput="${set('choices', "this.value.split(',').map(s => s.trim()).filter(Boolean)")}">` : ''}
    </div>`;
}

function addLabField() {
  labEdit.fields.push({ name: '', label: '', kind: 'text', description: '', required: false });
  renderLabEditor();
}

function labEdited() {
  const dirty = labDirty();
  const state = document.getElementById('lab-edit-state');
  if (state) state.textContent = dirty ? 'Unsaved changes' : '';
  const save = document.getElementById('lab-save');
  if (save) setOff(save, dirty ? null : 'nothing changed');
  // a trial, or a start, uses the saved draft: save first
  ['lab-start', 'lab-run', 'lab-to-library'].forEach(id => {
    const b = document.getElementById(id);
    if (b) setOff(b, dirty ? 'save the draft first' : null);
  });
  if (!dirty) renderLabDocs();
  renderTrialResults();
}

async function saveDraft() {
  // a choice's choices go with it; other kinds have none
  const mode = { ...labEdit };
  mode.fields = labEdit.fields.map(f => {
    const { choices, ...rest } = f;
    return f.kind === 'choice' ? { ...rest, choices: choices || [] } : rest;
  });
  try {
    labData.draft = await postJSON(withWs('/api/lab/draft'), { mode });
    labEdit = JSON.parse(JSON.stringify(labData.draft));
    toast('Draft saved', 'ok');
    renderLab();
  } catch (e) { toast(e.message || "Couldn't save the draft", 'error'); }
}

// A library mode into the lab, in place of the draft (asked, if there is one).
async function tryInLab(id) {
  const m = modeData.library.find(m => m.id === id);
  if (labData && labData.draft) {
    const ok = await openModal({
      title: `Try ${m.name} instead?`,
      body: `It takes the place of the draft "${labData.draft.name}" in the lab. Trials already run stay.`,
      confirmLabel: `Try ${m.name}`,
    });
    if (!ok) return;
  }
  try {
    await postJSON(withWs('/api/lab/draft'), { from: id });
    labEdit = null;
    await loadLab();
    document.getElementById('mode-lab').scrollIntoView({ behavior: 'smooth', block: 'start' });
  } catch (e) { toast(e.message || 'Failed', 'error'); }
}

// --- trying it ---

function renderLabDocs() {
  const box = document.getElementById('lab-docs');
  if (!box || !labData) return;
  const q = (document.getElementById('lab-doc-filter')?.value || '').trim().toLowerCase();
  // test files first: the ones dropped here for trying
  const docs = labData.docs.filter(d => !q || d.name.toLowerCase().includes(q)).sort((a, b) => b.lab - a.lab);
  box.innerHTML = labData.docs.length ? (docs.map(d => `
    <label class="row pick-row">
      <input type="checkbox" ${labPicked.has(d.id) ? 'checked' : ''} onchange="pickLabDoc(${d.id}, this.checked)">
      <div class="row-main">
        <div class="row-title" title="${esc(d.name)}">${esc(d.name.replace(/\.[^.]+$/, ''))}${d.lab ? ` <span class="badge info">${icon('file')}test file</span>` : ''}</div>
        <div class="row-sub">${d.chunks} part${d.chunks === 1 ? '' : 's'}</div>
      </div>
      ${d.lab ? `<button class="src-btn icon" title="Remove the test file" aria-label="Remove the test file" onclick="event.preventDefault(); removeLabFile(${d.id})">×</button>` : ''}
    </label>`).join('') || '<div class="row-empty">Nothing matches.</div>')
    : `<div class="row-empty">${labData.instance_paused
        ? "No document of this workspace's has been read yet (the pipeline is paused). Drop test files above to try now."
        : "No document of this workspace's has its text in yet. Drop test files above to try now."}</div>`;
  const n = labPicked.size, max = labData.max_docs;
  const run = document.getElementById('lab-run');
  const why = labDirty() ? 'save the draft first' : !n ? 'choose a document or two' : n > max ? `at most ${max} documents` : null;
  setOff(run, why);
  // a paused workspace's trials wait like the rest of its work
  document.getElementById('lab-try-hint').textContent = why
    || `${n} document${n === 1 ? '' : 's'} chosen${labData.instance_paused ? ' · the pipeline is paused: a trial waits until the owner resumes it' : labData.paused ? ' · the workspace is paused: a trial waits until it resumes' : ''}`;
}

// Every document shown (the filter's), up to what a trial may take.
function pickAllLabDocs(on) {
  const q = (document.getElementById('lab-doc-filter')?.value || '').trim().toLowerCase();
  const shown = labData.docs.filter(d => !q || d.name.toLowerCase().includes(q));
  if (!on) shown.forEach(d => labPicked.delete(d.id));
  else for (const d of shown) { if (labPicked.size >= labData.max_docs) break; labPicked.add(d.id); }
  if (on && shown.some(d => !labPicked.has(d.id))) toast(`A trial takes at most ${labData.max_docs} documents: the first ${labData.max_docs} are chosen`, 'ok');
  renderLabDocs();
}

// Test files: sent one by one, then the lab shows them.
async function addLabFiles(files) {
  for (const f of files) {
    try {
      const res = await fetch(withWs('/api/lab/files') + '&file=' + encodeURIComponent(f.name), { method: 'PUT', body: f });
      const data = await res.json().catch(() => ({}));
      if (!res.ok) throw new Error(data.error || 'failed');
      labPicked.add(data.id);
      toast(`${f.name}: ready to try`, 'ok');
    } catch (e) { toast(`${f.name}: ${e.message}`, 'error'); }
  }
  await loadLab();
}

async function removeLabFile(id) {
  try {
    await postJSON(withWs('/api/lab/files/delete'), { id });
    labPicked.delete(id);
    await loadLab();
  } catch (e) { toast(e.message || "Couldn't remove it", 'error'); }
}

function wireLabDrop() {
  const dz = document.getElementById('lab-drop'), input = document.getElementById('lab-file-input');
  if (!dz || dz.dataset.wired) return;
  dz.dataset.wired = '1';
  dz.onclick = () => input.click();
  dz.onkeydown = e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); input.click(); } };
  input.onchange = () => { addLabFiles([...input.files]); input.value = ''; };
  dz.ondragover = e => { e.preventDefault(); dz.classList.add('over'); };
  dz.ondragleave = () => dz.classList.remove('over');
  dz.ondrop = e => { e.preventDefault(); dz.classList.remove('over'); addLabFiles([...e.dataTransfer.files]); };
}

function pickLabDoc(id, on) {
  if (on) labPicked.add(id); else labPicked.delete(id);
  renderLabDocs();
}

async function runTrial() {
  try {
    const { id } = await postJSON(withWs('/api/lab/trial'), {
      docs: [...labPicked], chunks: Number(document.getElementById('lab-chunks').value),
    });
    toast(`Trial ${id} running: its points, posts and syntheses show below as they come`, 'ok');
    labSettled = null;
    await loadTrial(id);
    await loadLab();
  } catch (e) { toast(e.message || "Couldn't run the trial", 'error'); }
}

async function loadTrial(id) {
  clearTimeout(labPoll);
  try {
    const res = await fetch(withWs('/api/lab/trial') + '&id=' + id);
    const data = await res.json();
    if (!res.ok) throw new Error(data.error || 'Failed');
    labTrial = data;
  } catch (e) { toast(e.message || "Couldn't load the trial", 'error'); return; }
  // while it runs, look again in a moment (only while the lab is in view); once
  // more after it finishes, as its syntheses are queued just after its last part
  let again = labTrial.pending > 0;
  if (!again && labTrial.points_list.length && !(labTrial.syntheses_list || []).length && labSettled !== id) {
    labSettled = id;
    again = true;
  }
  if (again) labPoll = setTimeout(() => {
    if (currentView === 'mode' && labTrial && labTrial.id === id) loadTrial(id).then(loadLab);
  }, labTrial.pending ? 3000 : 2500);
}

function renderTrialResults() {
  const box = document.getElementById('lab-results');
  if (!box || !labTrial) return;
  const t = labTrial;
  const posts = t.points_list.filter(p => p.post), syns = t.syntheses_list || [];
  const docName = d => esc(d.replace(/\.[^.]+$/, ''));
  const fieldBits = p => {
    const typed = p.fields.filter(f => f.kind !== 'text'), prose = p.fields.filter(f => f.kind === 'text');
    return `${typed.length ? `<dl class="point-fields">${typed.map(f =>
              `<div class="point-field"><dt>${esc(f.label)}</dt><dd>${esc(f.value)}</dd></div>`).join('')}</dl>` : ''}
            ${prose.map(f => `<div class="lab-prose"><b>${esc(f.label)}:</b> ${esc(f.value)}</div>`).join('')}`;
  };
  const diagram = x => x.diagram ? `<div class="dweet-diagram"><div class="mermaid">${esc(x.diagram)}</div></div>` : '';
  const why = labDirty() ? 'save the draft first' : t.pending ? 'wait until the trial has finished' : null;
  const again = (stage, label) => `<button class="src-btn" ${why ? `disabled title="${esc(why)}"` : ''} onclick="rerunStage('${stage}')">${icon('again')}${label}</button>`;
  const stages = [['points', 'Points', t.points_list.length], ['posts', 'Posts', posts.length], ['syntheses', 'Syntheses', syns.length]];

  const byDoc = {};
  t.points_list.forEach(p => (byDoc[p.doc] = byDoc[p.doc] || []).push(p));
  const body = {
    points: () => Object.keys(byDoc).length ? Object.entries(byDoc).map(([doc, points]) => `
      <div class="lab-doc-name">${docName(doc)}</div>
      <div class="lab-points">${points.map(p => `
        <div class="card lab-point">
          <div class="lab-fact">${esc(p.fact)}</div>
          ${fieldBits(p)}
          ${pointCite(p)}
          ${p.tags.length ? `<div class="lab-tags">${p.tags.map(x => '#' + esc(x)).join(' ')}</div>` : ''}
        </div>`).join('')}</div>`).join('')
      : `<div class="row-empty">${t.pending ? 'Reading… points show here as they are found.' : 'This trial found no points.'}</div>`,

    posts: () => `
      <div class="lab-stage-actions">
        <span class="edit-state">One post for each point, by the draft's post instructions. Change them, save, and write the posts again to compare on the same points.</span>
        ${again('posts', 'Write the posts again')}
      </div>
      <div class="lab-stage-list">${posts.map(p => `
        <div class="card lab-point">
          <div class="lab-claim"><b>Point</b> · ${docName(p.doc)} · ${esc(p.fact)}</div>
          <div class="dweet-content">${buildContentHtml(p.post.content)}</div>
          ${diagram(p.post)}
        </div>`).join('') || `<div class="row-empty">${t.pending ? 'Posts show here as they are written…' : 'No posts.'}</div>`}
      </div>`,

    syntheses: () => {
      const here = t.from !== 'other_documents';
      const none = t.pending ? 'Syntheses are written once all the points are in…'
        : here ? 'None: a synthesis needs a point with others in its own document.'
        : Object.keys(byDoc).length < 2 ? 'None: syntheses from other documents need points from at least two documents. Try the trial on more.'
        : 'None could be written from these points.';
      return `
      <div class="lab-stage-actions">
        <span class="edit-state">${esc(FROM_LINES[t.from || 'this_document'])} ${syns.length ? `${syns.length} written, each from a different point.` : ''}</span>
        ${again('syntheses', 'Write the syntheses again')}
      </div>
      <div class="lab-stage-list">${syns.map(x => `
        <div class="card lab-point">
          <div class="dweet-content">${buildContentHtml(x.content)}</div>
          ${diagram(x)}
          <details class="lab-written" open><summary>Written from ${x.sources.length} points${new Set(x.sources.map(s => s.doc)).size > 1 ? ` in ${new Set(x.sources.map(s => s.doc)).size} documents` : ''}</summary>
            <ul class="lab-sources">${x.sources.map(s => `
              <li><span class="src-doc">${docName(s.doc)} · part ${s.chunk + 1}</span>${s.id === x.seed ? '<span class="seed">where it started</span>' : ''} — ${esc(s.fact)}</li>`).join('')}
            </ul>
          </details>
        </div>`).join('') || `<div class="row-empty">${none}</div>`}
      </div>`;
    },
  };

  box.innerHTML = `
    <div class="lab-results-head">
      <div class="stats-heading">Trial ${t.id} · ${esc(t.mode || '')}</div>
      <span class="edit-state">${t.pending ? `running: ${t.pending} task${t.pending === 1 ? '' : 's'} to go` : 'finished'}${t.failed ? ` · ${t.failed} failed` : ''}</span>
    </div>
    <div class="mode-tabs" role="tablist">${stages.map(([k, l, n]) =>
      `<button role="tab" class="${k === labStage ? 'active' : ''}" aria-selected="${k === labStage}" onclick="labStage='${k}'; renderTrialResults()">${l} · ${n}</button>`).join('')}</div>
    ${body[labStage]()}`;
  // maths and diagrams, card by card: applyRendering handles the first post it finds in what it is given
  if (typeof applyRendering === 'function') box.querySelectorAll('.lab-point').forEach(applyRendering);
}

// A trial's posts or syntheses written again, by the draft as saved: the points stay.
async function rerunStage(stage) {
  try {
    await postJSON(withWs('/api/lab/trial/rerun'), { id: labTrial.id, stage });
    toast(`Writing the ${stage} again`, 'ok');
    labSettled = null;
    await loadTrial(labTrial.id);
    await loadLab();
  } catch (e) { toast(e.message || "Couldn't write them again", 'error'); }
}

async function startFromDraft() {
  const d = labData.draft;
  const ok = await openModal({
    title: `Start ${wsName(workspace)} with the draft "${d.name}"?`,
    body: `Its documents are read as the draft says, and the feed fills from them. Once started, the mode can't be changed; the lab and its trials are cleared.`,
    confirmLabel: 'Start with the draft',
  });
  if (!ok) return;
  try {
    const { queued } = await postJSON('/api/workspaces/start', { id: workspace, draft: true });
    toast(queued ? `Started: reading ${queued} document${queued === 1 ? '' : 's'}` : 'Started', 'ok');
    labData = labTrial = labEdit = null;
    labPicked.clear();
    loadMode();
  } catch (e) { toast(e.message || 'Failed to start', 'error'); }
}

// Unsaved edits to the draft: leaving the page asks first.
window.addEventListener('beforeunload', e => { if (labData && labDirty()) e.preventDefault(); });
