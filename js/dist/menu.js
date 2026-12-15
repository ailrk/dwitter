// Menus: a button and the menu under it (.menu-wrap > [aria-haspopup] +
// .menu-pop).  One open at a time; closed by a click elsewhere, Escape, or
// choosing.  And the account menu every signed-in page ends its header
// with: an avatar, behind it one's name and role and where to go.

// Icons, for every page: line drawings on a 24 grid, in the text's colour
// (.ic in theme.css).
const ICONS = {
  feed:      '<path d="M5 11a8 8 0 0 1 8 8"/><path d="M5 5a14 14 0 0 1 14 14"/><circle cx="6" cy="18" r="1.2"/>',
  workspaces:'<path d="m12 3 9 4.5-9 4.5-9-4.5z"/><path d="m3 12 9 4.5 9-4.5"/><path d="m3 16.5 9 4.5 9-4.5"/>',
  users:     '<circle cx="9" cy="8" r="3.5"/><path d="M2.5 20a6.5 6.5 0 0 1 13 0"/><path d="M16 4.6a3.5 3.5 0 0 1 0 6.8"/><path d="M18.5 14a6.5 6.5 0 0 1 3 6"/>',
  admin:     '<path d="M12 3 4.5 6v5.5c0 4.6 3.2 8.4 7.5 9.5 4.3-1.1 7.5-4.9 7.5-9.5V6z"/><path d="m9 12 2 2 4-4"/>',
  pipeline:  '<path d="M3 12h4l3-7 4 14 3-7h4"/>',
  sources:   '<path d="M3 13h5l1.5 3h5l1.5-3h5"/><path d="M5.5 5h13L21 13v5a1 1 0 0 1-1 1H4a1 1 0 0 1-1-1v-5z"/>',
  mode:      '<path d="M4 7h9M17 7h3M4 17h3M11 17h9"/><circle cx="15" cy="7" r="2"/><circle cx="9" cy="17" r="2"/>',
  stats:     '<path d="M5 20v-6M12 20V5M19 20v-10"/>',
  audit:     '<rect x="5" y="4" width="14" height="17" rx="2"/><path d="M9 3v2h6V3M9 11h6M9 15h6"/>',
  settings:  '<circle cx="12" cy="12" r="3"/><path d="M12 2.5v3M12 18.5v3M4.6 4.6l2.1 2.1M17.3 17.3l2.1 2.1M2.5 12h3M18.5 12h3M4.6 19.4l2.1-2.1M17.3 6.7l2.1-2.1"/>',
  pause:     '<path d="M9 5v14M15 5v14"/>',
  play:      '<path fill="currentColor" stroke="none" d="M7 4.8v14.4a.8.8 0 0 0 1.2.7l11.5-7.2a.8.8 0 0 0 0-1.4L8.2 4.1a.8.8 0 0 0-1.2.7z"/>',
  plus:      '<path d="M12 5v14M5 12h14"/>',
  download:  '<path d="M12 4v11M7 10l5 5 5-5M5 20h14"/>',
  upload:    '<path d="M12 15V4M7 9l5-5 5 5M5 20h14"/>',
  cloud:     '<path d="M7 18a4.5 4.5 0 0 1-.7-8.9A6 6 0 0 1 17.8 9 4.5 4.5 0 0 1 17 18"/><path d="M12 12v8M9 15l3-3 3 3"/>',
  link:      '<path d="M10 14a4 4 0 0 0 5.7 0l3-3a4 4 0 0 0-5.7-5.7l-1 1"/><path d="M14 10a4 4 0 0 0-5.7 0l-3 3a4 4 0 0 0 5.7 5.7l1-1"/>',
  key:       '<circle cx="8" cy="15" r="4"/><path d="m10.8 12.2 9.2-9.2M16 7l3 3"/>',
  again:     '<path d="M20 12a8 8 0 1 1-2.3-5.7"/><path d="M20 4v5h-5"/>',
  chevron:   '<path d="m9 6 6 6-6 6"/>',
  flask:     '<path d="M9 3h6M10 3v6.5L4.6 18.2A1.9 1.9 0 0 0 6.2 21h11.6a1.9 1.9 0 0 0 1.6-2.8L14 9.5V3"/><path d="M7.5 15h9"/>',
  file:      '<path d="M14 3H7a2 2 0 0 0-2 2v14a2 2 0 0 0 2 2h10a2 2 0 0 0 2-2V8z"/><path d="M14 3v5h5"/>',
  shuffle:   '<path d="M3 7h3c4.5 0 6.5 10 11 10h4M3 17h3c1.6 0 2.8-1.3 3.9-3M14.1 10c1.1-1.7 2.3-3 3.9-3h3M18 4l3 3-3 3M18 14l3 3-3 3"/>',
  next:      '<path d="M5 12h14M13 6l6 6-6 6"/>',
  rewind:    '<path d="M11 7 5 12l6 5zM19 7l-6 5 6 5z"/>',
  signout:   '<path d="M14 4h4a2 2 0 0 1 2 2v12a2 2 0 0 1-2 2h-4"/><path d="M9 16l-4-4 4-4M5 12h11"/>',
};
const icon = (name, cls = '') => `<svg class="ic${cls ? ' ' + cls : ''}" viewBox="0 0 24 24" aria-hidden="true">${ICONS[name]}</svg>`;

function setMenu(wrap, open) {
  wrap.querySelector('.menu-pop').hidden = !open;
  wrap.querySelector('[aria-haspopup]').setAttribute('aria-expanded', String(open));
}

function closeMenus(except) {
  document.querySelectorAll('.menu-wrap').forEach(w => { if (w !== except) setMenu(w, false); });
}

function toggleMenu(btn) {
  const wrap = btn.closest('.menu-wrap');
  closeMenus(wrap);
  setMenu(wrap, wrap.querySelector('.menu-pop').hidden);
}

document.addEventListener('click', e => {
  // a choice in a menu closes it; a click elsewhere closes them all
  if (!e.target.closest('.menu-wrap') || e.target.closest('.menu-item')) closeMenus();
});

document.addEventListener('keydown', e => {
  if (e.key !== 'Escape') return;
  const open = [...document.querySelectorAll('.menu-wrap')].find(w => !w.querySelector('.menu-pop').hidden);
  if (!open) return;
  setMenu(open, false);
  open.querySelector('[aria-haspopup]').focus();
});

async function signOut() {
  await fetch('/api/logout', { method: 'POST' }).catch(() => {});
  location.href = '/';
}

// Into [el]: [me]'s account menu (from /api/me), or, signed out, a way in.
// At its top, who one is and what one may do: it opens one's profile (and
// password).  Then where to go, and signing out.  [here]: the page it is on
// ('feed', 'admin', 'profile'), not linked again; [feed]: where its feed link
// goes (null: no feed link).
const PERMISSION_NAMES = { manage_users: 'Manage users', create_workspaces: 'Create workspaces' };

function renderAccountMenu(el, me, { here, feed = '/' } = {}) {
  const make = (tag, props = {}, ...kids) => {
    const node = Object.assign(document.createElement(tag), props);
    node.append(...kids);
    return node;
  };
  const withIcon = (name, node) => { node.insertAdjacentHTML('afterbegin', icon(name)); return node; };
  el.replaceChildren();
  if (!me) {
    el.append(make('a', { className: 'sign-in-btn', href: '/login', textContent: 'Sign in' }));
    return;
  }
  const name = me.name || 'owner';
  const initial = name.trim().charAt(0) || '?';
  const role = me.role === 'owner' ? (me.fixed_password ? 'Owner · built-in' : 'Owner')
    : (me.permissions || []).map(p => PERMISSION_NAMES[p] || p).join(' · ') || 'User';
  const item = (iconName, text, props) => {
    const n = make(props.href ? 'a' : 'button', { className: 'menu-item with-ic', ...props }, make('span', { textContent: text }));
    n.setAttribute('role', 'menuitem');
    return withIcon(iconName, n);
  };
  // who one is: on any page but the profile, the way to it
  const linked = here !== 'profile';
  const who = make(linked ? 'a' : 'div', { className: 'account-who' + (linked ? ' opens' : '') },
    make('span', { className: 'account-face big', textContent: initial }),
    make('span', { className: 'account-id' },
      make('span', { className: 'account-name', textContent: name }),
      make('span', { className: 'account-role', textContent: role })));
  if (linked) {
    who.href = '/profile';
    who.title = 'Your profile and password';
    who.setAttribute('role', 'menuitem');
    who.insertAdjacentHTML('beforeend', icon('chevron', 'account-go'));
  }
  const items = [
    here !== 'feed' && feed ? item('feed', 'Feed', { href: feed }) : null,
    here !== 'admin' && me.admin_panel ? item('admin', 'Admin panel', { href: '/admin' }) : null,
  ].filter(Boolean);
  const out = item('signout', 'Sign out', { onclick: signOut });
  out.classList.add('danger');

  const pop = make('div', { className: 'menu-pop account-pop', id: 'account-pop', hidden: true },
    who, ...items, make('div', { className: 'menu-sep' }), out);
  pop.setAttribute('role', 'menu');
  const btn = make('button', { className: 'account-btn', title: `${name}: your account`, onclick: () => toggleMenu(btn) },
    make('span', { className: 'account-face', textContent: initial }));
  btn.setAttribute('aria-haspopup', 'menu');
  btn.setAttribute('aria-expanded', 'false');
  btn.setAttribute('aria-controls', 'account-pop');
  btn.setAttribute('aria-label', 'Your account');
  el.append(make('div', { className: 'menu-wrap' }, btn, pop));
}
