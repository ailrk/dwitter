// Menus: a button and the menu under it (.menu-wrap > [aria-haspopup] +
// .menu-pop).  One open at a time; closed by a click elsewhere, Escape, or
// choosing.  And the account menu every signed-in page ends its header
// with: an avatar, behind it one's name and role and where to go.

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
// [here]: the page it is on ('feed', 'admin', 'profile'), not linked again;
// [feed]: where its feed link goes (null: no feed link).
function renderAccountMenu(el, me, { here, feed = '/' } = {}) {
  const make = (tag, props = {}, ...kids) => {
    const node = Object.assign(document.createElement(tag), props);
    node.append(...kids);
    return node;
  };
  el.replaceChildren();
  if (!me) {
    el.append(make('a', { className: 'sign-in-btn', href: '/login', textContent: 'Sign in' }));
    return;
  }
  const name = me.name || 'owner';
  const role = me.fixed_password ? 'Owner · built-in' : me.role.charAt(0).toUpperCase() + me.role.slice(1).replace('_', ' ');
  const item = (text, props) => {
    const n = make(props.href ? 'a' : 'button', { className: 'menu-item', textContent: text, ...props });
    n.setAttribute('role', 'menuitem');
    return n;
  };
  const items = [
    here !== 'feed' && feed ? item('Feed', { href: feed }) : null,
    here !== 'admin' && me.admin_panel ? item('Admin panel', { href: '/admin' }) : null,
    here !== 'profile' ? item('Profile and password', { href: '/profile' }) : null,
  ].filter(Boolean);
  const out = item('Sign out', { onclick: signOut });
  out.classList.add('danger');

  const pop = make('div', { className: 'menu-pop', id: 'account-pop', hidden: true },
    make('div', { className: 'account-who' },
      make('div', { className: 'account-name', textContent: name }),
      make('div', { className: 'account-role', textContent: role })),
    ...items,
    ...(items.length ? [make('div', { className: 'menu-sep' })] : []),
    out);
  pop.setAttribute('role', 'menu');
  const btn = make('button', { className: 'account-btn', title: `${name}: your account`, onclick: () => toggleMenu(btn) },
    make('span', { className: 'account-face', textContent: name.trim().charAt(0) || '?' }));
  btn.setAttribute('aria-haspopup', 'menu');
  btn.setAttribute('aria-expanded', 'false');
  btn.setAttribute('aria-controls', 'account-pop');
  btn.setAttribute('aria-label', 'Your account');
  el.append(make('div', { className: 'menu-wrap' }, btn, pop));
}
