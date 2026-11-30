/*
 * LPdoc UI basic elements
 *
 * (c) 2018-2026 The Ciao Development Team
 * 
 * This is a JavaScript support library for the LPdoc HTML backend and
 * Ciao playgrounds.
 *
 * NOTE: Keep this library as simple as possible so that documents
 * load quickly.
 */

/* =========================================================================== */
/* Dynamic imports */

function importScript(src, is_async = false) {
  let el = document.createElement('script');
  el.src = src;
  el.async = is_async;
  document.head.appendChild(el);
}
/* (as a promise) */
function tryImportScript(src, is_async = false) {
  return new Promise((resolve, reject) => {
    let el = document.createElement('script');
    el.onload = () => resolve(el);
    el.onerror = () => reject(new Error(`could not load ${src}`));
    el.async = is_async;
    el.src = src; // (make sure onload is set before, it may be cached)
    document.head.append(el);
  });
}

function importCSS(src) {
  let el = document.createElement('link');
  el.rel = 'stylesheet';
  el.type = "text/css";
  el.href = src;
  document.head.appendChild(el);
}

/* =========================================================================== */
/* DOM helper */

/* element from str */
function elem_from_str(str) {
  const el = document.createElement("div");
  el.innerHTML = str;
  return el.firstElementChild;
}
/* element with class */
function elem_cn(kind, cn) {
  const el = document.createElement(kind);
  el.className = cn;
  return el;
}

/* create a button */
function btn(style, title, text, onclick) {
  const e = elem_cn('button', style);
  e.title = title;
  e.innerHTML = text;
  e.onclick = onclick;
  return e;
}

/* =========================================================================== */
/* UI - Dropdown menus */

// TODO: avoid globals?
var clicked_dropdown = false;
var active_dropdown = null;

/* close dropdown menu */
window.addEventListener('click', e => {
  if (active_dropdown === null) return;
  if (clicked_dropdown === true) { // skip first click
    clicked_dropdown = false;
    return;
  }
  if (active_dropdown.classList.contains('show')) {
    active_dropdown.classList.remove('show');
    active_dropdown = null;
  }
});

class DropdownButton {
  constructor(menu, title, btn_text_el, items, onchange) {
    var c = elem_cn('div', 'dropdown');
    var dropdown = elem_cn('div', 'dropdown-content');
    var b = elem_cn('button', 'dropdown-btn');
    this.btn_el = b;
    b.title = title;
    b.onclick = e => { 
      if (active_dropdown !== null) { // close other
        active_dropdown.classList.toggle("show");
      }
      if (active_dropdown !== dropdown) { // open new
        this.#fold_all();
        dropdown.classList.toggle("show");
        active_dropdown = dropdown;
      } else { // keep closed
        active_dropdown = null;
      }
      clicked_dropdown = true;
    };
    b.appendChild(btn_text_el);
    c.appendChild(b);
    // Add items and create links. An item with `sub` items is a submenu,
    // unfolded in place when clicked (a box beside it would be clipped).
    this.values = [];
    for (const i of items) {
      let item = { k:i.k, n:i.n, kb:i.kb }; // (kb: its keys, for relabel)
      var li = document.createElement('a');
      li.innerHTML = item.n;
      item.el = li;
      this.values.push(item);
      dropdown.appendChild(item.el);
      if (i.sub === undefined) {
        li.onclick = () => {
          onchange(item.k);
        };
      } else {
        li.classList.add('dropdown-parent');
        item.sub = i.sub.map((si) => {
          const s = { k:si.k, n:si.n, kb:si.kb, el:document.createElement('a') };
          s.el.innerHTML = s.n;
          s.el.classList.add('dropdown-subitem');
          s.el.onclick = () => { onchange(s.k); };
          this.values.push(s);
          dropdown.appendChild(s.el);
          return s;
        });
        li.onclick = () => {
          clicked_dropdown = true; // (the menu stays open)
          const open = !li.classList.contains('dropdown-unfolded');
          this.#fold(item, open);
        };
      }
    }
    c.appendChild(dropdown);
    menu.appendChild(c);
  }

  /* Unfold (or fold) the submenu `item` */
  #fold(item, open) {
    item.el.classList.toggle('dropdown-unfolded', open);
    for (const s of item.sub) s.el.classList.toggle('dropdown-subshow', open);
  }
  #fold_all() {
    for (const item of this.values) if (item.sub !== undefined) this.#fold(item, false);
  }

  get_item(value) {
    for (const item of this.values) {
      if (item.k === value) {
        return item;
      }
    }
    return null;
  }

  highlight(value) {
    for (const item of this.values) {
      item.el.style.fontWeight = 'normal';
    }
    this.get_item(value).el.style.fontWeight = 'bold';
  }

  update_marks(filter) {
    for (const item of this.values) {
      const mark = filter(item.k) ? "&#10004;" : "&nbsp;";
      item.el.innerHTML = "<span class='dropdown-mark'>" + mark + "</span> " + item.n;
    }
  }

  /** Show each item as `show` gives it (e.g., with its keys) */
  relabel(show) {
    for (const item of this.values) {
      item.el.innerHTML = show(item);
    }
  }
}

/* =========================================================================== */
/* SVGs (Note: clone with .cloneNode(true) if needed) */

const theme_svg = elem_from_str(`<svg class="header-icon-img" viewBox="0 0 32 32" xmlns="http://www.w3.org/2000/svg">
<rect height="3" width="2" x="15" y="2" fill="currentColor"/>
<rect height="2" width="3" x="27" y="15" fill="currentColor"/>
<rect height="3" width="2" x="15" y="27" fill="currentColor"/>
<rect height="2" width="3" x="2" y="15" fill="currentColor"/>
<rect height="3" transform="translate(-3 7.23) rotate(-45)" width="2" x="6.22" y="5.73" fill="currentColor"/>
<rect height="2" transform="translate(2.14 19.63) rotate(-45)" width="3" x="23.27" y="6.23" fill="currentColor"/>
<rect height="3" transform="translate(-10.26 24.77) rotate(-45)" width="2" x="23.77" y="23.27" fill="currentColor"/>
<polygon points="5.47 25.13 7.59 23 9 24.42 6.88 26.54 5.47 25.13" fill="currentColor"/>
<path d="M16,8a8,8,0,1,0,8,8A8,8,0,0,0,16,8Zm0,14a6,6,0,0,1,0-12Z" fill="currentColor"/>
</svg>`);
const slide_svg = elem_from_str(`<svg class="header-icon-img" xmlns="http://www.w3.org/2000/svg" x="0px" y="0px" width="50" height="50" viewBox="0 0 48 48">
<path d="M 11.5 6 C 8.4802259 6 6 8.4802259 6 11.5 L 6 36.5 C 6 39.519774 8.4802259 42 11.5 42 L 36.5 42 C 39.519774 42 42 39.519774 42 36.5 L 42 11.5 C 42 8.4802259 39.519774 6 36.5 6 L 11.5 6 z M 11.5 9 L 36.5 9 C 37.898226 9 39 10.101774 39 11.5 L 39 13 L 9 13 L 9 11.5 C 9 10.101774 10.101774 9 11.5 9 z M 9 16 L 39 16 L 39 32 L 9 32 L 9 16 z M 9 35 L 39 35 L 39 36.5 C 39 37.898226 37.898226 39 36.5 39 L 11.5 39 C 10.101774 39 9 37.898226 9 36.5 L 9 35 z" fill="currentColor"></path>
</svg>`);
const search_svg = elem_from_str(`<svg class="header-icon-img" version="1.1" viewBox="0 0 512 512" xml:space="preserve" xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink">
<path d="M344.5,298c15-23.6,23.8-51.6,23.8-81.7c0-84.1-68.1-152.3-152.1-152.3C132.1,64,64,132.2,64,216.3  c0,84.1,68.1,152.3,152.1,152.3c30.5,0,58.9-9,82.7-24.4l6.9-4.8L414.3,448l33.7-34.3L339.5,305.1L344.5,298z M301.4,131.2  c22.7,22.7,35.2,52.9,35.2,85c0,32.1-12.5,62.3-35.2,85c-22.7,22.7-52.9,35.2-85,35.2c-32.1,0-62.3-12.5-85-35.2  c-22.7-22.7-35.2-52.9-35.2-85c0-32.1,12.5-62.3,35.2-85c22.7-22.7,52.9-35.2,85-35.2C248.5,96,278.7,108.5,301.4,131.2z" fill="currentColor"/>
</svg>`);
search_svg.style.marginRight = '0px';

/* =========================================================================== */
/* UI - Themes */

/* CSS UI themes (see lpdoc.css) */
var theme_list = [
  { k:'system', n:'System' },
  { k:'light', n:'Light' },
  { k:'dark', n:'Dark' }
];

/* Hook function to be called when theme needs to be updated */
var update_theme_hook = null;

/* Update theme when on dark/light events */
window.matchMedia('(prefers-color-scheme: dark)').addEventListener('change', e => {
  update_theme_hook();
});
/* Update as soon as DOM is there */
window.addEventListener('DOMContentLoaded', (event) => {
  update_theme_hook(); // TODO: this happens too late and causes flickering with ciao_playground.js
});

/* A theme given in the URL (?theme=light|dark|system) is not saved: it
   holds for this page and, through sessionStorage, the next ones of
   this tab, until one is chosen with the theme button */
var theme_from_url = (function() {
  try {
    const v = new URLSearchParams(window.location.search).get('theme');
    if (!theme_list.some((t) => t.k === v)) return null;
    try { window.sessionStorage.setItem('theme', v); } catch (e) { /* (this page only) */ }
    return v;
  } catch (e) {
    return null;
  }
})();

/* Get theme: that of the URL (see theme_from_url), else the saved one */
function theme_get_value() {
  if (theme_from_url !== null) return theme_from_url;
  try {
    var v = window.sessionStorage.getItem('theme') ?? window.localStorage.getItem('theme');
    if (v === null) return 'system';
    return v;
  } catch (e) {
    return 'system';
  }
}

/* Update theme in local storage. It replaces that of the URL, which is
   removed from the address of the page, so that a reload keeps it */
function theme_set_value(value) {
  if (theme_from_url !== null) {
    theme_from_url = null;
    try {
      const q = window.location.search.substring(1).split('&')
            .filter((f) => !f.startsWith('theme=')).join('&');
      history.replaceState(history.state, '',
                           window.location.pathname + (q === '' ? '' : '?' + q) + window.location.hash);
    } catch (e) { /* (not allowed for a file: URL by some browsers) */ }
  }
  try {
    window.sessionStorage.removeItem('theme');
    if (value === 'system') {
      window.localStorage.removeItem('theme');
    } else {
      window.localStorage.setItem('theme', value);
    }
  } catch (e) {
    return;
  }
}

/* Get actual theme (based on selection and user UI preferences) */
function get_actual_theme() {
  var theme = theme_get_value();
  if (theme === 'system') {
    if (window.matchMedia && window.matchMedia('(prefers-color-scheme: dark)').matches) {
      theme = 'dark';
    } else {
      theme = 'light';
    }
  }
  return theme;
}

function update_css_theme() {
  document.documentElement.setAttribute('data-theme', get_actual_theme());
}

/* (default theme update hook) */
update_theme_hook = () => {
  update_css_theme();
  if (typeof github_stars_el !== 'undefined') {
    update_github_stars_theme();
  }
};

function new_theme_button(base_el) {
  const theme_button =
        new DropdownButton(base_el,
                           "Change theme",
                           theme_svg.cloneNode(true),
                           theme_list,
                           value => {
                             theme_button.highlight(value);
                             theme_set_value(value);
                             update_theme_hook();
                           });
  theme_button.btn_el.style.fontSize = '14px'; // TODO: tweak for alignment
  theme_button.highlight(theme_get_value());
  return theme_button;
}

/* =========================================================================== */
/* UI - Sidebar hidden on wide screens (see setup_sidebar) */

/* Narrow screens, where the sidebar is closed on each page (as in lpdoc.css) */
const sidebar_narrow = window.matchMedia('(max-width: 700px)');

function sidebar_get_hidden() {
  try {
    return window.localStorage.getItem('lpdoc-sidebar') === 'hidden';
  } catch (e) {
    return false;
  }
}

function sidebar_set_hidden(hidden) {
  try {
    if (hidden) {
      window.localStorage.setItem('lpdoc-sidebar', 'hidden');
    } else {
      window.localStorage.removeItem('lpdoc-sidebar');
    }
  } catch (e) {
    return;
  }
}

/* Now, before the page is drawn, so that the sidebar does not flash */
if (sidebar_get_hidden()) {
  document.documentElement.classList.add('lpdoc-sidebar-hidden');
}

/* =========================================================================== */
/* (LPdoc specific) */

// TODO: Generate better HTML, avoid patching
(function() {
  /* --------------------------------------------------------------------------- */
  /* LPdoc - Toogle sidebar, adjust lpdoc-nav, add theme button, patch search button */

  /* Toogle sidebar (for mobile-friendly) */
  /* NOTE: need sidebar and sidebar-toogle-button */
  function setup_nav() {
    var trigger = document.getElementById('sidebar-toggle-button');
    if (trigger === null) {
      return; /* no trigger */
    }
    /* Detect element to be toggled and its class */
    var toggle_el;
    var toggle_class;
    var nav_el;
    /* LPdoc sidebar? */
    toggle_el = document.getElementById('sidebar');
    if (toggle_el !== null) { /* ok */
      toggle_class = 'sidebar-toggled';
      /* find nav */
      var nav_el = document.getElementsByClassName('lpdoc-nav')[0];
      if (nav_el !== undefined) {
        /* ensure that it appears in the main div */
        if (nav_el.parentNode === toggle_el) {
          /* move nav to main */
          var main_el = document.getElementsByClassName('lpdoc-main')[0];
          main_el.prepend(nav_el);
          /* remove leftover <hr> from sidebar */
          if (toggle_el.firstChild.tagName === 'HR') {
            toggle_el.removeChild(toggle_el.firstChild);
          }
        }
        nav_el.classList.add('lpdoc-sidebar');
        nav_el.style.padding="10px 0px 0px 0px"; /* amend padding */

        /* Insert theme selection button */
        let dummy = document.createElement('div');
        let thm_btn_el = new_theme_button(dummy);
        nav_el.prepend(dummy.firstChild);
        /* The toggle button goes first, and is shown at any width */
        nav_el.prepend(trigger);
        setup_pinned_nav(nav_el, toggle_el);
        toggle_sidebar = setup_sidebar(trigger, toggle_el, nav_el);
      }
    } else {
      /* Horiz menu (e.g., website layout)? */
      toggle_el = document.getElementsByClassName('lpdoc-horiz-menu')[0];
      if (toggle_el !== null) { /* ok */
        toggle_class = 'lpdoc-horiz-menu-toggled';
        /* Insert theme selection button */
        let li = document.createElement('li');
        let thm_btn_el = new_theme_button(li);
        toggle_el.prepend(li);
        setup_github_stars(toggle_el);
      } else {
	return; /* Nothing to be toggled */
      }
    }
    trigger.addEventListener('click', function(e) {
      e.preventDefault();
      if (toggle_sidebar !== null) {
        toggle_sidebar();
      } else {
        toggle_el.classList.toggle(toggle_class);
      }
      return false;
    });
    /* Patch search button */
    function patch_search(e) { if (e.innerHTML === "🔍") { e.innerHTML = ""; e.appendChild(search_svg.cloneNode(true)); } }
    for (const e of document.getElementsByClassName('lpdoc-navbutton')) { patch_search(e); }
    for (const e of document.getElementsByClassName('lpdoc-searchmenu')) { patch_search(e); }
  }
  var toggle_sidebar = null;

  /* Hide or show the sidebar. On wide screens the choice is kept (see
     sidebar_get_hidden), and the sidebar slides to the side. On narrow
     ones it is closed on each page, and opens below the navigation
     bar, over the text. Returns the action of the toggle button. */
  function setup_sidebar(trigger, sidebar_el, nav_el) {
    const root = document.documentElement;
    const main_el = document.getElementsByClassName('lpdoc-main')[0];
    function shown() {
      if (sidebar_narrow.matches) {
        return sidebar_el.classList.contains('sidebar-toggled');
      } else {
        return !root.classList.contains('lpdoc-sidebar-hidden');
      }
    }
    function update_button() {
      const s = shown();
      trigger.setAttribute('aria-expanded', s ? 'true' : 'false');
      trigger.title = s ? 'Hide the sidebar' : 'Show the sidebar';
    }
    function close_narrow() {
      sidebar_el.classList.remove('sidebar-toggled');
      update_button();
    }
    trigger.setAttribute('role', 'button');
    trigger.setAttribute('aria-controls', 'sidebar');
    update_button();
    sidebar_narrow.addEventListener('change', close_narrow);
    /* (a link followed from the open sidebar closes it) */
    sidebar_el.addEventListener('click', (e) => {
      if (sidebar_narrow.matches && e.target.closest('a') !== null) close_narrow();
    });
    return () => {
      if (sidebar_narrow.matches) {
        if (sidebar_el.classList.toggle('sidebar-toggled')) {
          const top = nav_el.getBoundingClientRect().bottom -
                      sidebar_el.parentNode.getBoundingClientRect().top;
          sidebar_el.style.setProperty('--lpdoc-sidebar-top', top + 'px');
          localtoc_refit();
        }
      } else {
        root.classList.add('lpdoc-sidebar-anim');
        sidebar_set_hidden(root.classList.toggle('lpdoc-sidebar-hidden'));
        /* (runnable cells take the new width) */
        after_transition(main_el, () => {
          root.classList.remove('lpdoc-sidebar-anim');
          if (window.main_doc) window.main_doc.update_dimensions();
        });
      }
      update_button();
    };
  }

  /* The navigation bar stays at the top of the window, and fades out
     when the page is not near its top, unless it is in use: the pointer
     near the top of the window or over it, one of its buttons with the
     keyboard focus, the sidebar open below it (narrow screens), or the
     page being scrolled up (the way back on phones); it stays a moment
     after that. Not in slide mode, nor in print (see lpdoc-nav-pinned
     in lpdoc.css). */
  function setup_pinned_nav(nav_el, sidebar_el) {
    const near_top = 100; /* (px) of the page where it is always shown */
    const linger = 1500; /* (ms) it stays after it was last in use */
    let used_until = 0;
    let last_y = window.scrollY;
    let timer;
    nav_el.classList.add('lpdoc-nav-pinned');
    function update() {
      const y = window.scrollY;
      const away = y > near_top && performance.now() >= used_until &&
                   !nav_el.matches(':hover') && nav_el.querySelector(':focus-visible') === null &&
                   !sidebar_el.classList.contains('sidebar-toggled');
      nav_el.classList.toggle('lpdoc-nav-away', away);
      nav_el.classList.toggle('lpdoc-nav-stuck', y > 0);
    }
    function used() {
      used_until = performance.now() + linger;
      update();
      clearTimeout(timer);
      timer = setTimeout(update, linger + 50);
    }
    window.addEventListener('scroll', () => {
      const y = window.scrollY;
      if (y < last_y) used();
      else update();
      last_y = y;
    }, { passive: true });
    document.addEventListener('pointermove', (e) => {
      if (e.clientY < nav_el.offsetHeight + 20) used();
    }, { passive: true });
    nav_el.addEventListener('pointerleave', used);
    nav_el.addEventListener('focusin', update);
    nav_el.addEventListener('focusout', used);
    update();
  }

  /* In a document of one page, the arrows of the navigation bar (that
     lpdoc marks with lpdoc-nav-sections) move through the sections of
     the page, those at the top level of its list in the sidebar: to
     the start of the next one, or of the previous one (of the page,
     before the first one). The section being read is the last one that
     starts above the bottom of the bar, or, at the end of the page,
     the last one that can be seen; there is then no next one. */
  function setup_section_arrows() {
    const marked = document.querySelectorAll('.lpdoc-nav .lpdoc-nav-sections');
    if (marked.length !== 2) return;
    const nav_el = marked[0].closest('.lpdoc-nav');
    const sects = [];
    const list_el = document.querySelector('#sidebar ul.lpdoc-itemize-localtoc');
    if (list_el !== null) {
      for (const li of list_el.children) {
        const a = li.tagName === 'LI' ? li.querySelector(':scope > a') : null;
        const el = a === null ? null : link_target(a);
        if (el !== null) sects.push({ el: el, href: a.getAttribute('href'), title: one_line(a.textContent) });
      }
    }
    const h1 = document.querySelector('.lpdoc-cover-h1');
    const start = { el: null, href: '#',
                    title: h1 === null ? 'Top of the page' : one_line(h1.innerText || h1.textContent) };
    function one_line(s) { return s.replace(/\s+/g, ' ').trim(); }
    function offset() { return nav_el.offsetHeight + 4; }
    function arrow(old, what) {
      const on = document.createElement('a');
      on.className = 'lpdoc-navbutton';
      on.innerHTML = old.innerHTML;
      const off = document.createElement('span');
      off.className = 'lpdoc-navbutton-disabled';
      off.innerHTML = old.innerHTML;
      old.replaceWith(off);
      let shown = off;
      let target = null;
      on.addEventListener('click', (e) => {
        if (e.button !== 0 || e.ctrlKey || e.metaKey || e.shiftKey || e.altKey) return;
        e.preventDefault();
        update();
        if (target !== null) go(target);
      });
      return (t) => {
        target = t;
        const el = t === null ? off : on;
        if (t !== null) {
          on.href = t.href;
          on.title = what + ': ' + t.title;
        }
        if (el !== shown) { shown.replaceWith(el); shown = el; }
      };
    }
    const set_prev = arrow(marked[0], 'Previous');
    const set_next = arrow(marked[1], 'Next');
    function at_end() {
      return window.innerHeight + window.scrollY >=
             document.documentElement.scrollHeight - 2;
    }
    function current() {
      const y = at_end() ? window.innerHeight : offset() + 2;
      let c = -1;
      for (let i = 0; i < sects.length; i++) {
        const r = sects[i].el.getBoundingClientRect();
        if (r.width === 0 && r.height === 0) continue; /* (not shown) */
        if (r.top > y) break;
        c = i;
      }
      return c;
    }
    function update() {
      const c = current();
      set_prev(c < 0 ? null : c === 0 ? start : sects[c - 1]);
      set_next(at_end() || c + 1 >= sects.length ? null : sects[c + 1]);
    }
    function go(t) {
      const y = t.el === null ? 0 :
                t.el.getBoundingClientRect().top + window.scrollY - offset();
      history.pushState(null, '', t.el === null ? location.pathname + location.search : t.href);
      window.scrollTo(0, Math.max(0, y));
      update();
    }
    let pending = false;
    function track() {
      if (pending) return;
      pending = true;
      requestAnimationFrame(() => { pending = false; update(); });
    }
    window.addEventListener('scroll', track, { passive: true });
    window.addEventListener('resize', track);
    nav_el.addEventListener('pointerenter', update);
    update();
  }

  /* Call f once the transition that el has just started is over */
  function after_transition(el, f) {
    let done = false;
    const run = () => { if (!done) { done = true; f(); } };
    const ms = parseFloat(getComputedStyle(el).transitionDuration) * 1000;
    if (!(ms > 0)) {
      run();
    } else {
      el.addEventListener('transitionend', run, { once: true });
      setTimeout(run, ms + 100); /* (in case it does not end) */
    }
  }

  /* --------------------------------------------------------------------------- */
  /* LPdoc - Sections of the page in the sidebar ("ON THIS PAGE") */

  /* The entry of the section being read is marked as the page
     scrolls. A list too long for the sidebar shows only the
     subsections of the section being read, and a mark before each
     other entry with subsections opens or closes them. */
  var localtoc_refit = () => {};
  function setup_localtoc() {
    const sidebar_el = document.getElementById('sidebar');
    if (sidebar_el === null) return;
    const list_el = sidebar_el.querySelector('ul.lpdoc-itemize-localtoc');
    if (list_el === null) return;
    /* Entries in document order, with the list of their subsections */
    const entries = [];
    (function scan(ul, parent) {
      let last = null;
      for (const el of ul.children) {
        if (el.tagName === 'LI') {
          const a = el.querySelector(':scope > a');
          last = { li: el, a: a, sub: null, parent: parent, open: null,
                   target: a === null ? null : link_target(a) };
          entries.push(last);
          const sub = el.querySelector(':scope > ul');
          if (sub !== null) { last.sub = sub; scan(sub, last); }
        } else if (el.tagName === 'UL' && last !== null) { /* (after its entry) */
          last.sub = el;
          scan(el, last);
        }
      }
    })(list_el, null);
    let current = null;
    /* (open: null, as the section being read; or as chosen) */
    function is_open(e) {
      if (e.open !== null) return e.open;
      for (let c = current; c !== null; c = c.parent) {
        if (c === e) return true;
      }
      return false;
    }
    for (const e of entries) {
      if (e.sub === null) continue;
      e.li.classList.add('lpdoc-toc-parent');
      const t = document.createElement('span');
      t.className = 'lpdoc-toc-twisty';
      t.setAttribute('role', 'button');
      t.tabIndex = 0;
      const flip = (ev) => { ev.preventDefault(); e.open = !is_open(e); show(); };
      t.addEventListener('click', flip);
      t.addEventListener('keydown', (ev) => {
        if (ev.key === 'Enter' || ev.key === ' ') flip(ev);
      });
      e.li.prepend(t);
      e.twisty = t;
    }
    function show() {
      for (const e of entries) {
        e.li.classList.toggle('lpdoc-toc-current', e === current);
        if (e.sub !== null) {
          const o = is_open(e);
          e.sub.classList.toggle('lpdoc-toc-closed', !o);
          e.twisty.textContent = o ? '▾' : '▸';
          e.twisty.setAttribute('aria-expanded', o ? 'true' : 'false');
          e.twisty.title = o ? 'Hide the subsections' : 'Show the subsections';
        }
      }
    }
    /* The last section whose start is in the upper fifth of the
       window, or above; at the end of the page, the last one that
       can be seen */
    function find_current() {
      const at_end = window.innerHeight + window.scrollY >=
                     document.documentElement.scrollHeight - 2;
      const y = at_end ? window.innerHeight : window.innerHeight / 5;
      let c = null;
      for (const e of entries) {
        if (e.target === null) continue;
        const r = e.target.getBoundingClientRect();
        if (r.width === 0 && r.height === 0) continue; /* (not shown) */
        if (r.top > y) break;
        c = e;
      }
      return c;
    }
    /* Keep the entry in sight in a sidebar that scrolls */
    function reveal(e) {
      if (e === null || e.a === null) return;
      const r = e.a.getBoundingClientRect();
      if (r.height === 0) return;
      const s = sidebar_el.getBoundingClientRect();
      if (r.top < s.top) {
        sidebar_el.scrollTop += r.top - s.top - 20;
      } else if (r.bottom > Math.min(s.bottom, window.innerHeight)) {
        sidebar_el.scrollTop += r.bottom - Math.min(s.bottom, window.innerHeight) + 20;
      }
    }
    /* Collapse the list if, whole, it makes the sidebar taller than
       the window */
    function refit() {
      if (sidebar_el.getClientRects().length === 0) return; /* (closed) */
      list_el.classList.remove('lpdoc-toc-collapsing');
      const too_long = sidebar_el.scrollHeight > window.innerHeight;
      list_el.classList.toggle('lpdoc-toc-collapsing',
                               too_long && entries.some(e => e.sub !== null));
    }
    let pending = false;
    function track() {
      if (pending) return;
      pending = true;
      requestAnimationFrame(() => {
        pending = false;
        const c = find_current();
        if (c !== current) {
          current = c;
          show();
          reveal(c);
        }
      });
    }
    refit();
    current = find_current();
    show();
    reveal(current);
    window.addEventListener('scroll', track, { passive: true });
    window.addEventListener('resize', () => { refit(); track(); });
    localtoc_refit = () => { refit(); show(); reveal(current); };
  }

  /* The element that the link a points to in this page, if any */
  function link_target(a) {
    const href = a.getAttribute('href');
    if (href === null || !href.startsWith('#')) return null;
    const id = href.slice(1);
    let el = document.getElementById(id);
    if (el === null) {
      try { el = document.getElementById(decodeURIComponent(id)); } catch (e) {}
    }
    return el;
  }

  window.addEventListener('DOMContentLoaded', function(){
    setup_nav();
    setup_localtoc();
    setup_section_arrows();
  });
})();

/* =========================================================================== */
/* LPdoc - interactive index search */

(function() {
  /* Index search */
  var timeout=null;
  var results_div=null;
  var text_input=null;

  function do_search(text) {
    var ntext = text.toLowerCase();
    results_div.innerHTML = ""; // clear results (so that query selector works)
    if (ntext == "") return;

    var time0 = new Date();
    var elems = document.querySelectorAll('a[search_kwd]');
    var what;
    var res = [];
    if (ntext == "_") { /* all */
      elems.forEach(function(elem) {
	res.push(elem.parentNode);
      });
      what = "showing all entries";
    } else if (ntext.match(/^[a-z0-9]$/i) !== null) { /* single alphanum character, only prefix */
      elems.forEach(function(elem) {
	var kwd = elem.getAttribute('search_kwd');
	if (kwd.startsWith(ntext)) {
	  res.push(elem.parentNode);
	}
      });
      what = "only prefixes";
    } else { /* first prefix, then substring */
      elems.forEach(function(elem) {
	var kwd = elem.getAttribute('search_kwd');
	if (kwd.startsWith(ntext)) {
	  res.push(elem.parentNode);
	}
      });
      elems.forEach(function(elem) {
	var kwd = elem.getAttribute('search_kwd');
	if (!kwd.startsWith(ntext) && kwd.includes(ntext)) {
	  res.push(elem.parentNode);
	}
      });
      what = "prefixes and substrings";
    }
    var time1 = new Date();
    var time_diff = time1-time0; // in ms

    if (res.length === 0) {
      results_div.innerHTML = "<br><b>No results found</b>";
    } else {
      var rbody = "";
      res.forEach(function(elem) {
	rbody += "<li>" + elem.innerHTML + "</li>";
      });
      results_div.innerHTML =
	"<br>" + 
	"<b>" + res.length + " results (" + time_diff + " ms)</b> " +
	"for " + what + ":" +
	"<ul>"+rbody+"</ul>";
    }
  }

  function setup_search() {
    /* Find search divs */
    text_input = document.getElementById('search-input');
    results_div = document.getElementById("search-results");
    idx_div = document.getElementById("search-index");

    if (text_input == null) return; /* No search div */

    for(var i=0,els=idx_div.querySelectorAll('a'); i<els.length; i++) {
      var elid = els[i].id;
      if (elid != "") {
	els[i].setAttribute('search_kwd',elid.toLowerCase());
      }
    }

    /* Search from hash (if any) */
    var hash=decodeURIComponent(window.location.hash.substring(1));
    text_input.value = hash;
    do_search(hash);

    text_input.select(); /* select input automatically */

    /* Search as we type */
    text_input.onkeydown = function (e) {
      clearTimeout(timeout);
      timeout = setTimeout(function() {
	do_search(text_input.value); }, 100); 
    };
  }

  window.addEventListener('DOMContentLoaded', function(){
    setup_search();
  });
})();

/* =========================================================================== */

/* Official github buttons (See https://buttons.github.io/) */
/* Hack to support light/dark themes: we create two buttons and set visibility based on theme */
function setup_github_stars(base_el) {
  if (typeof github_stars_el !== 'undefined') return; /* already setup */
  importScript('https://buttons.github.io/buttons.js', true);
  function b(m) { // Append an initially hidden gh star to base_el with style 'm' and
    const elb = elem_from_str(`<a class='github-button' style='display: none;' href='https://github.com/ciao-lang/ciao' data-color-scheme='no-preference: ${m}; light: ${m}; dark: ${m};' data-size='large' data-show-count='true' aria-label='Star ciao-lang/ciao on GitHub'>Star</a>`);
    const el = document.createElement('div');
    el.style.padding = '6px 0 0 0';
    el.style.marginLeft = '16px';
    el.style.display = 'none';
    el.appendChild(elb);
    base_el.appendChild(el);
    return el;
  }
  window.github_stars_el = {};
  window.github_stars_el['dark'] = b('dark');
  window.github_stars_el['light'] = b('light');
  update_github_stars_theme();
}

function update_github_stars_theme() {
  const dark = get_actual_theme() === 'dark';
  window.github_stars_el['dark'].style.display = dark ? "inline-block" : "none";
  window.github_stars_el['light'].style.display = (!dark) ? "inline-block" : "none";
}

/* =========================================================================== */
/* Load playground functionality if needed */

var urlPREFIX = null; /* global */
var urlVERS = "?v=7"; /* NOTE: 1.25.0 -> 5, 1.26.0 -> 7; the sites are served with Cache-Control: no-cache (browsers check every file), increase it only to drop copies that browsers cached before */

/* resolve a URL: add urlPREFIX for different roots, and urlVERS
   version suffix to avoid browser caching */
function res_URL(url) {
  return urlPREFIX+url+urlVERS;
}

/* While the code of the playground loads, a faint box at the bottom left
   of the page says that it loads its components, if it takes a while.
   The playground takes the box over as it starts,
   to say what else it loads (see PageStatus in ciao_playground.js). */

/* The style of the box: a copy of page_status_css in ciao_playground.js
   (keep them alike), which brings its own, as this file may be older */
var lpdoc_page_status_css = `
.pg-page-status {
  position: fixed;
  left: 0;
  bottom: 0;
  z-index: 900;
  max-width: 60%;
  display: flex;
  flex-direction: column;
  align-items: flex-start;
  font-size: 12px;
  font-family: var(--lpdoc-font-family, Helvetica,Arial,sans-serif);
  line-height: normal;
}
.pg-page-status-msg {
  padding: 2px 8px;
  color: var(--fgdim, #888);
  background: var(--button-bg, #efefef);
  border: 1px solid var(--button-border, lightgray);
  border-width: 1px 1px 0 0;
  border-top-right-radius: 4px;
  opacity: 0.9;
  animation: pg-page-status-in 0.5s ease-in;
}
@keyframes pg-page-status-in {
  from { opacity: 0; }
}
.pg-page-status-error { /* (until clicked) */
  color: var(--fg, #000);
  background: var(--alert-bg, #fffafa);
  border: 1px solid var(--alert-border, #f9ebed);
  border-left: 3px solid var(--alert-accent, #ff8282);
  margin-bottom: 2px;
  opacity: 1;
  cursor: pointer;
}
`;

var lpdoc_page_status_el = null; /* the box, once made */

/* What a load shown for a while adds: a copy of page_status_slow_note
   in ciao_playground.js (keep them alike) */
var lpdoc_page_status_slow_note = ' (this can take a while on slow connections)';

/* Say `text` in the box (as an error, until clicked, if `is_error`) */
function lpdoc_page_status(text, is_error = false) {
  if (lpdoc_page_status_el === null) {
    if (document.querySelector('.pg-page-status') !== null) return; /* (the playground has its own) */
    const style = elem_cn('style', '');
    style.textContent = lpdoc_page_status_css;
    document.head.appendChild(style);
    lpdoc_page_status_el = elem_cn('div', 'pg-page-status');
    const line = elem_cn('div', 'pg-page-status-msg');
    line.dataset.since = performance.now(); /* (for the playground, which takes the box over) */
    lpdoc_page_status_el.appendChild(line);
    document.body.appendChild(lpdoc_page_status_el);
  }
  const line = lpdoc_page_status_el.firstChild;
  line.textContent = text;
  if (is_error) {
    line.classList.add('pg-page-status-error');
    line.title = 'Click to close';
    line.addEventListener('click', () => { lpdoc_page_status_el.remove(); });
  }
}

function load_playground() {
  (async() => {
    const pg = '/playground/js/ciao_playground.js';
    const prefixes = [];
    // Default prefix (assume playground is fetched from the same location)
    // Due to CORS restrictions this only works properly when accessing from HTTP
    // (not file:///).
    prefixes.push('');
    // // Site symlink from local docs // TODO: due to CORS restrictions loading wasm from file:/// may not work
    // prefixes.push('site');
    // Local server (for development)
    if (window.location.protocol === 'file:') {
      prefixes.push('http://localhost:8001'); // (see ciao-serve-mt)
    }
    // ciao-lang site
    prefixes.push('https://ciao-lang.org'); // TODO: missing version // TODO: add some CDN
    const msg = 'Loading page components …';
    let slow;
    const timer = setTimeout(() => {
      lpdoc_page_status(msg);
      slow = setTimeout(() => { lpdoc_page_status(msg + lpdoc_page_status_slow_note); }, 5000);
    }, 500);
    let loaded = false;
    for (const p of prefixes) {
      urlPREFIX = p;
      try {
        await tryImportScript(res_URL(pg));
        console.log(`{loaded playground from '${res_URL(pg)}'}`);
        loaded = true;
        break;
      } catch(e) {
      }
    }
    clearTimeout(timer);
    clearTimeout(slow);
    if (!loaded) {
      lpdoc_page_status('Could not load the playground: the code of this page cannot be run', true);
    } else if (globalThis.page_status === undefined && lpdoc_page_status_el !== null) {
      lpdoc_page_status_el.remove(); /* (an older playground, which does not take the box over) */
    }
  })();
}

/* =========================================================================== */
/* Document view modes */

/** Viewer with SlideShow support */
class SlideShow {
  constructor() {
    this.enabled = false;
    this.curr_slide = 0;
    this.base_el = null;
    this.update_dimensions_hook = () => {};
    this.has_focus_hook = () => { return false; };
  }

  prepare(base_el) {
    this.auto_slides(base_el);
    //slideshow.set_slide_mode(true);
    this.base_el.classList.remove('lpdoc-slide-mode'); // make sure slide mode is off
    this.base_el.classList.remove('lpdoc-slide-scroll');
    this.add_slide_button();
    this.add_slide_bindings();
    this.add_url_bindings();
    this.#watch_replacements();
    this.#show_last_steps();
  }

  /** Patch the lpdoc document at base_el for slide mode */
  //  - LPdoc output sections into separate div with different ids.
  //  - No visual changes unless lpdoc-slide-mode class is added to the parent (dynamically).
  //  - Automatically identify them and add the slide class.
  // TODO: TOO complicated, do from LPdoc output
  auto_slides(base_el) {
    this.base_el = base_el;
    if (base_el.querySelectorAll('.lpdoc-slide').length > 0) {
      // Return if the document has been processed
      return;
    }
    if (base_el.querySelectorAll('.lpdoc-horiz-menu').length > 0) {
      // Do nothing for website layout
      return;
    }
    let headers;
    // Add slide class to all subsections
    headers = base_el.querySelectorAll('h2, h3, h4, h5, h6');
    headers.forEach((e) => {
      let p = e.closest('div'); // for h2, etc., just parent div
      if (p && (!p.classList.contains('lpdoc-main') /* TODO: hack for "Parts of this manual" */))
        p.classList.add('lpdoc-slide');
    });
    // function to flatten slides (any nested slide is moved as sibling, recursively)
    function move_up(p) {
      let curr = p.firstChild;
      // locate first nested slide
      while (true) {
        if (!curr) break;
        if (curr.classList && curr.classList.contains('lpdoc-slide')) break;
        curr = curr.nextSibling;
      }
      let parent = p.parentElement;
      let end = p.nextSibling;
      while (true) {
        if (!curr) break;
        if (curr.classList && curr.classList.contains('lpdoc-slide')) {
          move_up(curr); // recursive if it is a slide
        }
        let next = curr.nextSibling;
        parent.insertBefore(curr, end);
        curr = next;
      }
    }
    // Add slide class to cover (assume only one h1)
    headers = base_el.querySelectorAll('h1');
    if (headers.length >= 1) {
      let e = headers[0];
      let p = e.closest('div');
      if (e.classList.contains('lpdoc-cover-h1')) {
        // for h1 in cover we need parent of parent
        if (p) p = p.parentElement.closest('div');
        if (p) p = p.closest('div');
        if (p) {
          p.classList.add('lpdoc-slide');
//          // Then re-insert all orphan nodes into this recover some of the
//          // orphan divs between the first and the second slide
//          let curr = p.nextSibling;
//          while (true) {
//            if (!curr) break;
//            if (curr.classList && curr.classList.contains('lpdoc-slide')) break;
//            let next = curr.nextSibling;
//            p.appendChild(curr);
//            curr = next;
//          }
        }
      } else { // h1 not in cover
        p.classList.add('lpdoc-slide');
      }
    }
    //
    base_el.querySelectorAll('.lpdoc-slide').forEach((e) => {
      move_up(e);
    });
    // Then re-insert all orphan nodes after each slide
    // (for h1 in cover or separate ":- doc(module, ...)" without sections)
    base_el.querySelectorAll('.lpdoc-slide').forEach((e) => {
      let curr = e.nextSibling;
      while (true) {
        if (!curr) break;
        if (curr.classList && curr.classList.contains('lpdoc-slide')) break;
        let next = curr.nextSibling;
        e.appendChild(curr);
        curr = next;
      }
    });
  }

  #slide_els() {
    return this.base_el.getElementsByClassName("lpdoc-slide");
  }
  get_num_slides() {
    return this.#slide_els().length;
  }

  // Get current 'position' (view state and slide number)
  get_pos() {
    return [this.enabled, this.curr_slide];
  }
  // Restore position (see above), fix if needed
  restore_pos(pos) {
    let slide = pos[1];
    let num_slides = this.get_num_slides();
    if (slide >= num_slides) slide = num_slides - 1;
    this.curr_slide = slide;
    this.set_slide_mode(pos[0]);
  }

  set_slide_mode(enable) {
    if (this.enabled == enable) return;
    this.enabled = enable;
    if (enable) { /* enable */
      this.base_el.classList.add('lpdoc-slide-mode'); // turn slide mode
      this.base_el.classList.add('lpdoc-slide-scroll');
      if (this.base_el.classList.contains('preview-container')) {
        // TODO: needed for playground
        this.base_el.style.removeProperty('overflow-x');
      }
      this.set_visible_slide(this.curr_slide);
    } else { /* disable */
      this.base_el.classList.remove('lpdoc-slide-mode');
      this.base_el.classList.remove('lpdoc-slide-scroll');
      if (this.base_el.classList.contains('preview-container')) {
        // TODO: needed for playground
        this.base_el.style.overflowX = 'auto';
      }
      let slides = this.#slide_els();
      // TODO: not needed! we use 'lpdoc-slide-hide'
//      for (let i = 0; i < slides.length; i++) {
//        slides[i].style.display = "block";  
//      }
      // Disable slide container scaling
      let div = this.base_el.getElementsByClassName("lpdoc-main")[0];
      div.style.removeProperty('zoom');
      this.#show_last_steps();
      this.#update_url();
    }
    this.update_dimensions();
  }

  // Insert slide mode button
  add_slide_button() {
    let nav_el = null;

    // Use lpdoc-nav (not in playground preview mode)
    let nav_els = this.base_el.getElementsByClassName('lpdoc-nav');
    if (nav_els.length > 0) nav_el = nav_els[0];
    
    if (nav_el === null) return;

    let li = document.createElement('a');
    li.href = '';
    li.title = 'View as slides';
    li.innerHTML = ""; li.appendChild(slide_svg.cloneNode(true));
    li.onclick = () => {
      this.set_slide_mode(true);
      this.base_el.focus(); // TODO: handy for playground
      return false;
    };
    nav_el.prepend(li);
  }

  // Key bindings for slides (documented in the lpdoc manual, "Viewing
  // documents as slides", and in the playground manual)
  add_slide_bindings() {
    this.base_el.addEventListener("keydown", (event) => {
      if (!this.enabled) return;
      if (this.has_focus()) return; // exit if some element has the focus
      // Match on event.code or event.key. A physical key press always
      // sets code, but synthetic events (browser automation,
      // accessibility tooling, some remote presenters and on-screen
      // keyboards) may carry only key.
      const pressed = (code, ...keys) =>
        event.code === code || keys.includes(event.key);
      if (pressed("Escape", "Escape")) { // turn off slide mode
        this.set_slide_mode(false);
        return;
      }
      let prev_slide = this.curr_slide;
      let nslides = this.get_num_slides();
      let back = false; // stepping backwards (used for the reveal state below)
      if (!event.altKey && !event.ctrlKey && !event.metaKey) { // no modifier keys
        // An advance key goes to the next reveal step first, and only moves to
        // another slide once this one is fully revealed (see #try_reveal).
        let fwd = pressed("ArrowRight", "ArrowRight") || pressed("Space", " ") ||
                  pressed("KeyN", "n", "N");
        back = pressed("ArrowLeft", "ArrowLeft") || pressed("KeyP", "p", "P");
        if ((fwd || back) && this.#try_reveal(fwd)) {
          event.preventDefault();
          return;
        }
        if (pressed("ArrowLeft", "ArrowLeft")) { // event.code === "ArrowUp"
          this.curr_slide -= 1;
        } else if (pressed("ArrowRight", "ArrowRight")) { // event.code === "ArrowDown"
          this.curr_slide += 1;
        } else if (pressed("Space", " ")) {
          this.curr_slide += 1;
        } else if (pressed("KeyN", "n", "N")) {
          this.curr_slide += 1;
        } else if (pressed("KeyP", "p", "P")) {
          this.curr_slide -= 1;
        } else if (pressed("Comma", ",", "<")) { // Actually, we mean < but same as ,
          this.curr_slide = 0;
        } else if (pressed("Period", ".", ">")) { // Actually, we mean > but same as .
          this.curr_slide = nslides - 1;
        }
      }
      if (this.curr_slide >= nslides) { this.curr_slide = nslides-1; }
      if (this.curr_slide < 0) { this.curr_slide = 0; }
      if (this.curr_slide !== prev_slide) {
        // Stepping back shows a fully revealed slide, as in beamer, so that
        // going one slide back does not mean pressing through its steps again.
        this.set_visible_slide(this.curr_slide, back);
        this.update_dimensions();
      }
    });
  }

  // ---- incremental reveal (@pause) ----------------------------------------
  // A slide is split into reveal steps by its <div class="lpdoc-pause">
  // markers (emitted by the @pause command): whatever comes before the first
  // marker is always visible, and each marker starts a group shown one key
  // press later. A slide with no markers keeps the plain behavior, so we 
  // have no cost for documents that do not use @pause.
  //
  // The markers are not always children of the slide: a @pause written inside
  // a list item is emitted inside its <li>, which is what a deck needs when it
  // reveals the sub-items of a bullet one at a time (writing the marker at the
  // top level instead would end the list, and the sub-items would reopen a new
  // one and lose their nesting). So the walk below goes into any element that
  // holds a marker, and takes everything else as a unit.

  // The step groups of `slide`, computed once and cached on the element.
  //
  // Note that <p> is emitted as a separator and not as a container, so text 
  // at the top level of a slide is often a bare text node (and the <div> of a
  // marker closes any <p> that was still open, which makes the text right
  // after a @pause be one of those). Such text has no element to carry the
  // hiding class, so it gets wrapped in a <span> as the groups are built; the
  // wrapper is inline and does not change how the slide is laid out.
  #reveal_steps(slide) {
    if (!slide) return [];
    if (!slide._lpdoc_steps || this.#steps_stale(slide)) {
      let st = { steps: [], cur: null };
      this.#collect_steps(slide, st);
      slide._lpdoc_steps = st.steps;
    }
    return slide._lpdoc_steps;
  }

  // The groups hold elements, and an element can be replaced after they are
  // collected: the playground turns each runnable code block into a cell of
  // its own, a new element, and it may do so after the steps of the slide
  // being shown were collected -- when the page opens on that slide (a
  // reload, or a link with #page=N). The groups would then point to blocks
  // that are no longer in the page, and the cells would show regardless of
  // the steps. Such groups are collected again (see #reveal_steps), and the
  // slide being shown gets its reveal state back when it happens (see
  // #watch_replacements). Content can also be *added* after the steps were
  // collected, with nothing taken away: MathJax puts each typeset formula in
  // new elements beside its source, so a formula in text after a @pause
  // showed from the start, alone on the slide (deck 1 slide 9). A slide that
  // gets new elements has its groups collected again too.
  #steps_stale(slide) {
    return !!slide?._lpdoc_steps?.some((g) => g.some((el) => !el.isConnected));
  }

  #watch_replacements() {
    new MutationObserver((records) => {
      // The slides that got new elements -- not the text wrappers made by
      // #collect_steps, nor anything inside a runnable cell, whose editor
      // changes all the time (a cell that replaces its code block is caught
      // by #steps_stale instead).
      let touched = new Set();
      for (const r of records) {
        for (const n of r.addedNodes) {
          if (n.nodeType !== Node.ELEMENT_NODE) continue;
          if (n.classList.contains('lpdoc-step-text')) continue;
          if (n.closest('.lpdoc-runnable-container')) continue;
          let s = n.closest('.lpdoc-slide');
          if (s && s._lpdoc_steps) touched.add(s);
        }
      }
      for (const s of touched) s._lpdoc_steps = null;
      if (!this.enabled) return;
      let slide = this.#slide_els()[this.curr_slide];
      if (slide && (touched.has(slide) || this.#steps_stale(slide)))
        this.#set_reveal(slide, slide._lpdoc_shown ?? 0);
    }).observe(this.base_el, { childList: true, subtree: true });
  }

  // Walk `node` in document order, adding each piece of content to the group
  // that the last marker opened. An element that *contains* a marker is
  // descended into rather than taken whole, so that what precedes the marker
  // inside it stays visible; everything after a marker, within that element
  // and then among the siblings that follow it, lands in the marker's group.
  #collect_steps(node, st) {
    for (const child of [...node.childNodes]) {
      if (child.nodeType === Node.ELEMENT_NODE &&
          child.classList.contains('lpdoc-pause')) {
        st.cur = []; st.steps.push(st.cur);
        continue;
      }
      if (child.nodeType === Node.ELEMENT_NODE && child.querySelector &&
          child.querySelector('.lpdoc-pause')) {
        // The element belongs to the group we came in with -- hiding
        // only its contents would leave, say, a dangling <li> drawing
        // its bullet with nothing next to it -- and it is *also*
        // walked into, so the part of it that follows the marker
        // joins a later group. Both hold at once: showing a group
        // only removes this element's own class, and whatever inside
        // it belongs to a later group still carries its own.
        if (st.cur !== null) st.cur.push(child);
        this.#collect_steps(child, st);
        continue;
      }
      if (st.cur === null) continue; // before any marker: always visible
      if (child.nodeType === Node.TEXT_NODE) {
        if (!/\S/.test(child.textContent)) continue; // just layout whitespace
        let span = document.createElement('span');
        span.className = 'lpdoc-step-text'; // (#watch_replacements skips these)
        child.replaceWith(span);
        span.appendChild(child);
        st.cur.push(span);
      } else if (child.nodeType === Node.ELEMENT_NODE) {
        // The footer is slide decoration rather than content: it stays put.
        if (child.classList.contains('lpdoc-footer')) continue;
        st.cur.push(child);
      }
    }
  }

  // Show the first `shown` groups of `slide` and hide the rest. Hiding is by
  // visibility, not display, so that the layout does not jump as steps appear.
  // The overlays of the slide show as at step `shown`+1.
  #set_reveal(slide, shown) {
    if (!slide) return;
    this.#reveal_steps(slide).forEach((group, i) => {
      for (const el of group) el.classList.toggle('lpdoc-step-hidden', i >= shown);
    });
    this.#set_overlays(slide, shown + 1);
    slide._lpdoc_shown = shown;
  }

  // Spend a key on the next (or previous) reveal step. Returns true when the
  // key was used, in which case the slide itself must not change.
  #try_reveal(forward) {
    let slide = this.#slide_els()[this.curr_slide];
    if (!slide) return false;
    let n = this.#last_step(slide) - 1;
    if (n === 0) return false; // no @pause or overlay on this slide
    let shown = slide._lpdoc_shown ?? 0;
    if (forward && shown < n) { this.#set_reveal(slide, shown + 1); return true; }
    if (!forward && shown > 0) { this.#set_reveal(slide, shown - 1); return true; }
    return false; // fully revealed (or fully hidden): let the slide change
  }

  // ---- overlays (@only, @uncover, @alt) ------------------------------------
  // An overlay shows its text only at the reveal steps in its data-steps,
  // written as in beamer: "2", "2-", "-3", "2-4", "1,3-4" (step 1 is what a
  // slide shows first, and each @pause advances a step). In slide mode it
  // shows as at the current step of its slide, and otherwise as at the last
  // step, which is also what lpdoc does for the other back-ends. lpdoc.css
  // hides an @only (taking no room) or an @uncover (keeping it) of class
  // lpdoc-ov-off, and the alternative of an @alt that is off.

  // The ranges [lo, hi] of a specification (null if it is not one)
  static #steps_of(spec) {
    const ranges = [];
    for (const part of (spec ?? '').split(',')) {
      const m = part.trim().match(/^(\d*)\s*(-?)\s*(\d*)$/);
      if (!m || (m[1] === '' && m[3] === '') || (m[2] === '' && m[3] !== '')) return null;
      const lo = m[1] === '' ? 1 : +m[1];
      const hi = m[2] === '' ? lo : (m[3] === '' ? Infinity : +m[3]);
      ranges.push([lo, hi]);
    }
    return ranges;
  }

  // The overlays of `unit`: a slide, or the document, for those in no slide
  #overlays(unit) {
    return [...unit.querySelectorAll('.lpdoc-only, .lpdoc-uncover, .lpdoc-alt')]
      .filter((el) => (el.closest('.lpdoc-slide') ?? this.base_el) === unit);
  }

  // The last reveal step of `unit`: one more than its @pause markers, or the
  // last one that its overlays mention, if later
  #last_step(unit) {
    let last = (unit === this.base_el ? 0 : this.#reveal_steps(unit).length) + 1;
    for (const el of this.#overlays(unit)) {
      for (const [lo, hi] of SlideShow.#steps_of(el.dataset.steps) ?? [])
        last = Math.max(last, hi === Infinity ? lo : hi);
    }
    return last;
  }

  // Show the overlays of `unit` as at reveal step `step`
  #set_overlays(unit, step) {
    for (const el of this.#overlays(unit)) {
      const ranges = SlideShow.#steps_of(el.dataset.steps);
      const on = !ranges || ranges.some(([lo, hi]) => lo <= step && step <= hi);
      if (el.classList.contains('lpdoc-alt')) {
        const [a, b] = el.children;
        a?.classList.toggle('lpdoc-ov-off', !on);
        b?.classList.toggle('lpdoc-ov-off', on);
      } else {
        el.classList.toggle('lpdoc-ov-off', !on);
      }
    }
  }

  // Outside slide mode, every overlay shows as at the last step of its slide
  #show_last_steps() {
    for (const unit of [this.base_el, ...this.#slide_els()])
      this.#set_overlays(unit, this.#last_step(unit));
  }

  // `revealed` shows every reveal step of the slide being made visible,
  // instead of only the first. Used when stepping backwards.
  set_visible_slide(n, revealed) {
    if (!this.enabled) return; // slide mode disabled
    let slides = this.#slide_els();
    for (let i = 0; i < slides.length; i++) {
      // Modify style.display via a CSS property (useful for "@media print")
      if (i == n) {
        slides[n].classList.remove('lpdoc-slide-hide');
      } else {
        slides[i].classList.add('lpdoc-slide-hide');
      }
    }
    this.#show_slide_number(n, slides.length);
    this.#set_reveal(slides[n], revealed ? this.#last_step(slides[n]) - 1 : 0);
    this.#scroller().scrollTop = 0; // (a slide is shown from its top)
    this.#update_url();
  }

  // ---- the slide in the URL -----------------------------------------------
  // In slide mode the fragment of the URL says which slide is shown, as
  // `#page=N` (numbered as by #show_slide_number, and as in a PDF viewer),
  // so that a reload comes back to it and links can point to a slide. A
  // fragment that names an element (e.g., a section) points to the slide
  // that holds it. Only when the document is the whole page (the URL of,
  // e.g., the playground is not ours), and only fragments of these two
  // kinds are replaced, since a document may keep other state there.

  #owns_url() {
    return this.base_el === document.body;
  }
  #url_frag() {
    const frag = window.location.hash.substring(1);
    try { return decodeURIComponent(frag); } catch (e) { return frag; }
  }
  #is_page_frag(frag) {
    return /^page=\d+$/.test(frag);
  }
  // The slide the fragment points to (unbounded for `page=N`), or null
  #url_slide() {
    const frag = this.#url_frag();
    if (frag === '') return null;
    if (this.#is_page_frag(frag)) return Math.max(0, parseInt(frag.substring(5)) - 1);
    const el = document.getElementById(frag);
    return el === null ? null : this.#slide_index(el);
  }

  // Make the URL say what is shown, without a new history entry (so that
  // going back leaves the deck instead of stepping through it)
  #update_url() {
    if (!this.#owns_url()) return;
    const frag = this.#url_frag();
    if (frag !== '' && !this.#is_page_frag(frag) && document.getElementById(frag) === null) return;
    if (this.enabled) {
      const page = 'page=' + (this.curr_slide + 1);
      const names_it = frag !== '' && !this.#is_page_frag(frag) && this.#url_slide() === this.curr_slide;
      if (frag !== page && !names_it) history.replaceState(history.state, '', '#' + page);
    } else if (this.#is_page_frag(frag)) {
      history.replaceState(history.state, '', window.location.pathname + window.location.search);
    }
  }

  // Show the slide that the URL points to. A `page=N` fragment enters slide
  // mode; one naming an element only moves to its slide in slide mode, or
  // with `start`, which enters slide mode in any case (see @slides).
  follow_url(start) {
    const n = this.#owns_url() ? this.#url_slide() : null;
    const page = n !== null && this.#is_page_frag(this.#url_frag());
    if (n !== null && (start || page || this.enabled)) {
      this.curr_slide = Math.max(0, Math.min(n, this.get_num_slides() - 1));
      if (this.enabled) {
        this.set_visible_slide(this.curr_slide);
        this.update_dimensions();
      }
    }
    if (start || page) this.set_slide_mode(true);
  }

  // Links within the document (and going back to them) change the fragment
  add_url_bindings() {
    if (!this.#owns_url()) return;
    window.addEventListener('hashchange', () => { this.follow_url(false); });
  }

  // ---- showing a given part of the document -------------------------------

  // The element whose scrolling moves the document
  #scroller() {
    return this.base_el === document.body ? document.scrollingElement : this.base_el;
  }
  // Where the document is seen, on the screen
  #view_rect() {
    if (this.base_el === document.body) return { top: 0, bottom: window.innerHeight };
    return this.base_el.getBoundingClientRect();
  }
  // Where `node` (an element or text) is on the screen, or null if not shown
  #node_rect(node) {
    if (this.enabled && this.#slide_index(node) !== this.curr_slide) return null;
    if (node.nodeType !== Node.ELEMENT_NODE) {
      if (node.nodeType === Node.TEXT_NODE) {
        const range = document.createRange();
        range.selectNodeContents(node);
        if (range.getClientRects().length > 0) return range.getBoundingClientRect();
      }
      node = node.parentElement; // (e.g., text that is only layout)
    }
    if (!node || node.getClientRects().length === 0) return null; // (not rendered)
    return node.getBoundingClientRect();
  }
  // The index of the slide that holds `node`, or null
  #slide_index(node) {
    const el = node.nodeType === Node.ELEMENT_NODE ? node : node.parentElement;
    const slide = el?.closest('.lpdoc-slide');
    if (!slide) return null;
    const n = Array.prototype.indexOf.call(this.#slide_els(), slide);
    return n < 0 ? null : n;
  }

  // `node` can be seen whole (or, if it is too tall for that, it fills
  // at least half of the view)
  in_view(node) {
    const r = this.#node_rect(node);
    if (r === null) return false;
    const v = this.#view_rect();
    const seen = Math.min(r.bottom, v.bottom) - Math.max(r.top, v.top);
    return seen >= Math.min(r.bottom - r.top, (v.bottom - v.top) / 2);
  }
  // Bring `node` into view (going to its slide in slide mode): a quarter
  // of the way down, so that what precedes it is seen too
  show_node(node) {
    if (this.enabled) {
      const n = this.#slide_index(node);
      if (n !== null && n !== this.curr_slide) {
        this.curr_slide = n;
        this.set_visible_slide(n);
        this.update_dimensions();
      }
    }
    if (this.in_view(node)) return;
    const r = this.#node_rect(node);
    if (r === null) return;
    const v = this.#view_rect();
    this.#scroller().scrollTop += (r.top - v.top) - (v.bottom - v.top) / 4;
  }

  // The slide's number, in a corner, so that a slide can be located
  // in a PDF or printed version of the same deck. The count includes
  // the cover, which is page 1. It is the foot of the slide box, after
  // the slides (see .lpdoc-slideno in lpdoc.css).
  #show_slide_number(n, total) {
    const box = this.base_el.getElementsByClassName("lpdoc-main")[0];
    let el = box.querySelector(':scope > .lpdoc-slideno');
    if (!el) {
      el = document.createElement('div');
      el.className = 'lpdoc-slideno';
    }
    if (el !== box.lastElementChild) box.appendChild(el);
    el.textContent = (n + 1) + ' / ' + total;
  }

  update_dimensions() {
    this.update_dimensions_hook();
    // TODO: custom scaling per slide?
    if (this.enabled) {
      // Scale slide container
      /* NOTE: Scaling with auto scrollbars is complex. Simply
         calculating clientWidth/w as scale value does not work, since
         it may be affected by the size of the scrollbar. As height
         crosses the ideal size to fit the whole slide, there is a
         region where the scale value is not monotous: no scrollbar
         makes it taller, which exceeds the available height and again
         makes the scrollbar necessary, etc. We opt here for using a
         thin scrollbar (see .lpdoc-slide-scroll) and scale ignoring
         the scrollbar width. This looks aesthetically nicer than any
         other tried solution.
         The box of a slide (the width and min-height of lpdoc-main
         in lpdoc.css) is made as large as fits in the view, both
         ways, as a page in a PDF viewer. */
      let div = this.base_el.getElementsByClassName("lpdoc-main")[0];
      const w = div.offsetWidth;
      const h = parseFloat(getComputedStyle(div).minHeight) || w * 10 / 16;
      const top = this.#scroller().scrollTop; // (lost while hidden)
      div.style.display = 'none'; // hide to measure the view without scrollbar
      const view_w = this.base_el.clientWidth;
      const view_h = this.base_el === document.body ?
            document.documentElement.clientHeight : this.base_el.clientHeight;
      div.style.removeProperty('display'); // unhide
      div.style.zoom = `${Math.min(view_w / w, view_h / h)}`;
      this.#scroller().scrollTop = top;
    }
  }
  has_focus() {
    return this.has_focus_hook();
  }
}

/** Plain viewer */
class PlainView {
  constructor() {
    this.update_dimensions_hook = () => {};
  }
  prepare(base_el) {
  }
  update_dimensions() {
    this.update_dimensions_hook();
  }
  has_focus() {
    return false;
  }
}

// ---- @hfill -----------------------------------------------------------------
// lpdoc writes @hfill as an empty span.lpdoc-hfill. Each line holding one
// becomes a row (span.lpdoc-hfill-line, a flex box: see lpdoc.css), with
// the pieces between the @hfills as its items and the @hfills as spacers
// that share the free width, as LaTeX's \hfill does: "a \hfill b" puts b
// at the right edge, "\hfill b" right-aligns b, and several spread a line
// out. This is done here rather than in lpdoc because what makes a line --
// the text from one <br/> or block to the next -- is only known in the page.

// Elements that end a line (a <br/> also does)
const HFILL_BLOCKS = new Set(['ADDRESS', 'BLOCKQUOTE', 'CENTER', 'DD', 'DIV', 'DL', 'DT',
  'FIGURE', 'H1', 'H2', 'H3', 'H4', 'H5', 'H6', 'HR', 'LI', 'OL', 'P', 'PRE',
  'TABLE', 'UL']);

function is_hfill(node) {
  return node.nodeType === Node.ELEMENT_NODE && node.classList.contains('lpdoc-hfill');
}

function layout_hfills(base_el) {
  const parents = new Set();
  for (const hf of base_el.querySelectorAll('.lpdoc-hfill')) parents.add(hf.parentNode);
  for (const parent of parents) {
    let line = [];
    for (const child of [...parent.childNodes]) {
      // The label of an item (- [L] ..) is placed against the item, of
      // which it has to stay a child: it is not part of the line
      if (child.nodeType === Node.ELEMENT_NODE &&
          child.classList.contains('lpdoc-itemlabel')) continue;
      if (child.nodeType === Node.ELEMENT_NODE &&
          (child.tagName === 'BR' || HFILL_BLOCKS.has(child.tagName))) {
        hfill_line(line, child);
        line = [];
      } else {
        line.push(child);
      }
    }
    hfill_line(line, null);
  }
}

// Make `nodes` (a line, ended by `next`) a row, if it holds an @hfill
function hfill_line(nodes, next) {
  if (!nodes.some(is_hfill)) return;
  const row = elem_cn('span', 'lpdoc-hfill-line');
  nodes[0].before(row);
  let piece = null;
  for (const node of nodes) {
    if (is_hfill(node)) {
      row.appendChild(node);
      piece = null;
    } else {
      if (piece === null) piece = row.appendChild(elem_cn('span', 'lpdoc-hfill-piece'));
      piece.appendChild(node);
    }
  }
  // The row is a block, which ends its line already: the <br/> that ended
  // it would add an empty one
  if (next !== null && next.tagName === 'BR') next.remove();
}

// TODO: avoid globals?
window.main_doc = null;

window.addEventListener("resize", () => {
  if (window.main_doc) window.main_doc.update_dimensions();
});

// ---------------------------------------------------------------------------

// Wait for document to be loaded, prepare, and load playground if needed
document.addEventListener("DOMContentLoaded", function() {
  // Force dynamic mode if dynamic blocks are detected
  // TODO: set (statically) from lpdoc? add some attribute to body instead?
  if (window.lpdocCfg?.mode === undefined &&
      document.getElementsByClassName("lpdoc-codeblock-dynamic").length > 0) {
    window.lpdocCfg = Object.assign({}, window.lpdocCfg, { mode: 'runnable' });
  }
  // Heuristic for main_doc
  if (window.lpdocCfg?.mode !== undefined) {
    if (window.lpdocCfg?.mode === 'runnable') {
      window.main_doc = new SlideShow(); // optional slideshow viewer
    } else {
      window.main_doc = new PlainView(); // plain viewer (e.g. full playground)
    }
  } else {
    // TODO: no window.lpdocCfg?!
    window.main_doc = new SlideShow(); // optional slideshow viewer
  }
  // (before prepare, which collects the reveal steps of the slides)
  layout_hfills(document.body);
  window.main_doc.prepare(document.body);
  // @slides makes the document start in slide mode, rather than leaving
  // the reader to find the slide button, and a URL can name a slide. Only
  // a SlideShow can do this; a PlainView (e.g., the full playground) has
  // no slide mode.
  if (window.main_doc.follow_url !== undefined) {
    window.main_doc.follow_url(!!window.lpdocCfg?.slides);
  }
  // Enable playground if needed
  if (window.lpdocCfg?.mode !== undefined) load_playground();
});
