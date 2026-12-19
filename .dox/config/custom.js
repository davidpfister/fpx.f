/*
 * Behaviour of the custom header (config/header.html) on top of Doxygen's tree view:
 *   - sidebar toggle: collapses the tree on wide screens, opens it as a drawer on small ones;
 *   - section links in the header, from the first level of the tree;
 *   - previous / next links at the end of each page, in the order of the tree;
 *   - the dark mode toggle icon and the position of the search results.
 * The layout itself (heights, sidebar width) is left to Doxygen's navtree.js.
 */
(() => {
  'use strict';

  const root = document.documentElement;
  const mobile = window.matchMedia('(max-width: 767px)');
  const COLLAPSED_KEY = 'metafor-docs-sidebar-collapsed';

  // Applied before the first paint: no flash of the sidebar when it is collapsed.
  if (localStorage.getItem(COLLAPSED_KEY) === 'true') root.classList.add('sidebar-collapsed');

  /* ---------- sidebar ---------- */

  function initSidebar() {
    const button = document.getElementById('sidebar-toggle');
    if (!button) return;

    const backdrop = document.createElement('div');
    backdrop.className = 'sidebar-backdrop';
    document.body.appendChild(backdrop);

    const update = () => {
      const open = mobile.matches
        ? root.classList.contains('sidebar-open')
        : !root.classList.contains('sidebar-collapsed');
      button.setAttribute('aria-expanded', String(open));
    };
    const closeDrawer = () => {
      root.classList.remove('sidebar-open');
      update();
    };

    button.addEventListener('click', () => {
      if (mobile.matches) {
        root.classList.toggle('sidebar-open');
      } else {
        localStorage.setItem(COLLAPSED_KEY, root.classList.toggle('sidebar-collapsed'));
      }
      update();
    });
    backdrop.addEventListener('click', closeDrawer);
    document.addEventListener('keydown', event => {
      if (event.key === 'Escape' && root.classList.contains('sidebar-open')) {
        closeDrawer();
        button.focus();
      }
    });
    // Following a link of the tree closes the drawer (the expand arrows do not).
    document.getElementById('nav-tree')?.addEventListener('click', event => {
      if (mobile.matches && event.target.closest('.label a')) closeDrawer();
    });
    mobile.addEventListener('change', closeDrawer);
    update();
  }

  /* ---------- tree data (navtreedata.js and the files it loads) ---------- */

  function config() {
    try {
      return JSON.parse(document.getElementById('doxygen-config')?.textContent || '{}');
    } catch {
      return {};
    }
  }

  // The children of a node are either an array or the name of a script that defines
  // them (same naming rule as getData in navtree.js).
  function loadChildren(children, relPath) {
    if (typeof children !== 'string') return Promise.resolve(children);
    const name = children.substring(children.lastIndexOf('/') + 1).replace(/-/g, '_');
    const variable = /^[0-9]/.test(name) ? '_' + name : name;
    if (window[variable]) return Promise.resolve(window[variable]);
    return new Promise(resolve => {
      const script = document.createElement('script');
      script.src = relPath + children + '.js';
      script.onload = () => resolve(window[variable]);
      script.onerror = () => resolve(null);
      document.head.appendChild(script);
    });
  }

  const pageOf = href => (href || '').split('#')[0];

  function currentPage() {
    return decodeURIComponent(location.pathname.split('/').pop()) || 'index.html';
  }

  // Pages in reading order (depth first, each page once), up to the one after the
  // current page. Also returns which first-level section the current page is in.
  async function readingOrder(relPath) {
    const pages = [];
    const seen = new Set();
    const current = currentPage();
    let index = -1;
    let section = -1;

    async function walk(nodes, top) {
      for (let i = 0; i < nodes.length; i++) {
        if (index >= 0 && pages.length > index + 1) return;
        const [title, href, children] = nodes[i];
        const sectionIndex = top < 0 ? -1 : top;
        const page = pageOf(href);
        if (page && !seen.has(page)) {
          seen.add(page);
          pages.push({ title, href: relPath + page });
          if (page === current) {
            index = pages.length - 1;
            section = sectionIndex;
          }
        }
        const kids = await loadChildren(children, relPath);
        if (Array.isArray(kids)) await walk(kids, top);
      }
    }

    const tree = window.NAVTREE?.[0];
    if (!tree) return { pages, index, section };
    const mainPage = pageOf(tree[1]);
    seen.add(mainPage);
    pages.push({ title: tree[0], href: relPath + mainPage });
    if (mainPage === current) index = 0;

    const sections = Array.isArray(tree[2]) ? tree[2] : [];
    for (let s = 0; s < sections.length; s++) {
      if (index >= 0 && pages.length > index + 1) break;
      await walk([sections[s]], s);
    }
    return { pages, index, section };
  }

  /* ---------- header links ---------- */

  function buildHeaderNav(relPath) {
    const nav = document.getElementById('header-nav');
    const sections = window.NAVTREE?.[0]?.[2];
    if (!nav || !Array.isArray(sections)) return [];
    return sections.map(([title, href]) => {
      const link = document.createElement('a');
      link.href = relPath + href;
      link.textContent = title;
      nav.appendChild(link);
      return link;
    });
  }

  /* ---------- previous / next ---------- */

  function pagerLink(page, rel, label) {
    const link = document.createElement('a');
    link.className = 'pager-link ' + rel;
    link.href = page.href;
    link.rel = rel;
    const caption = document.createElement('span');
    caption.className = 'pager-label';
    caption.textContent = label;
    const title = document.createElement('span');
    title.className = 'pager-title';
    title.textContent = page.title;
    link.append(caption, title);
    return link;
  }

  function buildPager({ pages, index }) {
    if (index < 0) return;
    const prev = pages[index - 1];
    const next = pages[index + 1];
    if (!prev && !next) return;
    const pager = document.createElement('nav');
    pager.className = 'pager';
    pager.setAttribute('aria-label', 'Previous and next page');
    if (prev) pager.appendChild(pagerLink(prev, 'prev', 'Previous'));
    if (next) pager.appendChild(pagerLink(next, 'next', 'Next'));
    const host = document.querySelector('#doc-content div.contents') || document.getElementById('doc-content');
    host?.appendChild(pager);
  }

  /* ---------- search results under the search box ---------- */

  function trackSearchBox() {
    const box = document.getElementById('MSearchBox');
    if (!box) return;
    const place = () => {
      const r = box.getBoundingClientRect();
      root.style.setProperty('--search-left', Math.round(r.left) + 'px');
      root.style.setProperty('--search-width', Math.round(r.width) + 'px');
    };
    place();
    window.addEventListener('resize', place);
    document.getElementById('MSearchField')?.addEventListener('focus', place);
  }

  /* ---------- dark mode toggle ---------- */

  function initDarkModeToggle() {
    const toggle = document.querySelector('doxygen-awesome-dark-mode-toggle');
    if (!toggle?.updateIcon) return;
    const refresh = () => toggle.updateIcon();
    refresh();
    window.matchMedia('(prefers-color-scheme: dark)').addEventListener('change', refresh);
    document.addEventListener('visibilitychange', refresh);
  }

  document.addEventListener('DOMContentLoaded', () => {
    const relPath = config().relPath || '';
    initSidebar();
    initDarkModeToggle();
    trackSearchBox();
    const links = buildHeaderNav(relPath);
    readingOrder(relPath).then(order => {
      buildPager(order);
      links[order.section]?.setAttribute('aria-current', 'page');
    });
  });
})();
