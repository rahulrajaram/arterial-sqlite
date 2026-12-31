(() => {
  const menu = document.querySelector('[data-menu]');
  const menuButton = menu && menu.querySelector('[data-menu-button]');
  const sync = () => {
    if (menu && menuButton) {
      menuButton.setAttribute('aria-expanded', menu.open ? 'true' : 'false');
      document.documentElement.style.overflow = menu.open ? 'hidden' : '';
    }
  };
  if (menu && menuButton) {
    menuButton.setAttribute('aria-controls', 'ar-drawer');
    menu.addEventListener('toggle', sync);
    sync();
    document.addEventListener('keydown', (e) => {
      if (e.key === 'Escape' && menu.open) {
        menu.open = false;
        sync();
        menuButton.focus();
      }
    });
    window.matchMedia('(min-width: 768px)').addEventListener('change', (e) => {
      if (e.matches) menu.open = false;
    });
  }

  // Client-side search against search-index.json
  let indexPromise;
  const loadIndex = (url) => {
    if (!indexPromise) {
      indexPromise = fetch(url, { credentials: 'same-origin' })
        .then((r) => { if (!r.ok) throw new Error('index'); return r.json(); })
        .catch((err) => { indexPromise = undefined; throw err; });
    }
    return indexPromise;
  };
  const forms = Array.from(document.querySelectorAll('[data-search-form]'));
  forms.forEach((form) => {
    const input = form.querySelector('[data-search-input]');
    const results = form.querySelector('.ar-search-results');
    const list = form.querySelector('[data-search-list]');
    const status = form.querySelector('[data-search-status]');
    let req = 0;
    const close = () => {
      req += 1;
      results.hidden = true;
      input.setAttribute('aria-expanded', 'false');
    };
    const update = async () => {
      const q = input.value.trim().toLocaleLowerCase();
      const v = ++req;
      list.replaceChildren();
      if (!q) { close(); status.textContent = ''; return; }
      results.hidden = false;
      input.setAttribute('aria-expanded', 'true');
      status.textContent = 'Searching documentation…';
      try {
        const items = await loadIndex(input.dataset.indexUrl);
        if (v !== req || results.hidden || input.value.trim().toLocaleLowerCase() !== q) return;
        const terms = q.split(/\s+/).filter(Boolean);
        const matches = items.map((item) => {
          const title = item.title.toLocaleLowerCase();
          const hay = `${title} ${item.description} ${item.keywords}`.toLocaleLowerCase();
          const score = terms.reduce((s, t) => s + (title.includes(t) ? 3 : hay.includes(t) ? 1 : -10), 0);
          return { item, score };
        }).filter((m) => m.score > 0).sort((a, b) => b.score - a.score).slice(0, 7);
        status.textContent = matches.length ? `${matches.length} result${matches.length === 1 ? '' : 's'}` : 'No matching page found.';
        for (const { item } of matches) {
          const li = document.createElement('li');
          const a = document.createElement('a');
          a.href = item.url;
          a.textContent = item.title;
          const ctx = document.createElement('span');
          ctx.className = 'ar-search-context';
          ctx.textContent = `${item.group} · ${item.description}`;
          li.append(a, ctx);
          list.append(li);
        }
      } catch {
        if (v !== req) return;
        status.textContent = 'Search index unavailable. Use the sidebar menu.';
      }
    };
    input.addEventListener('input', update);
    form.addEventListener('submit', (e) => {
      e.preventDefault();
      const first = list.querySelector('a');
      if (first) window.location.assign(first.href);
    });
    input.addEventListener('keydown', (e) => {
      if (e.key === 'Escape' && !results.hidden) { e.stopPropagation(); close(); }
    });
    document.addEventListener('click', (e) => { if (!form.contains(e.target)) close(); });
  });

  const focusSearch = () => {
    const top = document.getElementById('top-search');
    if (top && getComputedStyle(top.closest('form')).display !== 'none') { top.focus(); return; }
    const input = menu && menu.querySelector('[data-search-input]');
    if (!input) return;
    menu.open = true; sync();
    requestAnimationFrame(() => input.focus());
  };
  if (forms.length) {
    document.addEventListener('keydown', (e) => {
      const t = e.target;
      const editing = t instanceof HTMLElement && (t.isContentEditable || ['INPUT', 'TEXTAREA', 'SELECT'].includes(t.tagName));
      if (e.key === '/' && !editing && !e.metaKey && !e.ctrlKey && !e.altKey) {
        e.preventDefault();
        focusSearch();
      }
    });
    const toggle = document.querySelector('[data-search-toggle]');
    if (toggle) { toggle.hidden = false; toggle.addEventListener('click', focusSearch); }
  }

  // Copy buttons for code blocks
  document.querySelectorAll('.ar-code:not(.is-output)').forEach((block) => {
    const code = block.querySelector('pre code');
    const bar = block.querySelector('.ar-code-bar');
    if (!code || !bar || !(navigator.clipboard && navigator.clipboard.writeText)) return;
    const btn = document.createElement('button');
    btn.type = 'button';
    btn.className = 'ar-copy';
    btn.textContent = 'Copy';
    btn.addEventListener('click', async () => {
      try {
        await navigator.clipboard.writeText(code.textContent.replace(/\n$/, ''));
        btn.textContent = 'Copied';
      } catch {
        btn.textContent = 'Failed';
      }
      setTimeout(() => { btn.textContent = 'Copy'; }, 1600);
    });
    bar.append(btn);
  });

  // Wrap wide tables for horizontal scroll and keep scrollable regions keyboard-focusable
  document.querySelectorAll('.ar-prose > table').forEach((table) => {
    const wrap = document.createElement('div');
    wrap.className = 'ar-table-scroll';
    table.before(wrap);
    wrap.append(table);
  });

  const markScrollable = () => {
    document.querySelectorAll('.ar-table-scroll, .ar-code pre').forEach((el) => {
      const overflows = el.scrollWidth > el.clientWidth + 1;
      if (overflows) {
        if (!el.hasAttribute('tabindex')) el.setAttribute('tabindex', '0');
        if (!el.hasAttribute('role')) el.setAttribute('role', 'region');
        if (!el.hasAttribute('aria-label')) {
          el.setAttribute('aria-label', el.matches('.ar-table-scroll') ? 'Scrollable table' : 'Scrollable code block');
        }
      } else {
        el.removeAttribute('tabindex');
        el.removeAttribute('role');
        el.removeAttribute('aria-label');
      }
    });
  };
  markScrollable();
  window.addEventListener('resize', markScrollable, { passive: true });

  // Highlight active section in "On this page"
  const tocLinks = Array.from(document.querySelectorAll('.ar-toc a[href^="#"]'));
  if (tocLinks.length && 'IntersectionObserver' in window) {
    const targets = tocLinks.map((l) => document.getElementById(decodeURIComponent(l.hash.slice(1)))).filter(Boolean);
    const mark = () => {
      let cur = targets[0];
      for (const t of targets) {
        if (t.getBoundingClientRect().top <= 120) cur = t;
      }
      tocLinks.forEach((l) => {
        if (cur && l.hash === `#${cur.id}`) l.setAttribute('aria-current', 'location');
        else l.removeAttribute('aria-current');
      });
    };
    let queued = false;
    window.addEventListener('scroll', () => {
      if (queued) return;
      queued = true;
      requestAnimationFrame(() => { queued = false; mark(); });
    }, { passive: true });
    mark();
  }
})();
