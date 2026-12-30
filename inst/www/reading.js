// 书写进度和暂存内容只在当前页面上保留，不因切换段落往返 R。
(() => {
  const one = (selector, root = document) => root.querySelector(selector);
  const all = (selector, root = document) => Array.from(root.querySelectorAll(selector));
  const activeSection = reader => one('.answer-section:not([hidden])', reader);
  const activeRows = reader => all('.answer-row', activeSection(reader));
  const currentRow = reader => one('.current', activeSection(reader));
  let normalSize = 19;
  let focusSize = 23;
  let serial = 0;

  function position(reader) {
    const rows = activeRows(reader);
    const index = rows.indexOf(currentRow(reader));
    const jump = one('.reading-jump', reader);
    const mode = activeSection(reader).dataset.mode;
    jump.hidden = rows.length < 7;
    if (!jump.hidden && jump.dataset.mode !== mode) {
      jump.dataset.mode = mode;
      jump.replaceChildren();
      rows.forEach((row, i) => {
        const title = one('h4', row)?.textContent || '';
        const sample = one('.answer-text', row).textContent.slice(0, 26);
        jump.add(new Option((i + 1) + '  ' + title + '  ' + sample, i));
      });
    }
    if (!jump.hidden) jump.selectedIndex = index;
    const count = rows.filter(row => row.classList.contains('written')).length;
    one('.reading-position', reader).textContent = '已写 ' + count + ' / ' + rows.length;
    one('[data-action=prev]', reader).disabled = index === 0;
    one('[data-action=next]', reader).disabled = index === rows.length - 1;
  }

  function reveal(reader, target) {
    const bounds = target.getBoundingClientRect();
    const top = one('.reading-status', reader).getBoundingClientRect().bottom;
    const bottom = window.innerHeight - 32;
    if (bounds.top < top || bounds.bottom > bottom) {
      const pane = reader.classList.contains('writing') ? reader : window;
      pane.scrollBy(0, bounds.top - top - 18);
    }
  }

  function goTo(reader, row, scroll = true) {
    if (!row) return;
    currentRow(reader)?.classList.remove('current');
    row.classList.add('current');
    position(reader);
    if (scroll) reveal(reader, row);
  }

  function step(reader, amount) {
    const rows = activeRows(reader);
    goTo(reader, rows[rows.indexOf(currentRow(reader)) + amount]);
  }

  function check(reader, row) {
    reader.dataset.changed = 'true';
    const done = row.classList.toggle('written');
    one('.row-check', row).setAttribute('aria-pressed', String(done));
    goTo(reader, row, false);
    if (done) step(reader, 1);
  }

  function resize(reader, delta) {
    const focus = reader.classList.contains('writing');
    const size = Math.max(15, Math.min(34, (focus ? focusSize : normalSize) + delta));
    if (focus) focusSize = size;
    else normalSize = size;
    document.documentElement.style.setProperty(focus ? '--focus-size' : '--normal-size', size + 'px');
    requestAnimationFrame(() => reveal(reader, currentRow(reader)));
  }

  function setLabel(button, label) {
    if (!one('svg', button)) button.textContent = label;
    else {
      button.title = label;
      button.setAttribute('aria-label', label);
    }
  }

  function focusMode(reader) {
    const writing = reader.classList.toggle('writing');
    document.body.classList.toggle('reading-only', writing);
    setLabel(one('[data-action=focus]', reader), writing ? '退出专注  Esc' : '专注书写');
    if (writing) reader.scrollTop = 0;
    requestAnimationFrame(() => reveal(reader, currentRow(reader)));
  }

  function edit(reader, on) {
    reader.classList.toggle('editing', on);
    all('.answer-text', reader).forEach(el => {
      el.contentEditable = on ? 'plaintext-only' : 'false';
      el.spellcheck = false;
    });
    setLabel(one('[data-action=edit]', reader), on ? '结束修改' : '修改文字');
    if (on) one('.answer-text', currentRow(reader)).focus();
  }

  function switchView(reader, button) {
    all('.answer-section', reader).forEach(panel => panel.hidden = panel.dataset.mode !== button.dataset.view);
    all('[data-action=mode]', reader).forEach(tab => tab.setAttribute('aria-pressed', String(tab === button)));
    goTo(reader, currentRow(reader));
  }

  // 暂存的是阅读页的副本，包括手改文字与三个视图各自的标记。
  function showSaved() {
    const select = one('#saved-choice');
    const counter = one('#main_tabs [data-value=saved] .shelf-count');
    if (counter) counter.textContent = select.options.length ? ' ' + select.options.length : '';
    one('#shelf-empty').hidden = select.options.length > 0;
    one('#shelf-controls').hidden = !select.options.length;
    all('#saved-reader .reader').forEach(item => item.hidden = item.id !== select.value);
  }

  function save(reader, auto = false) {
    delete reader.dataset.changed;
    const copy = reader.cloneNode(true);
    const select = one('#saved-choice');
    serial += 1;
    copy.id = 'saved-' + serial;
    copy.classList.remove('writing');
    setLabel(one('[data-action=focus]', copy), '专注书写');
    edit(copy, false);
    position(copy);
    one('#saved-reader').prepend(copy);
    const label = (auto ? '自动暂存  ' : '') + serial + '   ' + reader.dataset.label;
    select.add(new Option(label, copy.id), 0);
    select.selectedIndex = 0;
    showSaved();
    if (auto) return;
    const button = one('[data-action=save]', reader);
    const labelBefore = '暂存本题';
    button.classList.add('just-saved');
    setLabel(button, '已暂存 ' + serial);
    setTimeout(() => {
      button.classList.remove('just-saved');
      setLabel(button, labelBefore);
    }, 1800);
  }

  function removeSaved() {
    const select = one('#saved-choice');
    document.getElementById(select.value)?.remove();
    select.remove(select.selectedIndex);
    showSaved();
  }

  // RStudio 窄窗口把参数排在答案上方。运行或切页后让结果紧贴页眉。
  function showResult() {
    const tabs = one('#main_tabs');
    const header = one('.main-header');
    const offset = tabs.getBoundingClientRect().top + window.scrollY - header.offsetHeight;
    window.scrollTo(0, Math.max(0, offset));
  }

  function showPlace() {
    const reader = all('.result-col .reader').find(el => el.getClientRects().length);
    if (reader) reveal(reader, currentRow(reader));
  }

  function askAbout(reader) {
    const quote = one('.answer-text', currentRow(reader)).textContent.trim();
    if (reader.classList.contains('writing')) focusMode(reader);
    document.dispatchEvent(new CustomEvent('exam:question', {
      detail: '请结合这次分析解释下面这段话，并说明数字从哪里来。\n' + quote
    }));
  }

  // 筛选只改变目录，当前表和行选择保持原样。
  function filterTables(value) {
    const query = value.trim().toLowerCase();
    const groups = all('#table_choice .table-group');
    for (const group of groups) {
      const wholeGroup = one('.table-category', group).textContent.includes(query);
      const items = all('.table-link', group);
      for (const item of items) {
        const name = item.textContent + ' ' + one('input', item).value;
        item.hidden = !wholeGroup && !name.toLowerCase().includes(query);
      }
      group.hidden = items.every(item => item.hidden);
    }
    one('#table_choice .table-empty').hidden = groups.some(group => !group.hidden);
    one('#table_choice').scrollTop = 0;
  }

  function stepTable(delta) {
    const items = all('#table_choice .table-link:not([hidden]) input');
    if (!items.length) return;
    const current = items.findIndex(input => input.checked);
    const start = current < 0 && delta < 0 ? 0 : current;
    const index = delta ? (start + delta + items.length) % items.length : 0;
    items[index].click();
    items[index].closest('label').scrollIntoView({block:'nearest'});
  }

  document.addEventListener('keydown', event => {
    if (!event.target.matches('.table-filter') || event.isComposing || event.keyCode === 229) return;
    if (event.key === 'Enter') {
      event.preventDefault();
      stepTable(0);
    }
  });

  document.addEventListener('input', e => {
    if (e.target.matches('.table-filter')) filterTables(e.target.value);
    if (e.target.matches('.answer-text')) e.target.closest('.reader').dataset.changed = 'true';
  });
  document.addEventListener('change', e => {
    if (e.target.name === 'table_choice') {
      one('.table-title strong').textContent = e.target.nextElementSibling.textContent;
    }
    if (e.target.id === 'saved-choice') {
      showSaved();
      requestAnimationFrame(showPlace);
    }
    if (e.target.matches('.reading-jump')) {
      const reader = e.target.closest('.reader');
      goTo(reader, activeRows(reader)[e.target.selectedIndex]);
      e.target.blur();
    }
  });
  document.addEventListener('click', e => {
    if (e.target.closest('.result-top')) return showResult();
    const jump = e.target.closest('[data-plot-target]');
    if (jump) {
      const target = document.getElementById(jump.dataset.plotTarget).closest('.card');
      const top = target.getBoundingClientRect().top;
      window.scrollBy(0, top - one('.main-header').offsetHeight - jump.parentElement.offsetHeight);
      if (e.detail > 0) jump.blur();
      return;
    }
    const stepper = e.target.closest('[data-table-step]');
    if (stepper) return stepTable(Number(stepper.dataset.tableStep));
    const button = e.target.closest('[data-action]');
    const action = button?.dataset.action;
    if (action === 'remove') return removeSaved();
    const reader = e.target.closest('.reader');
    if (!reader) return;
    const row = e.target.closest('.answer-row');
    if (!action && row) return goTo(reader, row, false);
    if (!action) return;
    const actions = {
      done: () => check(reader, row),
      next: () => step(reader, 1),
      prev: () => step(reader, -1),
      larger: () => resize(reader, 1),
      smaller: () => resize(reader, -1),
      focus: () => focusMode(reader),
      mode: () => switchView(reader, button),
      save: () => save(reader),
      ask: () => askAbout(reader),
      augment: () => Shiny.setInputValue('open_augment', Date.now(), {priority: 'event'}),
      edit: () => edit(reader, !reader.classList.contains('editing')),
      reset: () => {
        activeRows(reader).forEach(item => {
          item.classList.remove('written');
          one('.row-check', item).setAttribute('aria-pressed', 'false');
        });
        goTo(reader, activeRows(reader)[0]);
      }
    };
    actions[action]?.();
    if (e.detail > 0) button.blur();
  });

  document.addEventListener('keydown', e => {
    // 部分输入法确认候选词时已结束组合输入，但仍会送出键码 229。
    if (e.isComposing || e.keyCode === 229 || e.defaultPrevented) return;
    const focused = one('.reader.writing');
    if (e.key === 'Escape' && focused) {
      e.preventDefault();
      focusMode(focused);
      return;
    }
    if (e.key === 'Enter' && e.target.id === 'qa-question' && !focused) {
      if (e.shiftKey || e.altKey) return;
      e.preventDefault();
      const send = one('#qa-send');
      if (e.repeat || !send.offsetWidth || !e.target.value.trim()) return;
      // 先提交输入框的即时值，不等 Shiny 的键入延迟。
      e.target.dispatchEvent(new Event('change', { bubbles: true }));
      send.click();
      return;
    }
    if ((e.ctrlKey || e.metaKey) && e.key === 'Enter' && !focused) {
      e.preventDefault();
      if (!e.target.closest('#qa-panel')) one('#run_btn')?.click();
      return;
    }
    if (e.ctrlKey || e.altKey || e.metaKey || e.shiftKey) return;
    if (e.target.closest('input, select, textarea, [contenteditable="plaintext-only"], .selectize-control, .dropdown-menu')) return;
    if (e.key === ' ' && e.target.closest('button, a, summary')) return;
    if (e.target.closest('#qa-panel')) return;
    const reader = focused || all('.result-col .reader').find(el => el.getClientRects().length);
    if (!reader || !['ArrowDown', 'ArrowUp', ' '].includes(e.key)) return;
    e.preventDefault();
    if (e.key === ' ' && e.repeat) return;
    if (e.key === ' ') check(reader, currentRow(reader));
    else step(reader, e.key === 'ArrowDown' ? 1 : -1);
  });

  function setupMenu() {
    const menu = one('.main-sidebar');
    const button = one('.main-header [data-widget="pushmenu"]');
    const narrow = window.matchMedia('(max-width: 991.98px)');
    button.setAttribute('role', 'button');
    button.setAttribute('aria-label', '切换分析菜单');
    button.setAttribute('aria-controls', menu.id);
    const sync = () => {
      const classes = document.body.classList;
      const open = narrow.matches ? classes.contains('sidebar-open') : !classes.contains('sidebar-collapse');
      button.setAttribute('aria-expanded', String(open));
      menu.inert = !open;
    };
    // bs4Dash 也会在点击遮罩和调整窗口时改变菜单状态。
    new MutationObserver(sync).observe(document.body, { attributes: true, attributeFilter: ['class'] });
    narrow.addEventListener('change', sync);
    sync();

    const closeDrawer = () => {
      if (!narrow.matches || !document.body.classList.contains('sidebar-open')) return;
      button.click();
      button.focus({ preventScroll: true });
    };
    menu.addEventListener('click', e => {
      if (e.target.closest('.nav-sidebar .nav-link')) closeDrawer();
    });
    button.addEventListener('keydown', e => {
      if (e.key !== ' ') return;
      e.preventDefault();
      if (!e.repeat) button.click();
    });
    document.addEventListener('keydown', e => {
      if (e.key === 'Escape') closeDrawer();
    });
  }

  document.addEventListener('DOMContentLoaded', () => {
    setupMenu();
    Shiny.addCustomMessageHandler('answerReady', ready => {
      if (!ready) return;
      document.body.classList.remove('reading-only');
      requestAnimationFrame(() => {
        showResult();
        if (document.activeElement.closest('.config-col')) document.activeElement.blur();
      });
    });
    $(document).on('shown.bs.tab', '#main_tabs a', () => {
      requestAnimationFrame(showResult);
      requestAnimationFrame(showPlace);
    });
    $(document).on('shiny:value', e => {
      // Shiny 替换上题之前，只保留已经动笔或修改过的版本。
      if (e.name === 'report_ui') {
        const previous = one('#report_ui .reader[data-changed=true]');
        if (previous) save(previous, true);
      }
      if (e.name === 'report_ui') requestAnimationFrame(() => {
        const reader = one('#report_ui .reader');
        if (reader) position(reader);
        if (!one('.reader.writing')) document.body.classList.remove('reading-only');
      });
      if (e.name === 'method_controls') {
        const scroll = one('.setting-scroll');
        if (scroll) scroll.scrollTop = 0;
      }
    });
  });
})();
