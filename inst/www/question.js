// 开合、拖动与缩放只改变浮窗的布局，不重建对话和输入框。
document.addEventListener('DOMContentLoaded', () => {
  const el = name => document.getElementById('qa-' + name);
  const panel = el('panel');
  const launch = el('launch');
  const expand = el('expand');
  const field = el('question');
  const navigation = panel.querySelectorAll('.qa-heading [data-qa]');
  const scroll = el('scroll');
  const margin = 8;
  const minTallHeight = 235;
  let drag;
  let previousFocus;
  let view = 'chat';
  let chatPosition = 0;
  let hasAnswer = false;
  let manualHeight = false;
  let savedSize;

  // 回答从纯文本开始。只解析 Markdown 和受限数学公式，不加载模型给出的图片。
  let markdown;
  function renderAnswer(node) {
    if (node.dataset.rendered) return;
    node.dataset.rendered = 'true';
    try {
      if (!markdown) {
        markdown = window.markdownit({ html: false, breaks: true, linkify: false });
        markdown.validateLink = url => /^https?:\/\//i.test(url);
        markdown.renderer.rules.image = (tokens, i) => markdown.utils.escapeHtml(tokens[i].content);
        markdown.renderer.rules.table_open = () => '<div class="qa-table"><table>';
        markdown.renderer.rules.table_close = () => '</table></div>';
        if (window.texmath && window.katex) {
          markdown.use(window.texmath, {
            engine: window.katex,
            delimiters: ['brackets', 'dollars'],
            katexOptions: { trust: false, maxExpand: 500, maxSize: 12, throwOnError: false }
          });
        }
      }
      node.innerHTML = markdown.render(node.textContent);
      node.querySelectorAll('a').forEach(link => {
        link.target = '_blank';
        link.rel = 'noopener noreferrer';
      });
      node.classList.add('qa-rendered');
    } catch {
      // 解析不完整的回复时保留原文。
    }
  }
  new MutationObserver(() => {
    const answer = el('answer').querySelector('.qa-markdown:not([data-rendered])');
    if (!answer) return;
    renderAnswer(answer);
    el('scroll').scrollTop = 0;
  }).observe(el('answer'), { childList: true, subtree: true });
  el('earlier').addEventListener('toggle', e => {
    if (!e.target.open) return;
    const answer = e.target.querySelector('.qa-markdown');
    if (answer) renderAnswer(answer);
  }, true);

  const clamp = (x, min, max) => Math.max(min, Math.min(x, max));
  function place(x, y) {
    panel.style.left = clamp(x, margin, innerWidth - panel.offsetWidth - margin) + 'px';
    panel.style.top = clamp(y, margin, innerHeight - panel.offsetHeight - margin) + 'px';
    panel.style.right = 'auto';
    panel.style.bottom = 'auto';
  }
  function fit() {
    if (!panel.hidden && panel.style.left) place(panel.offsetLeft, panel.offsetTop);
  }
  function scale(large) {
    if (large) {
      savedSize = panel.style.cssText;
      panel.style.cssText = '';
    } else {
      panel.style.cssText = savedSize || '';
    }
    panel.classList.toggle('qa-large', large);
    expand.title = large ? '还原浮窗' : '放大浮窗';
    expand.setAttribute('aria-label', expand.title);
    expand.setAttribute('aria-pressed', String(large));
    fit();
  }
  function showView(name) {
    if (view === 'chat' && name !== 'chat') chatPosition = scroll.scrollTop;
    view = name;
    const tall = name !== 'chat' || hasAnswer;
    const wasCompact = panel.offsetHeight < minTallHeight;
    panel.classList.toggle('qa-tall', tall);
    if (tall && manualHeight && wasCompact && !panel.hidden) {
      panel.style.height = '';
      manualHeight = false;
    }
    if (!tall && !manualHeight) panel.style.height = '';
    panel.classList.toggle('qa-fit', name !== 'chat' && !manualHeight);
    panel.querySelectorAll('.qa-view').forEach(node => {
      node.hidden = node.id !== 'qa-' + name;
    });
    navigation.forEach(button => {
      if (button.dataset.qa === 'chat') button.hidden = name === 'chat';
      else button.setAttribute('aria-pressed', String(button.dataset.qa === name));
    });
    scroll.scrollTop = name === 'chat' ? chatPosition : 0;
    fit();
    $(panel).trigger('shown');
  }
  function returnToChat() {
    showView('chat');
    field.focus({ preventScroll: true });
  }
  function markUnread(unread) {
    launch.classList.toggle('qa-unread', unread);
    launch.title = unread ? '查看新回答' : '本题问答';
    launch.setAttribute('aria-label', launch.title);
  }
  function open() {
    if (!panel.hidden) return;
    previousFocus = document.activeElement;
    panel.hidden = false;
    launch.hidden = true;
    launch.setAttribute('aria-expanded', 'true');
    markUnread(false);
    fit();
    $(panel).trigger('shown');
    if (view === 'chat') field.focus({ preventScroll: true });
  }
  function hide() {
    panel.hidden = true;
    launch.hidden = false;
    launch.setAttribute('aria-expanded', 'false');
    $(panel).trigger('hidden');
    const target = previousFocus?.offsetWidth && previousFocus !== document.body ? previousFocus : launch;
    target.focus({ preventScroll: true });
  }

  showView('chat');
  launch.addEventListener('click', open);
  el('hide').addEventListener('click', hide);
  expand.addEventListener('click', () => scale(!panel.classList.contains('qa-large')));
  // 标题栏的空白处都可以拖动。双击只重置布局，保留对话、草稿和当前视图。
  panel.querySelector('.qa-heading').addEventListener('dblclick', e => {
    if (e.target.closest('button')) return;
    savedSize = '';
    manualHeight = false;
    panel.classList.toggle('qa-fit', view !== 'chat');
    scale(false);
  });
  panel.addEventListener('pointerdown', e => {
    if (!e.isPrimary || e.button !== 0 || e.target.closest('button')) return;
    const grip = e.target.closest('.qa-heading, .qa-grip');
    if (!grip) return;
    e.preventDefault();
    const box = panel.getBoundingClientRect();
    if (panel.classList.contains('qa-large')) {
      scale(false);
      panel.style.width = box.width + 'px';
      panel.style.height = box.height + 'px';
      place(box.left, box.top);
    }
    drag = { x: e.clientX, y: e.clientY, box, side: grip.dataset.side || '' };
    grip.setPointerCapture(e.pointerId);
  });
  panel.addEventListener('pointermove', e => {
    if (!drag) return;
    const { box, side } = drag;
    const dx = e.clientX - drag.x;
    const dy = e.clientY - drag.y;
    if (!side) return place(box.left + dx, box.top + dy);
    const minW = Math.min(330, innerWidth - margin * 2);
    const minimum = hasAnswer || view !== 'chat' ? minTallHeight : 122;
    const minH = Math.min(minimum, box.height, innerHeight - margin * 2);
    const left = side.includes('w') ? clamp(box.left + dx, margin, box.right - minW) : box.left;
    const top = side.includes('n') ? clamp(box.top + dy, margin, box.bottom - minH) : box.top;
    const right = side.includes('e') ? clamp(box.right + dx, left + minW, innerWidth - margin) : box.right;
    const bottom = side.includes('s') ? clamp(box.bottom + dy, top + minH, innerHeight - margin) : box.bottom;
    if (/[ew]/.test(side)) panel.style.width = right - left + 'px';
    if (/[ns]/.test(side)) {
      manualHeight = true;
      panel.classList.remove('qa-fit');
      panel.style.height = bottom - top + 'px';
    }
    place(left, top);
  });
  panel.addEventListener('lostpointercapture', () => { drag = null; });
  window.addEventListener('resize', fit);
  new ResizeObserver(() => {
    panel.classList.toggle('qa-roomy', panel.offsetHeight >= 240);
    fit();
  }).observe(panel);
  document.addEventListener('keydown', e => {
    if (e.key !== 'Escape' || e.defaultPrevented || e.isComposing || panel.hidden) return;
    if (document.body.classList.contains('reading-only')) return;
    if (view !== 'chat') returnToChat();
    else hide();
  });

  function quote(text, table = '') {
    open();
    returnToChat();
    Shiny.setInputValue('qa-quote', { text, table }, { priority: 'event' });
  }
  document.addEventListener('exam:question', e => quote(e.detail));
  document.addEventListener('click', e => {
    if (e.target.closest('#ask-table')) {
      quote('请解释这张统计表中的关键数字，并写出本题的结论。', document.querySelector('#table_choice input:checked').value);
    }
    const thread = e.target.closest('.qa-choice');
    if (thread) Shiny.setInputValue('qa-choose', thread.dataset.thread, { priority: 'event' });
    const suggestion = e.target.closest('.qa-suggestion');
    if (suggestion) {
      field.value = suggestion.textContent;
      field.dispatchEvent(new Event('change', { bubbles: true }));
      field.focus({ preventScroll: true });
    }
  });

  navigation.forEach(button => button.addEventListener('click', () => {
    const next = button.dataset.qa;
    if (view === next || next === 'chat') returnToChat();
    showView(next);
  }));

  // 展开后通知 Shiny 刷新预览和提示，避免读到收起前的内容。
  panel.querySelectorAll('.qa-option').forEach(section => {
    section.addEventListener('toggle', () => {
      $(section).trigger(section.open ? 'shown' : 'hidden');
      if (!section.open || view !== 'settings') return;
      const box = section.getBoundingClientRect();
      const bounds = scroll.getBoundingClientRect();
      if (box.bottom > bounds.bottom) {
        scroll.scrollTop += Math.min(box.top - bounds.top, box.bottom - bounds.bottom);
      }
    });
  });

  // 自定义地址改变时，不把原来输入的密钥带给新的服务。
  panel.querySelectorAll('input[type=password]').forEach(input => input.autocomplete = 'off');
  function clearKey(input) {
    if (!input.value) return;
    input.value = '';
    input.dispatchEvent(new Event('change', { bubbles: true }));
  }
  el('base').addEventListener('input', () => clearKey(el('custom_key')));
  el('profile').addEventListener('change', () => {
    panel.querySelectorAll('input[type=password]').forEach(clearKey);
  });
  function updateSettings() {
    const toolsOn = el('use_tools').checked;
    const table = el('table');
    el('service_name').textContent = el('provider').selectedOptions[0]?.textContent || '';
    el('attachment').textContent = table.value ? table.selectedOptions[0].textContent : '';
    const settings = panel.querySelector('[data-qa=settings]');
    const states = ['设置'];
    if (toolsOn) states.push(el('allow_r').checked ? '已允许执行 R 代码' : '已允许调用工具');
    if (table.value) states.push('已附表');
    settings.title = states.join(' · ');
    settings.classList.toggle('qa-active', states.length > 1);
  }
  $(el('provider')).add(el('use_tools')).add(el('allow_r')).add(el('table')).on('change', updateSettings);
  updateSettings();

  Shiny.addCustomMessageHandler('qaView', name => {
    if (name === 'answer' || name === 'new') {
      hasAnswer = name === 'answer';
      chatPosition = 0;
    }
    if (name === 'settings') el('api').open = true;
    showView(name === 'settings' ? name : 'chat');
    if (name === 'new' && !panel.hidden) field.focus({ preventScroll: true });
    if (panel.hidden && name === 'answer') markUnread(true);
  });
  $(document).on('shiny:value', e => {
    if (e.name === 'qa-status') requestAnimationFrame(fit);
  });
});
