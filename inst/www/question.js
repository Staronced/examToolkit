// 开合、拖动与缩放只改变浮窗的布局，不重建对话和输入框。
document.addEventListener('DOMContentLoaded', () => {
  const el = name => document.getElementById('qa-' + name);
  const panel = el('panel');
  const launch = el('launch');
  const expand = el('expand');
  const field = el('question');
  const tools = panel.querySelectorAll('.qa-actions [data-qa]');
  const margin = 8;
  let drag;
  let previousFocus;
  let view = 'chat';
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
    view = name;
    const tall = name !== 'chat' || hasAnswer;
    const wasCompact = panel.offsetHeight < 260;
    panel.classList.toggle('qa-tall', tall);
    if (tall && manualHeight && wasCompact && !panel.hidden) {
      panel.style.height = '';
      manualHeight = false;
    }
    if (!tall && !manualHeight) panel.style.height = '';
    panel.querySelectorAll('.qa-view').forEach(node => {
      node.hidden = node.id !== 'qa-' + name;
    });
    tools.forEach(button => button.setAttribute('aria-pressed', String(button.dataset.qa === name)));
    el('scroll').scrollTop = 0;
    fit();
    $(panel).trigger('shown');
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

  launch.addEventListener('click', open);
  el('hide').addEventListener('click', hide);
  expand.addEventListener('click', () => scale(!panel.classList.contains('qa-large')));
  panel.addEventListener('pointerdown', e => {
    const grip = e.target.closest('#qa-handle, .qa-grip');
    if (!grip || e.button !== 0 || !e.isPrimary) return;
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
    const minH = Math.min(hasAnswer || view !== 'chat' ? 275 : 154, innerHeight - margin * 2);
    const left = side.includes('w') ? clamp(box.left + dx, margin, box.right - minW) : box.left;
    const top = side.includes('n') ? clamp(box.top + dy, margin, box.bottom - minH) : box.top;
    const right = side.includes('e') ? clamp(box.right + dx, left + minW, innerWidth - margin) : box.right;
    const bottom = side.includes('s') ? clamp(box.bottom + dy, top + minH, innerHeight - margin) : box.bottom;
    if (/[ew]/.test(side)) panel.style.width = right - left + 'px';
    if (/[ns]/.test(side)) {
      manualHeight = true;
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
    if (view !== 'chat') showView('chat');
    else hide();
  });

  function quote(text, table = '') {
    open();
    showView('chat');
    Shiny.setInputValue('qa-quote', { text, table }, { priority: 'event' });
    field.focus({ preventScroll: true });
  }
  document.addEventListener('exam:question', e => quote(e.detail));
  document.addEventListener('click', e => {
    if (e.target.closest('#ask-table')) {
      quote('请解释这张统计表中的关键数字，并写出本题的结论。', document.getElementById('table_choice').value);
    }
    const button = e.target.closest('#qa-panel [data-qa]');
    if (button) showView(button.dataset.qa === view ? 'chat' : button.dataset.qa);
    const thread = e.target.closest('.qa-choice');
    if (thread) Shiny.setInputValue('qa-choose', thread.dataset.thread, { priority: 'event' });
    const suggestion = e.target.closest('.qa-suggestion');
    if (suggestion) {
      field.value = suggestion.textContent;
      field.dispatchEvent(new Event('change', { bubbles: true }));
      field.focus({ preventScroll: true });
    }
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
  el('use_tools').addEventListener('change', e => {
    const button = panel.querySelector('[data-qa=tools]');
    button.classList.toggle('qa-enabled', e.target.checked);
    button.title = e.target.checked ? '本地 R 工具已开启' : '本地 R 工具';
  });
  Shiny.addCustomMessageHandler('qaView', name => {
    if (name === 'answer' || name === 'new') hasAnswer = name === 'answer';
    showView(name === 'settings' ? name : 'chat');
    if (name === 'new' && !panel.hidden) field.focus({ preventScroll: true });
    if (panel.hidden && name === 'answer') markUnread(true);
  });
  $(document).on('shiny:value', e => {
    if (e.name === 'qa-status') requestAnimationFrame(fit);
  });
  $(document).on('shiny:inputchanged', e => {
    if (e.name === 'qa-table') {
      const button = panel.querySelector('[data-qa=materials]');
      button.classList.toggle('qa-attached', Boolean(e.value));
      button.title = e.value ? '已附表，点击核对发送内容' : '附表与发送预览';
    }
  });
});
