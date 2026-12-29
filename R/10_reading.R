# 卷面短答供控制台和 Shiny 共用。详细推理、方程和个案表独立查阅。
# 返回以小题为名的字符向量，每一项可独立书写。
exam_brief <- function(res) {
  if (res$module %in% reg_modules || startsWith(res$module, "hw")) {
    brief <- regression_brief(res)
  } else {
    brief <- res$meta$brief
  }
  if (!length(brief)) {
    brief <- strsplit(res$report_text, "\n\n", fixed = TRUE)[[1]]
    names(brief) <- paste("要点", seq_along(brief))
  }
  brief <- brief[!is.na(brief) & nzchar(brief)]
  if (res$module %in% mv_modules && length(res$meta$excluded)) {
    removed <- paste0("本次分析排除原表第 ", paste(res$meta$excluded, collapse = "、"), " 行。")
    brief <- c(样本 = removed, brief)
  }
  exam_prose(brief)
}

# 去掉模板连接中文名称时留下的空格，保留英文术语和数字前后的间距。
exam_prose <- function(text) {
  gsub("(?<=[\\p{Han}）]) +(?=\\p{Han})", "", text, perl = TRUE)
}

# 换行样式由阅读模式决定。数值和单位保持在同一行，避免负号或小数部分折到下一行。
answer_line <- function(text) {
  pattern <- "(?<![A-Za-z0-9_])([+−-]?\\d+(?:\\.\\d+)?(?:[eE][+-]?\\d+)?(?:%|°| ?(?:倍|例|人|组|项|类|个|名|条|行|家|所|朵|天)|×[A-Za-z0-9_.]+)?)"
  safe <- htmltools::htmlEscape(exam_prose(text))
  marked <- gsub(pattern, '<span class="number">\\1</span>', safe, perl = TRUE)
  shiny::HTML(marked)
}

reader_button <- function(action, text, title = text, ...) {
  shiny::tags$button(type = "button", `data-action` = action, title = title, text, ...)
}

answer_section <- function(parts, mode, hidden = FALSE) {
  labels <- names(parts)
  if (is.null(labels)) labels <- rep("", length(parts))
  labels[labels == "待判样品逐例结论"] <- "待判结果明细"
  # 每条方程、每个判别规则和每类成员均可独立标记。
  # 长段只在完整句子后换行，避免把小数与检验结果拆开。
  lines <- lapply(unname(parts), function(part) {
    if (nchar(part) > 150L && !grepl("\n", part, fixed = TRUE)) {
      part <- gsub("。(?=.)", "。\n", part, perl = TRUE)
    }
    strsplit(part, "\n", fixed = TRUE)[[1]]
  })
  labels <- rep(labels, lengths(lines))
  parts <- unlist(lines, use.names = FALSE)
  rows <- lapply(seq_along(parts), function(i) {
    shiny::tags$article(class = paste("answer-row", if (i == 1L) "current"),
      reader_button("done", sprintf("%02d", i), "标记已写，再点取消", class = "row-check",
                    `aria-pressed` = "false"),
      shiny::div(class = "answer-content",
        if (nzchar(labels[i])) shiny::h4(labels[i]),
        shiny::div(class = "answer-text", answer_line(unname(parts[i])))))
  })
  shiny::div(class = "answer-section", `data-mode` = mode,
             hidden = if (hidden) "hidden", rows)
}

# 一个阅读面板对应一次分析。所有交互标记都留在会话内，不触发重新拟合。
answer_reader <- function(res, time, metrics) {
  brief <- exam_brief(res)
  detail <- strsplit(res$report_text, "\n\n", fixed = TRUE)[[1]]
  extras <- exam_fragments(res)
  source <- if (length(res$meta$source_name)) basename(res$meta$source_name) else "当前数据"
  modes <- c(简答 = "brief", 详解 = "detail", if (length(extras)) c("公式与明细" = "extra"))
  reading_panel(res$title, source, time, brief, modes, detail, extras, metrics,
                augment = !is.null(res$meta$augmented))
}

# 模型回答与统计结果使用同一套逐段书写、字号、手改与暂存功能。
reading_panel <- function(title, source, time, brief, modes, detail = NULL, extras = NULL,
                          metrics = NULL, augment = FALSE, qa = FALSE) {
  control <- function(action, label, title = label, ...) {
    if (!qa) return(reader_button(action, label, title, ...))
    glyph <- if (action == "next") "next_step" else action
    reader_button(action, .qa_icon(glyph), title, `aria-label` = label, ...)
  }
  heading <- paste(c(title, source, if (!qa) format(time, "%H:%M:%S")), collapse = " · ")
  tools <- shiny::div(class = "reading-tools",
    control("smaller", "A−", "缩小字号"),
    control("larger", "A+", "放大字号"),
    control("focus", "专注书写", "隐藏设置，按 Esc 退出", class = "focus-button"))

  shiny::div(class = if (qa) "reader qa-reader" else "reader", `data-label` = heading,
    shiny::div(class = "reading-width",
      shiny::div(class = "reading-top",
        shiny::h2(title),
        shiny::div(class = "reading-actions",
          if (!qa) control("ask", "问这段", "把当前段落带到本题问答，可编辑后发送"),
          if (augment) control("augment", "接着分析"),
          control("save", if (qa) "暂存回答" else "暂存本题", "保留本次答题内容和书写位置"),
          shiny::span(class = "saved-file", source))),
      if (length(metrics)) shiny::div(class = "metrics", lapply(metrics, function(k) {
        shiny::div(shiny::span(k$title), shiny::strong(k$value))
      })),
      if (!qa) shiny::div(class = "reader-bar",
        shiny::div(class = "reading-tabs", lapply(seq_along(modes), function(i) {
          control("mode", names(modes)[i], `data-view` = modes[i],
                        `aria-pressed` = if (i == 1L) "true" else "false")
        })),
        tools),
      shiny::div(class = "reading-status",
        shiny::span(class = "reading-help", "点文字定位 · ↑ ↓ 换段 · 空格标记已写"),
        shiny::tags$select(class = "reading-jump", `aria-label` = "跳转到段落", title = "跳转到段落", hidden = "hidden"),
        shiny::span(class = "reading-position", sprintf("已写 0 / %d", length(brief))),
        control("prev", "上一段"),
        control("next", "下一段"),
        if (qa) tools),
      answer_section(brief, "brief"),
      if (length(detail)) answer_section(detail, "detail", TRUE),
      if (length(extras)) answer_section(extras, "extra", TRUE),
      shiny::div(class = "reading-end",
        if (qa) control("follow", "继续追问"),
        control("edit", "修改文字", "直接在对应段落里修改"),
        control("reset", "重置进度", "取消本页的已写标记，保留文字"))))
}
