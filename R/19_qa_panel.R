# 内嵌单色线图，不依赖外部字体或网络。图标名称由调用处给出。
.qa_icon <- function(name) {
  path <- switch(name,
    move = "M12 3v18M3 12h18M9 6l3-3 3 3M9 18l3 3 3-3M6 9l-3 3 3 3M18 9l3 3-3 3",
    back = "M20 12H4m7-7-7 7 7 7",
    new = "M8 19.5 3 22l1.4-5A9.5 9.5 0 1 1 8 19.5Z M8 11.5h8M12 7.5v8",
    threads = "M3 4v5h5 M3.5 9a9 9 0 1 1-.2 5.5 M12 7v5l3.5 2",
    settings = paste0(
      "M10 2h4l.6 2.6 2.5 1.5 2.6-.8 2 3.4-2 1.9v2.8l2 1.9-2 3.4-2.6-.8-2.5 1.5-.6 2.6h-4",
      "l-.6-2.6-2.5-1.5-2.6.8-2-3.4 2-1.9v-2.8l-2-1.9 2-3.4 2.6.8 2.5-1.5Z M15.5 12a3.5 3.5 0 1 1-7 0 3.5 3.5 0 1 1 7 0"),
    api = "M14.5 14a6 6 0 1 0-4.5-4.5L3 16.5V21h4v-3h3v-2l2-2Z M16.5 7.5h.1",
    tools = "M14.5 3A6 6 0 0 0 9 11L3.5 16.5a2.8 2.8 0 0 0 4 4L13 15a6 6 0 0 0 8-7l-4 4-4-4 4-4a6 6 0 0 0-2.5-1Z",
    materials = "M6 3h8l5 5v13H5V3Z M14 3v5h5 M9 12h6 M9 16h5",
    edge = "M15.5 5 8.5 12l7 7",
    send = "M12 19V5m-7 7 7-7 7 7",
    stop = "M6.5 6.5h11v11h-11Z",
    expand = "M4 9V5a1 1 0 0 1 1-1h4 M15 4h4a1 1 0 0 1 1 1v4 M20 15v4a1 1 0 0 1-1 1h-4 M9 20H5a1 1 0 0 1-1-1v-4",
    hide = "M5 12h14",
    bubble = "M12 3C6.5 3 2 6.8 2 11.5c0 2.1.9 4 2.4 5.5L3 21l5-1.7c1.2.5 2.6.7 4 .7 5.5 0 10-3.8 10-8.5S17.5 3 12 3Z M8 11.5h.1 M12 11.5h.1 M16 11.5h.1"
  )
  htmltools::tag("svg", list(viewBox = "0 0 24 24", width = 20, height = 20,
    fill = if (name == "stop") "currentColor" else "none", stroke = "currentColor",
    `stroke-width` = if (name == "send") 2.1 else 1.75, `stroke-linecap` = "round",
    `stroke-linejoin` = "round", `aria-hidden` = "true", focusable = "false",
    htmltools::tag("path", list(d = path))))
}

# 只预填格式正确的地址，避免在页面上显示误填在地址中的密钥。
.qa_default_base <- function() {
  base <- trimws(Sys.getenv("EXAMTOOLKIT_BASE_URL"))
  tryCatch({
    .qa_endpoint(base)
    base
  }, error = function(e) "")
}

# 标题栏保留一块独立的拖动区域，操作按钮不会触发移动。
.qa_heading <- function(ns) {
  view_button <- function(view, label, icon = view) {
    tags$button(type = "button", `data-qa` = view, `aria-controls` = ns(view),
                `aria-label` = label, title = label, .qa_icon(icon))
  }
  div(class = "qa-heading",
    view_button("chat", "返回对话", "back"),
    div(id = ns("handle"), title = "拖动可移动浮窗，双击恢复默认大小和位置", .qa_icon("move")),
    actionButton(ns("new"), .qa_icon("new"), `aria-label` = "新建会话", title = "按当前模块新建会话"),
    view_button("threads", "历史会话"),
    view_button("settings", "设置"),
    span(class = "qa-divider", `aria-hidden` = "true"),
    tags$button(id = ns("expand"), type = "button", `aria-pressed` = "false",
                `aria-label` = "放大浮窗", title = "放大浮窗", .qa_icon("expand")),
    tags$button(id = ns("hide"), type = "button", `aria-label` = "收起浮窗",
                title = "收起浮窗（Esc）", .qa_icon("hide")))
}

# 各分组始终保留在页面中，展开和收起不重置表单。
.qa_settings <- function(ns) {
  div(id = ns("settings"), class = "qa-view", hidden = "hidden",
    tags$details(id = ns("api"), class = "qa-option",
      tags$summary(.qa_icon("api"), "API 接口配置", span(id = ns("service_name"))),
      .qa_profile_form(ns)),
    div(class = "qa-tool-row",
      tags$details(id = ns("tools"), class = "qa-option",
        tags$summary(.qa_icon("tools"), "允许调用工具"),
        p(class = "qa-hint", textOutput(ns("tool_scope"), inline = TRUE)),
        shiny::conditionalPanel("input.use_tools", ns = ns,
          div(class = "qa-code-setting",
            checkboxInput(ns("allow_r"), "允许执行任意 R 代码和安装包", FALSE),
            p(class = "qa-hint", "仅对可信接口开启。模型生成的代码可读写本机文件、联网，运行输出会发回接口。")))),
      div(class = "qa-switch", checkboxInput(ns("use_tools"), "允许调用工具", FALSE))),
    tags$details(id = ns("materials"), class = "qa-option",
      tags$summary(.qa_icon("materials"), "发送内容", span(id = ns("attachment"))),
      shiny::conditionalPanel("output.can_attach", ns = ns,
        selectInput(ns("table"), "本次附加的统计表", choices = c("不附加" = ""), width = "100%", selectize = FALSE)),
      p(class = "qa-hint", "首问附上当前模块的材料，追问沿用原题和历史问答。附表和引用段落可能含个人信息，请核对后再发送。"),
      shiny::verbatimTextOutput(ns("preview"))))
}

# 浮窗始终挂在同一个 Shiny 会话中，收起和拖动均不重新创建输入框。
.qa_ui <- function(id) {
  ns <- shiny::NS(id)
  grips <- lapply(c("n","s","w","e","nw","ne","sw","se"), function(side) {
    span(class = "qa-grip", `data-side` = side, `aria-hidden` = "true")
  })
  tagList(
    tags$button(id = ns("launch"), type = "button", `aria-expanded` = "false",
                `aria-controls` = ns("panel"), `aria-label` = "本题问答", title = "本题问答",
                .qa_icon("edge"), .qa_icon("bubble")),
    tags$section(id = ns("panel"), class = "qa-panel", hidden = "hidden", `aria-label` = "本题问答",
      grips, .qa_heading(ns),
      div(id = ns("scroll"),
        div(id = ns("chat"), class = "qa-view",
          uiOutput(ns("answer")), uiOutput(ns("earlier")),
          shiny::conditionalPanel("!output.has_turns", ns = ns, uiOutput(ns("suggestions")))),
        .qa_settings(ns),
        div(id = ns("threads"), class = "qa-view", hidden = "hidden",
          tags$h3("历史会话"), uiOutput(ns("choices")),
          shiny::conditionalPanel("output.has_turns", ns = ns,
            actionButton(ns("clear"), "删除当前会话", class = "btn-soft-danger")))),
      div(class = "qa-compose",
        div(class = "qa-status", role = "status", textOutput(ns("status"), inline = TRUE)),
        shiny::textAreaInput(ns("question"), "你的问题", rows = 2, resize = "none", width = "100%",
                             placeholder = "针对本题提问…"),
        div(class = "qa-actions",
          shiny::conditionalPanel("!output.busy", ns = ns,
            actionButton(ns("send"), .qa_icon("send"),
                         `aria-label` = "发送问题")),
          shiny::conditionalPanel("output.busy", ns = ns,
            actionButton(ns("stop"), .qa_icon("stop"), title = "停止等待", `aria-label` = "停止等待"))))))
}

.qa_suggestions <- function(current) {
  if (is.null(current$res)) {
    items <- exam_guides[[current$module]]$items
    questions <- vapply(head(items, 2L), function(item) item$q, character(1))
  } else {
    questions <- c(.qa_questions(current$res), "把主要结果写成简短的卷面答案。")
  }
  div(class = "qa-suggestions",
    tags$h3("可以这样问"),
    lapply(questions, function(q) tags$button(type = "button", class = "btn-soft qa-suggestion", q)))
}

.qa_work_ui <- function(turn) {
  tagList(
    if (isTRUE(turn$fallback)) p(class = "qa-hint", "接口未接受工具请求，本轮已改用普通问答。"),
    if (length(turn$work)) tags$details(class = "qa-work",
      tags$summary(paste0("本地 R · ", paste(unique(vapply(turn$work, function(x) x$label, character(1))), collapse = "、"))),
      lapply(turn$work, function(item) {
        tags$pre(paste0(item$label, "\n", item$args, "\n\n", item$text))
      })))
}

# Shiny 先转义整段文本。浏览器用本地 Markdown 和公式组件排版，保留换行和缩进。
.qa_markdown <- function(turn) {
  tagList(div(class = "qa-markdown", turn$answer), .qa_work_ui(turn))
}

.qa_answer <- function(turn) {
  div(class = "qa-turn", div(class = "qa-prompt", turn$question), .qa_markdown(turn))
}

.qa_earlier <- function(turns) {
  if (length(turns) < 2L) return(NULL)
  div(class = "qa-earlier", tags$h3("此前的问答"),
      lapply(rev(head(turns, -1L)), function(turn) {
        tags$details(tags$summary(turn$question), .qa_markdown(turn))
      }))
}

.qa_choices <- function(threads, selected) {
  if (!length(threads)) return(p("还没有对话。发出第一个问题后，对话会保留在这里。"))
  lapply(rev(names(threads)), function(id) {
    thread <- threads[[id]]
    turns <- thread$turns
    tags$button(type = "button", class = "qa-choice", `data-thread` = id,
      `aria-pressed` = if (id == selected) "true" else "false",
      tags$strong(turns[[1L]]$question), span(length(turns), " 轮"))
  })
}

# 尚未运行时可问方法和设置。运行后默认附摘要，后续只追加主动指定的表。
.qa_materials <- function(current, first, table) {
  guide <- exam_guides[[current$module]]
  if (!first && !nzchar(table)) return("")
  if (is.null(current$res)) {
    return(paste(c(guide$title, "尚未运行主页面分析。", guide$when, guide$setup,
                   unlist(guide$items, use.names = FALSE)), collapse = "\n"))
  }
  if (first) return(paste(guide$title, guide$setup, .qa_context(current$res, table), sep = "\n"))
  .qa_table_text(current$res$tables[[table]], table, 6000L, attached = TRUE)
}

# 首问锁定原题。工具只在本地读数据与参数，不持有拟合对象或页面输入。
.qa_snapshot <- function(current) {
  if (is.null(current$res) && is.data.frame(current$data)) {
    return(list(module = current$module, data = current$data, spec = NULL, tables = list()))
  }
  snapshot <- current$snapshot
  if (is.null(snapshot) || is.null(current$res)) return(NULL)
  snapshot$tables <- .qa_query_tables(current$res)
  snapshot
}

.qa_server <- function(id, analysis, post = .qa_post, execute = .qa_execute) {
  shiny::moduleServer(id, function(input, output, session) {
    profiles <- .qa_profile_server(input, output, session)
    threads <- reactiveVal(list())
    active <- reactiveVal("")
    status <- reactiveVal("")
    progress <- reactiveVal("正在回答…")
    pending <- reactiveVal(NULL)
    serial <- 0L
    thread <- reactive(threads()[[active()]])
    same_topic <- reactive({
      original <- thread()
      current <- analysis()
      if (is.null(original)) return(TRUE)
      if (!identical(original$module, current$module) || !identical(original$time, current$time)) return(FALSE)
      !is.null(current$res) || identical(original$snapshot$data, current$data)
    })

    cancel <- function() {
      job <- shiny::isolate(pending())
      if (!is.null(job)) {
        pending(NULL)
        job$stop()
      }
    }
    session$onSessionEnded(cancel)
    # 代码权限只授予当前接口。关闭开关或换地址时，同时终止尚未结束的代码请求。
    code_target <- reactive(list(provider = input$provider, base = if (identical(input$provider, "custom")) input$base))
    grant <- reactiveVal(NULL)
    observeEvent(input$allow_r, {
      grant(if (isTRUE(input$allow_r) && isTRUE(input$use_tools)) code_target() else NULL)
    }, priority = 20)
    allow_r <- reactive({
      isTRUE(input$use_tools) && isTRUE(input$allow_r) && identical(grant(), code_target())
    })
    observeEvent(allow_r(), {
      if (allow_r()) return()
      grant(NULL)
      if (isTRUE(input$allow_r)) updateCheckboxInput(session, "allow_r", value = FALSE)
      if (isTRUE(pending()$allow_r)) {
        cancel()
        status("已停止本次请求。")
      }
    }, priority = 10)
    switch_to <- function(id, question = "", table = "") {
      cancel()
      active(id)
      status("")
      updateSelectInput(session, "table", selected = table)
      shiny::updateTextAreaInput(session, "question", value = question)
      session$sendCustomMessage("qaView", if (nzchar(id)) "answer" else "new")
    }
    observeEvent(input$new, switch_to(""))
    observeEvent(input$choose, {
      if (input$choose %in% names(threads())) switch_to(input$choose)
    })
    observeEvent(input$clear, {
      items <- threads()
      items[[req(active())]] <- NULL
      threads(items)
      switch_to("")
    })
    observeEvent(input$stop, {
      cancel()
      status("已停止等待，问题已保留。")
    })
    observeEvent(input$quote, {
      table <- .qa_text(input$quote$table)
      if (nzchar(table) && !table %in% names(analysis()$res$tables)) return()
      if (!same_topic()) switch_to("", input$quote$text, table)
      else {
        shiny::updateTextAreaInput(session, "question", value = input$quote$text)
        updateSelectInput(session, "table", selected = table)
      }
    })

    output$busy <- reactive(!is.null(pending()))
    output$has_turns <- reactive(nzchar(active()))
    output$can_attach <- reactive(same_topic() && !is.null(analysis()$res))
    for (name in c("busy", "has_turns", "can_attach")) outputOptions(output, name, suspendWhenHidden = FALSE)
    observeEvent(same_topic(), {
      prompt <- if (same_topic()) "针对本题提问…" else "继续追问原题…"
      shiny::updateTextAreaInput(session, "question", placeholder = prompt)
    })
    available <- reactive({
      if (is.null(thread())) .qa_snapshot(analysis()) else thread()$snapshot
    })
    output$tool_scope <- renderText({
      if (!is.null(available()$spec)) return("可查变量、读取汇总表和换参数重算。其他分析可开启下方的 R 代码权限。")
      if (!is.null(available())) return("已有数据。开启 R 代码权限可直接分析，或先在主页面运行分析再新建会话。")
      if (is.null(thread())) "读入数据后即可进行分析。"
      else "首问时没有数据。请先读入数据，再新建会话。"
    })
    output$status <- renderText(if (!is.null(pending())) progress() else status())
    outputOptions(output, "status", suspendWhenHidden = FALSE)
    output$suggestions <- renderUI(.qa_suggestions(analysis()))
    output$answer <- renderUI({
      turns <- thread()$turns
      if (length(turns)) .qa_answer(turns[[length(turns)]])
    })
    outputOptions(output, "answer", suspendWhenHidden = FALSE)
    output$earlier <- renderUI(.qa_earlier(thread()$turns))
    output$choices <- renderUI(.qa_choices(threads(), active()))

    # 第一次打开统计表也会使配置重算。仅在实际换题时更新表单。
    last_topic <- NULL
    observeEvent(analysis(), {
      current <- analysis()
      topic <- current[c("module", "time")]
      if (identical(topic, last_topic)) return()
      last_topic <<- topic
      tables <- current$res$tables
      fields <- as.character(names(tables)[vapply(tables, function(x) is.data.frame(x) && nrow(x) > 0, logical(1))])
      labels <- vapply(fields, function(key) {
        if (key %in% names(.table_cn_labels)) .table_cn_labels[[key]] else exam_table_titles(key)
      }, character(1))
      updateSelectInput(session, "table", choices = c("不附加" = "", setNames(fields, labels)), selected = "")
    }, priority = 100)

    materials <- reactive({
      current <- analysis()
      if (!same_topic()) return("")
      table <- .qa_text(input$table)
      if (nzchar(table) && !table %in% names(current$res$tables)) return(NULL)
      .qa_materials(current, is.null(thread()), table)
    })
    messages <- reactive(.qa_messages(materials(), thread()$turns, .qa_text(input$question)))
    output$preview <- renderText({
      if (is.null(materials())) return("请重新选择附表。")
      roles <- c(system = "答题要求", user = "提问", assistant = "回答")
      pieces <- vapply(messages(), function(m) paste(roles[m$role], m$content, sep = "\n"), character(1))
      if (allow_r() && !is.null(available())) {
        pieces <- c("已允许执行 R 代码和安装包。模型会收到代码的控制台输出，可能包含原始记录。", pieces)
      } else if (isTRUE(input$use_tools) && !is.null(available()$spec)) {
        pieces <- c("已允许调用本地 R 工具。发送后可能追加变量信息、汇总表和重算结果。", pieces)
      }
      paste(pieces, collapse = "\n\n")
    })

    observeEvent(input$send, {
      if (!is.null(pending())) return()
      question <- .qa_text(input$question)
      if (!nzchar(question)) return(status("请输入问题，或点选推荐问题。"))
      if (nchar(question) > 4000L) return(status("问题请控制在 4000 字以内。"))
      if (is.null(materials())) return(status("请重新选择附表。"))
      config <- tryCatch(profiles$config(), error = function(e) e)
      if (inherits(config, "error")) {
        session$sendCustomMessage("qaView", "settings")
        return(status(conditionMessage(config)))
      }
      current <- analysis()
      item <- thread()
      if (is.null(item)) {
        item <- list(module = current$module, time = current$time,
                     endpoint = config$endpoint, snapshot = available(), turns = list())
      }
      if (!identical(item$endpoint, config$endpoint)) {
        return(status("这段对话使用了其他接口。请切回原接口，或新建会话。"))
      }
      status("")
      request <- messages()
      snapshot <- NULL
      if (isTRUE(input$use_tools) && (!is.null(item$snapshot$spec) || allow_r())) {
        snapshot <- item$snapshot
        if (!is.null(snapshot)) snapshot$allow_r <- allow_r()
      }
      progress("正在回答…")
      job <- new.env(parent = emptyenv())
      job$allow_r <- isTRUE(snapshot$allow_r)
      pending(job)
      session$sendCustomMessage("qaView", "waiting")
      finish <- function(result) shiny::isolate({
        if (session$isClosed() || !identical(pending(), job)) return()
        pending(NULL)
        if (!is.null(result$error)) return(status(result$error))
        turn <- list(question = question, content = request[[length(request)]]$content,
                     answer = result$answer, model = config$model, time = Sys.time(),
                     work = result$work, fallback = result$fallback)
        if (!nzchar(active())) {
          serial <<- serial + 1L
          active(as.character(serial))
        }
        item$turns <- append(item$turns, list(turn))
        items <- threads()
        items[[active()]] <- item
        threads(items)
        if (identical(question, .qa_text(input$question))) shiny::updateTextAreaInput(session, "question", value = "")
        updateSelectInput(session, "table", selected = "")
        session$sendCustomMessage("qaView", "answer")
      })
      job$stop <- tryCatch(.qa_ask(config, request, snapshot, finish, progress, post, execute),
                           error = function(e) NULL)
      if (is.null(job$stop)) finish(list(error = "请求未能发出，请检查接口设置和网络。"))
    })
  })
}
