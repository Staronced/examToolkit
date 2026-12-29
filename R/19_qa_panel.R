# 内嵌单色线图，不依赖外部字体或网络。图标名称由调用处给出。
.qa_icon <- function(name) {
  path <- switch(name,
    new = "M5 12h14M12 5v14",
    threads = "M6 14H4a2 2 0 0 1-2-2V5.5a2 2 0 0 1 2-2h10a2 2 0 0 1 2 2V7 M9 12a2 2 0 0 1 2-2h9a2 2 0 0 1 2 2v6a2 2 0 0 1-2 2h-1v2l-4-2h-4a2 2 0 0 1-2-2Z",
    materials = "M12 21H6a2 2 0 0 1-2-2V5a2 2 0 0 1 2-2h8l5 5v2 M14 3v5h5 M8 9h2 M19.5 15.5a4 4 0 1 1-8 0 4 4 0 1 1 8 0 M18.5 18.5l3.5 3.5",
    settings = "M3 7h3m5 0h10M3 17h10m5 0h3 M11 7a2.5 2.5 0 1 1-5 0 2.5 2.5 0 1 1 5 0 M18 17a2.5 2.5 0 1 1-5 0 2.5 2.5 0 1 1 5 0",
    send = "M12 19V5m-7 7 7-7 7 7",
    stop = "M6.5 6.5h11v11h-11Z",
    expand = "M4 9V5a1 1 0 0 1 1-1h4 M15 4h4a1 1 0 0 1 1 1v4 M20 15v4a1 1 0 0 1-1 1h-4 M9 20H5a1 1 0 0 1-1-1v-4",
    hide = "M5 12h14",
    bubble = "M12 3C6.5 3 2 6.8 2 11.5c0 2.1.9 4 2.4 5.5L3 21l5-1.7c1.2.5 2.6.7 4 .7 5.5 0 10-3.8 10-8.5S17.5 3 12 3Z M8 11.5h.1 M12 11.5h.1 M16 11.5h.1",
    save = "M6 5a2 2 0 0 1 2-2h8a2 2 0 0 1 2 2v16l-6-4-6 4Z",
    focus = "M4 9V4h5 M15 4h5v5 M20 15v5h-5 M4 15v5h5 M8 10h8m-8 4h5",
    smaller = "M17 10a7 7 0 1 1-14 0 7 7 0 0 1 14 0 M15 15l6 6 M7 10h6",
    larger = "M17 10a7 7 0 1 1-14 0 7 7 0 0 1 14 0 M15 15l6 6 M7 10h6M10 7v6",
    prev = "M6 15l6-6 6 6", next_step = "M6 9l6 6 6-6",
    follow = "M10 6l-6 6 6 6 M5 12h9a6 6 0 0 1 6 6",
    edit = "M4 20l1-5L16 4a2.8 2.8 0 0 1 4 4L9 19Z M14 6l4 4",
    reset = "M4 6v5h5 M4 11a8 8 0 1 1 1.5 6"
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

.qa_settings <- function(ns) {
  base <- .qa_default_base()
  providers <- .qa_providers
  providers$custom$model <- Sys.getenv("EXAMTOOLKIT_MODEL")
  configured <- vapply(providers, function(p) nzchar(Sys.getenv(p$env)), logical(1))
  provider <- if (nzchar(base)) "custom" else if (configured["openai"] && !configured["deepseek"]) "openai" else "deepseek"
  labels <- vapply(providers, function(p) p$name, character(1))
  fields <- lapply(names(providers), function(id) {
    service <- providers[[id]]
    placeholder <- if (configured[id]) paste("留空使用", service$env) else "只在当前会话使用"
    shiny::conditionalPanel(sprintf("input.provider === '%s'", id), ns = ns, class = "qa-fields",
      if (id == "custom") shiny::textInput(ns("base"), "接口地址（Base URL）", value = base,
        width = "100%", placeholder = "https://example.com/v1 或完整的 /chat/completions 地址"),
      shiny::textInput(ns(paste0(id, "_model")), "模型名称", value = service$model,
                       placeholder = "填写服务商提供的模型名", width = "100%"),
      shiny::passwordInput(ns(paste0(id, "_key")), "API Key", placeholder = placeholder, width = "100%"))
  })
  div(id = ns("settings"), class = "qa-view", hidden = "hidden",
    tags$h3("接口设置"),
    div(class = "qa-config",
        selectInput(ns("provider"), "服务", setNames(names(providers), labels),
                    selected = provider, selectize = FALSE, width = "100%"),
        fields),
    p(class = "qa-hint", "密钥只用于所选服务，本机模型可留空。每次发送会附上本对话的全部问答和首问时的分析材料。"),
    tags$button(type = "button", class = "btn-soft", `data-qa` = "chat", "返回提问"))
}

# 浮窗始终挂在同一个 Shiny 会话中，收起和拖动均不重新创建输入框。
.qa_ui <- function(id) {
  ns <- shiny::NS(id)
  tool <- function(view, title) {
    tags$button(type = "button", class = "btn-soft", `data-qa` = view, `aria-label` = title, title = title, .qa_icon(view))
  }
  grips <- lapply(c("n","s","w","e","nw","ne","sw","se"), function(side) {
    span(class = "qa-grip", `data-side` = side, `aria-hidden` = "true")
  })
  tagList(
    tags$button(id = ns("launch"), type = "button", `aria-expanded` = "false",
                `aria-controls` = ns("panel"), `aria-label` = "本题问答", title = "本题问答",
                .qa_icon("bubble")),
    tags$section(id = ns("panel"), class = "qa-panel", hidden = "hidden", `aria-label` = "本题问答",
      grips,
      div(class = "qa-heading",
        div(id = ns("handle"), title = "拖动标题栏移动浮窗，拖动边缘调整大小",
            icon("grip-vertical"), textOutput(ns("title"), inline = TRUE)),
        tags$button(id = ns("expand"), type = "button", `aria-pressed` = "false",
                    `aria-label` = "放大浮窗", title = "放大浮窗", .qa_icon("expand")),
        tags$button(id = ns("hide"), type = "button", `aria-label` = "收起浮窗",
                    title = "收起浮窗（Esc）", .qa_icon("hide"))),
      div(id = ns("scroll"),
        div(id = ns("chat"), class = "qa-view",
          uiOutput(ns("answer")), uiOutput(ns("earlier")),
          shiny::conditionalPanel("!output.has_turns", ns = ns, uiOutput(ns("suggestions")))),
        .qa_settings(ns),
        div(id = ns("threads"), class = "qa-view", hidden = "hidden",
          tags$h3("本次会话中的对话"), uiOutput(ns("choices")),
          shiny::conditionalPanel("output.has_turns", ns = ns,
            actionButton(ns("clear"), "删除当前对话", class = "btn-soft-danger"))),
        div(id = ns("materials"), class = "qa-view", hidden = "hidden",
          tags$h3("发送内容"),
          shiny::conditionalPanel("output.can_attach", ns = ns,
            selectInput(ns("table"), "本次附加的统计表", choices = c("不附加" = ""), width = "100%", selectize = FALSE)),
          p(class = "qa-hint", "首问附上当前模块和分析摘要，追问沿用原题。附表和引用段落可能含个人信息，请核对下方内容。"),
          shiny::verbatimTextOutput(ns("preview")))),
      div(class = "qa-compose",
        div(class = "qa-status", role = "status", textOutput(ns("status"), inline = TRUE)),
        shiny::textAreaInput(ns("question"), "你的问题", rows = 2, resize = "none", width = "100%",
                             placeholder = "针对本题提问…"),
        div(class = "qa-actions",
          actionButton(ns("new"), .qa_icon("new"), class = "btn-soft", `aria-label` = "新对话", title = "按当前模块新建对话"),
          tool("threads", "切换或删除对话"),
          tool("materials", "附表与发送预览"),
          tool("settings", "接口设置"),
          shiny::conditionalPanel("!output.busy", ns = ns,
            actionButton(ns("send"), .qa_icon("send"), title = "发送（Ctrl / ⌘ + Enter）",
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

.qa_answer <- function(turn) {
  lines <- trimws(strsplit(turn$answer, "\n", fixed = TRUE)[[1]])
  title <- if (nchar(turn$question) > 90L) paste0(substr(turn$question, 1L, 90L), "…") else turn$question
  reading_panel(title, turn$model, turn$time, lines[nzchar(lines)], modes = "brief", qa = TRUE)
}

.qa_earlier <- function(turns) {
  if (length(turns) < 2L) return(NULL)
  div(class = "qa-earlier", tags$h3("此前的问答"),
      lapply(rev(head(turns, -1L)), function(turn) {
        tags$details(tags$summary(turn$question), p(turn$answer))
      }))
}

.qa_choices <- function(threads, selected) {
  if (!length(threads)) return(p("还没有对话。发出第一个问题后，对话会保留在这里。"))
  lapply(rev(names(threads)), function(id) {
    thread <- threads[[id]]
    turns <- thread$turns
    tags$button(type = "button", class = "qa-choice", `data-thread` = id,
      `aria-pressed` = if (id == selected) "true" else "false",
      span(thread$title, " · ", length(turns), " 轮"), tags$strong(turns[[1L]]$question))
  })
}

.qa_topic <- function(current) {
  name <- names(exam_modules)[match(current$module, exam_modules)]
  if (is.null(current$res)) paste(name, "题型提示", sep = " · ") else name
}

# 尚未运行时可问方法和设置。运行后默认附摘要，后续只追加主动指定的表。
.qa_materials <- function(current, first, table) {
  guide <- exam_guides[[current$module]]
  if (!first && !nzchar(table)) return("")
  if (is.null(current$res)) {
    return(paste(c(guide$title, "尚未运行分析，没有本题的实际数值。", guide$when, guide$setup,
                   unlist(guide$items, use.names = FALSE)), collapse = "\n"))
  }
  if (first) return(paste(guide$title, guide$setup, .qa_context(current$res, table), sep = "\n"))
  .qa_table_text(current$res$tables[[table]], table, 6000L, attached = TRUE)
}

# 不缓存原始数据和模型。每条对话保存首次提问的模块、运行时间和实际发送的文字。
.qa_server <- function(id, analysis, post = .qa_post) {
  shiny::moduleServer(id, function(input, output, session) {
    threads <- reactiveVal(list())
    active <- reactiveVal("")
    status <- reactiveVal("")
    pending <- reactiveVal(NULL)
    serial <- 0L
    thread <- reactive(threads()[[active()]])
    same_topic <- reactive({
      original <- thread()
      current <- analysis()
      is.null(original) || (identical(original$module, current$module) && identical(original$time, current$time))
    })

    cancel <- function() {
      stop_request <- shiny::isolate(pending())
      if (!is.null(stop_request)) {
        pending(NULL)
        stop_request()
      }
    }
    session$onSessionEnded(cancel)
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
    output$title <- renderText({
      title <- if (is.null(thread())) .qa_topic(analysis()) else thread()$title
      if (same_topic()) title else paste0("原题 · ", title)
    })
    output$status <- renderText(if (!is.null(pending())) "正在回答…" else status())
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
      paste(pieces, collapse = "\n\n")
    })

    observeEvent(input$send, {
      if (!is.null(pending())) return()
      question <- .qa_text(input$question)
      if (!nzchar(question)) return(status("请输入问题，或点选推荐问题。"))
      if (nchar(question) > 4000L) return(status("问题请控制在 4000 字以内。"))
      if (is.null(materials())) return(status("请重新选择附表。"))
      provider <- req(input$provider)
      config <- tryCatch(.qa_config(provider, input$base, input[[paste0(provider, "_model")]],
                                   input[[paste0(provider, "_key")]]), error = function(e) e)
      if (inherits(config, "error")) {
        session$sendCustomMessage("qaView", "settings")
        return(status(conditionMessage(config)))
      }
      current <- analysis()
      item <- thread()
      if (is.null(item)) {
        item <- list(title = .qa_topic(current), module = current$module, time = current$time,
                     endpoint = config$endpoint, turns = list())
      }
      if (!identical(item$endpoint, config$endpoint)) {
        return(status("这段对话使用了其他接口。请切回原接口，或点「新对话」开始。"))
      }
      status("")
      request <- messages()
      finish <- function(result) shiny::isolate({
        if (session$isClosed() || !identical(pending(), stop_request)) return()
        pending(NULL)
        if (!is.null(result$error)) return(status(result$error))
        turn <- list(question = question, content = request[[length(request)]]$content,
                     answer = result$answer, model = config$model, time = Sys.time())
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
      stop_request <- tryCatch(post(config, request, finish), error = function(e) NULL)
      if (is.null(stop_request)) return(status("请求未能发出，请检查接口设置和网络。"))
      pending(stop_request)
      session$sendCustomMessage("qaView", "waiting")
    })
  })
}
