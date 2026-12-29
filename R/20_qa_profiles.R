# 本机只保存接口元数据。凭据存储以配置 ID 区分同一服务的不同账号。
.qa_profile_file <- function() {
  directory <- getOption("examToolkit.profile_dir", tools::R_user_dir("examToolkit", "config"))
  file.path(directory, "profiles.json")
}

.qa_read_profiles <- function(path) {
  if (!file.exists(path)) return(list(active = "", items = list()))
  tryCatch({
    db <- jsonlite::read_json(path, simplifyVector = FALSE)
    valid <- function(item) {
      is.list(item) && setequal(names(item), c("name", "provider", "base", "model", "stored")) &&
        nzchar(.qa_text(item$name)) && nzchar(.qa_text(item$model)) &&
        .qa_text(item$provider) %in% names(.qa_providers) &&
        is.character(item$base) && length(item$base) == 1L &&
        (item$provider != "custom" || nzchar(.qa_endpoint(item$base))) &&
        is.logical(item$stored) && length(item$stored) == 1L
    }
    ids <- names(db$items)
    stopifnot(setequal(names(db), c("active", "items")), is.character(db$active), length(db$active) == 1L,
              is.list(db$items), length(ids) == length(db$items),
              all(grepl("^p[[:xdigit:]]+$", ids)), !anyDuplicated(ids),
              all(vapply(db$items, valid, logical(1))),
              identical(db$active, "") || db$active %in% ids)
    db
  }, error = function(e) stop("无法读取本机配置。可以临时填写接口，原配置文件会保留。"))
}

# 先在同一目录写好元数据，凭据操作成功后再替换旧文件。
.qa_write_profiles <- function(path, db, change_key = NULL) {
  directory <- dirname(path)
  tmp <- tempfile("profiles-", tmpdir = directory)
  on.exit(unlink(tmp), add = TRUE)
  tryCatch({
    if (!dir.exists(directory)) dir.create(directory, recursive = TRUE, mode = "0700")
    jsonlite::write_json(db, tmp, auto_unbox = TRUE)
    Sys.chmod(tmp, "0600")
  }, error = function(e) stop("本机配置目录无法写入。请检查目录权限。"))
  if (!is.null(change_key)) change_key()
  if (!file.rename(tmp, path)) stop("本机配置文件未能更新。请检查目录权限。")
}

# 直接选择系统后端，避免在无桌面的环境中自动切换到环境变量或文本文件。
.qa_native_keys <- function() {
  switch(Sys.info()[["sysname"]],
    Darwin = keyring::backend_macos$new(),
    Windows = keyring::backend_wincred$new(),
    Linux = keyring::backend_secret_service$new(),
    stop("当前系统不支持保存密钥。"))
}

# 地址和密钥一起存入凭据库。即便磁盘上的接口地址被改写，也不能带走原密钥。
.qa_profile_key <- function(id, action, provider = NULL, endpoint = NULL, key = NULL) {
  factory <- getOption("examToolkit.key_backend", .qa_native_keys)
  service <- paste0("examToolkit-", id)
  if (identical(factory, .qa_native_keys) && !requireNamespace("keyring", quietly = TRUE)) {
    stop("保存或读取密钥需要安装 keyring 包。当前仍可临时填写密钥使用。")
  }
  tryCatch({
    vault <- factory()
    if (action == "delete") return(vault$delete(service))
    if (action == "save") {
      record <- list(provider = provider, endpoint = endpoint, key = key)
      password <- as.character(jsonlite::toJSON(record, auto_unbox = TRUE))
      return(vault$set_with_value(service, password = password))
    }
    record <- jsonlite::parse_json(vault$get(service))
    stopifnot(identical(provider, record$provider), identical(endpoint, record$endpoint),
              nzchar(.qa_text(record$key)))
    record$key
  }, error = function(e) {
    verb <- switch(action, save = "保存", delete = "删除", "读取")
    stop("未能", verb, "密钥。请核对接口地址和系统凭据库权限，或临时输入密钥。")
  })
}

.qa_providers_local <- function() {
  providers <- .qa_providers
  providers$custom$base <- .qa_default_base()
  providers$custom$model <- Sys.getenv("EXAMTOOLKIT_MODEL")
  providers
}

.qa_key_hint <- function(provider, stored = FALSE) {
  if (stored) return("已保存，留空沿用，输入新密钥可替换")
  env <- .qa_providers[[provider]]$env
  if (nzchar(Sys.getenv(env))) paste("留空使用", env) else "未保存的密钥仅本次有效"
}

.qa_settings <- function(ns) {
  providers <- .qa_providers_local()
  configured <- vapply(providers, function(p) nzchar(Sys.getenv(p$env)), logical(1))
  provider <- if (nzchar(providers$custom$base)) "custom" else if (configured["openai"] && !configured["deepseek"]) "openai" else "deepseek"
  labels <- vapply(providers, function(p) p$name, character(1))
  models <- lapply(names(providers), function(id) {
    shiny::conditionalPanel(sprintf("input.provider === '%s'", id), ns = ns,
      textInput(ns(paste0(id, "_model")), "模型名称", value = providers[[id]]$model,
                placeholder = "填写模型名", width = "100%"))
  })
  keys <- lapply(names(providers), function(id) {
    shiny::conditionalPanel(sprintf("input.provider === '%s'", id), ns = ns,
      shiny::passwordInput(ns(paste0(id, "_key")), "API Key", placeholder = .qa_key_hint(id), width = "100%"))
  })
  div(id = ns("settings"), class = "qa-view", hidden = "hidden",
    tags$h3("接口设置"),
    div(class = "qa-config",
      div(class = "qa-profile-grid",
        selectInput(ns("profile"), "本机配置", c("临时 / 新建配置" = ""), selectize = FALSE, width = "100%"),
        textInput(ns("profile_name"), "配置名称", placeholder = "留空自动命名", width = "100%")),
      div(class = "qa-profile-grid",
        selectInput(ns("provider"), "服务", setNames(names(providers), labels),
                    selected = provider, selectize = FALSE, width = "100%"),
        models),
      shiny::conditionalPanel("input.provider === 'custom'", ns = ns,
        textInput(ns("base"), "接口地址（Base URL）", value = providers$custom$base, width = "100%",
                  placeholder = "https://example.com/v1 或完整接口地址")),
      keys),
    div(class = "qa-profile-actions",
      actionButton(ns("save_profile"), "保存到本机", class = "btn-soft"),
      shiny::conditionalPanel("input.profile", ns = ns,
        actionButton(ns("delete_profile"), "删除配置", class = "btn-soft-danger")),
      tags$button(type = "button", class = "btn-soft", `data-qa` = "chat", "返回提问")),
    div(class = "qa-hint", role = "status", textOutput(ns("profile_status"), inline = TRUE)),
    p(class = "qa-hint", "密钥只存入系统凭据库。本机模型可留空。每次提问会发送这段对话的历史问答和首问材料。"))
}

.qa_restore_profile <- function(session, item) {
  providers <- .qa_providers_local()
  if (!is.null(item)) {
    updateSelectInput(session, "provider", selected = item$provider)
    providers[[item$provider]]$model <- item$model
    if (item$provider == "custom") providers$custom$base <- item$base
  }
  updateTextInput(session, "profile_name", value = .qa_text(item$name))
  updateTextInput(session, "base", value = providers$custom$base)
  for (id in names(providers)) {
    updateTextInput(session, paste0(id, "_model"), value = providers[[id]]$model)
    updateTextInput(session, paste0(id, "_key"), value = "")
  }
}

.qa_profile_server <- function(input, output, session) {
  path <- .qa_profile_file()
  notice <- reactiveVal("")
  db <- tryCatch(.qa_read_profiles(path), error = function(e) {
    notice(conditionMessage(e))
    list(active = "", items = list())
  })
  items <- reactiveVal(db$items)
  active <- reactiveVal(db$active)
  output$profile_status <- renderText(notice())

  update_choices <- function(db) {
    labels <- vapply(db$items, function(item) item$name, character(1))
    choices <- c("临时 / 新建配置" = "", setNames(as.character(names(db$items)), labels))
    updateSelectInput(session, "profile", choices = choices, selected = db$active)
    .qa_restore_profile(session, db$items[[db$active]])
  }
  if (length(db$items)) update_choices(db)

  # 只在实际发送或保存时才访问凭据库。界面上只显示是否有可用的已保存密钥。
  bound <- reactive({
    item <- items()[[active()]]
    if (!isTRUE(item$stored) || !identical(item$provider, input$provider)) return(FALSE)
    if (item$provider != "custom") return(TRUE)
    tryCatch(identical(.qa_endpoint(item$base), .qa_endpoint(input$base)), error = function(e) FALSE)
  })
  observeEvent(list(input$provider, bound()), {
    id <- req(input$provider)
    req(id %in% names(.qa_providers))
    updateTextInput(session, paste0(id, "_key"), placeholder = .qa_key_hint(id, bound()))
  })
  config <- function() {
    provider <- req(input$provider)
    key <- .qa_text(input[[paste0(provider, "_key")]])
    if (!nzchar(key) && bound()) {
      base <- if (provider == "custom") input$base else .qa_providers[[provider]]$base
      key <- .qa_profile_key(active(), "get", provider, .qa_endpoint(base))
    }
    .qa_config(provider, input$base, input[[paste0(provider, "_model")]], key)
  }

  persist <- function(db, change_key = NULL) {
    if (!identical(.qa_read_profiles(path)$items, items())) stop("其他窗口已修改本机配置，请刷新后再操作。")
    .qa_write_profiles(path, db, change_key)
    items(db$items)
    active(db$active)
    update_choices(db)
  }

  observeEvent(input$profile, {
    id <- .qa_text(input$profile)
    if (identical(active(), id) || (nzchar(id) && is.null(items()[[id]]))) return()
    active(id)
    notice("")
    .qa_restore_profile(session, items()[[id]])
    if (nzchar(id)) {
      tryCatch({
        current <- .qa_read_profiles(path)
        if (!identical(current$items, items())) stop("其他窗口已修改本机配置，请刷新后再操作。")
        current$active <- id
        .qa_write_profiles(path, current)
      }, error = function(e) notice(conditionMessage(e)))
    }
  }, ignoreInit = TRUE, priority = 10)

  save_profile <- function() {
    provider <- input$provider
    cfg <- config()
    id <- active()
    if (!nzchar(id)) id <- basename(tempfile("p"))
    name <- .qa_text(input$profile_name)
    if (!nzchar(name)) name <- paste(.qa_providers[[provider]]$name, cfg$model, sep = " · ")
    collection <- items()
    other <- collection[setdiff(names(collection), id)]
    if (name %in% vapply(other, function(x) x$name, character(1))) stop("配置名称已使用，请换一个名称。")
    base <- if (provider == "custom") trimws(input$base) else ""
    fields <- c(name, base, cfg$model)
    key_in_fields <- nchar(cfg$key) >= 8L && any(grepl(cfg$key, fields, fixed = TRUE))
    if (key_in_fields || (nzchar(cfg$key) && cfg$key %in% fields)) {
      stop("密钥只能填在 API Key 一栏。")
    }
    entered <- nzchar(.qa_text(input[[paste0(provider, "_key")]]))
    change_key <- NULL
    if (entered) {
      change_key <- function() .qa_profile_key(id, "save", provider, cfg$endpoint, cfg$key)
    } else if (!bound() && isTRUE(collection[[id]]$stored)) {
      change_key <- function() .qa_profile_key(id, "delete")
    }
    collection[[id]] <- list(name = name, provider = provider, base = base,
                             model = cfg$model, stored = entered || bound())
    persist(list(active = id, items = collection), change_key)
    notice("已保存。下次启动会自动使用这套配置。")
  }
  observeEvent(input$save_profile, {
    tryCatch(save_profile(), error = function(e) notice(conditionMessage(e)))
  })

  deleting <- reactiveVal("")
  observeEvent(input$delete_profile, {
    item <- req(items()[[active()]])
    deleting(active())
    shiny::showModal(shiny::modalDialog(
      title = paste0("删除「", item$name, "」？"),
      "本机配置和对应的已保存密钥将一并删除。环境变量不受影响。",
      footer = tagList(shiny::modalButton("取消"),
                       actionButton(session$ns("confirm_delete"), "确认删除", class = "btn-soft-danger"))))
  })
  observeEvent(input$confirm_delete, {
    shiny::removeModal()
    id <- deleting()
    deleting("")
    if (!nzchar(id) || !identical(id, active())) return()
    tryCatch({
      collection <- items()
      change_key <- if (isTRUE(collection[[id]]$stored)) function() .qa_profile_key(id, "delete")
      collection[[id]] <- NULL
      next_id <- if (length(collection)) names(collection)[1L] else ""
      persist(list(active = next_id, items = collection), change_key)
      notice("已删除本机配置。")
    }, error = function(e) notice(conditionMessage(e)))
  }, ignoreInit = TRUE)
  list(config = config)
}
