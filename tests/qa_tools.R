# 模拟多次 Chat Completions 往返，验证本地工具与会话隔离。无网络和系统密钥访问。
library(examToolkit)
options(examToolkit.profile_dir = tempfile("exam-tools-"))
fn <- function(name) getFromNamespace(paste0(".qa_", name), "examToolkit")
reply <- fn("reply")
server <- fn("server")
qa_call <- function(id, name, arguments = "{}") {
  list(id = id, type = "function", `function` = list(name = name, arguments = arguments))
}
tool_reply <- function(...) {
  message <- list(role = "assistant", content = NULL, tool_calls = list(...), reasoning_content = "mock-only")
  body <- jsonlite::toJSON(list(choices = list(list(message = message))), auto_unbox = TRUE, null = "null")
  reply(list(status_code = 200L, content = charToRaw(body)))
}
lookup <- qa_call("one", "describe_data")
read_table <- qa_call("two", "read_summary", '{"table":"特征值与贡献率"}')
refit <- qa_call("three", "reanalyze", '{"k":2}')
stopifnot(!is.null(tool_reply(lookup, lookup)$error),
          !is.null(tool_reply(qa_call("", "read_summary"))$error))

d <- read_exam_data(exam_example("multivariate/six.csv"))
vars <- names(d)
d$student <- paste0("PRIVATE-", seq_len(nrow(d)))
spec <- list(fun = "run_pca", args = list(vars = vars, id_col = "student", k = 1L, rule = "manual"))
fit <- do.call(run_pca, c(list(data = d), spec$args))
snapshot <- list(module = "pca", spec = spec, data = d)
topic <- shiny::reactiveVal(list(module = "pca", res = fit, time = Sys.time(), snapshot = snapshot))
record <- new.env()
fake_post <- function(config, messages, finished) {
  record$tools <- config$tools
  record$messages <- messages
  record$done <- finished
  function() record$cancelled <- TRUE
}
deferred <- function(snapshot, calls, finished) {
  record$snapshot <- snapshot
  record$deliver <- function() finished(lapply(calls, function(call) fn("run_local")(snapshot, call)))
  function() record$stopped <- TRUE
}

shiny::testServer(server, args = list(analysis = topic, post = fake_post, execute = deferred), {
  session$setInputs(provider = "custom", base = "https://example.invalid/v1",
                    custom_model = "mock", custom_key = "mock-key", table = "",
                    use_tools = TRUE, question = "查数据再保留两个主成分", send = 1)
  stopifnot(length(record$tools) == 3L)
  record$done(tool_reply(lookup, read_table))
  session$flushReact()
  stopifnot(grepl("本地 R", output$status))
  topic(list(module = "da", res = NULL, time = NULL))
  session$flushReact()
  record$deliver()
  payload <- record$messages
  stopifnot(payload[[3]]$reasoning_content == "mock-only", payload[[4]]$tool_call_id == "one",
            payload[[5]]$tool_call_id == "two", payload[[5]]$role == "tool",
            !grepl("PRIVATE-|mock-key", jsonlite::toJSON(payload)))
  record$done(tool_reply(refit))
  record$deliver()
  stopifnot(record$snapshot$module == "pca", grepl("保留 2 个", record$messages[[7]]$content))
  record$done(list(answer = "## 结果\n\n**保留两个**\n\n<script>alert(1)</script>"))
  session$flushReact()
  html <- output$answer$html
  stopifnot(!same_topic(), length(thread()$turns[[1]]$work) == 3L, grepl("qa-markdown", html),
            !grepl("<script>|reading-status|已写|mock-only", html),
            grepl("保留 2 个", output$preview), !grepl("mock-only", output$preview))

  session$setInputs(question = "继续按原题重算", send = 2)
  record$done(tool_reply(refit))
  stopifnot(record$snapshot$module == "pca")
  session$setInputs(stop = 1)
  record$deliver()
  stopifnot(record$stopped, is.null(pending()), length(thread()$turns) == 1L)

  session$setInputs(question = "普通中转", send = 3)
  record$done(list(error = "不支持", http_status = 400L))
  stopifnot(is.null(record$tools))
  record$done(list(answer = "普通回答"))
  session$flushReact()
  stopifnot(isTRUE(thread()$turns[[2L]]$fallback), grepl("普通问答", output$answer$html))

  # 单批和累计调用都可以超过四次，每次续问都应保留工具定义和此前的结果。
  session$setInputs(question = "依次查各指标，再重算", send = 4)
  ids <- paste0("lookup-", seq_along(vars))
  batch <- lapply(seq_along(vars), function(i) {
    qa_call(ids[i], "describe_data", sprintf('{"columns":["%s"]}', vars[i]))
  })
  record$done(do.call(tool_reply, batch))
  record$deliver()
  results <- tail(record$messages, length(batch))
  stopifnot(length(batch) > 4L, identical(vapply(results, function(x) x$tool_call_id, character(1)), ids))
  for (i in seq_len(6L)) {
    stopifnot(length(record$tools) == 3L, !is.null(pending()))
    record$done(tool_reply(qa_call(paste0("table-", i), "read_summary", read_table[["function"]]$arguments)))
    record$deliver()
  }
  record$done(tool_reply(refit))
  record$deliver()
  session$flushReact()
  total <- length(batch) + 7L
  stopifnot(length(record$tools) == 3L, grepl(paste("已调用工具", total, "次"), output$status),
            grepl("保留 2 个", tail(record$messages, 1L)[[1L]]$content))
  record$done(list(answer = "已完成全部查询和重算。"))
  session$flushReact()
  turn <- thread()$turns[[3L]]
  stopifnot(is.null(pending()), !nzchar(status()), !turn$fallback, length(turn$work) == total,
            grepl("已完成全部查询和重算", output$answer$html))

  session$setInputs(use_tools = FALSE, question = "只解读结果", send = 5)
  stopifnot(is.null(record$tools))
  record$done(tool_reply(lookup))
  stopifnot(is.null(pending()), grepl("没有开启", status()))

  session$setInputs(new = 1, use_tools = TRUE)
  session$setInputs(question = "只问方法", send = 6)
  stopifnot(is.null(record$tools))
  record$done(list(answer = "查看题型提示。"))
  session$flushReact()
  stopifnot(is.null(thread()$snapshot), thread()$module == "da")
})

# 默认权限下，模型不能通过工具名称或 JSON 参数绕过代码开关。
local_run <- fn("run_local")
stopifnot(grepl("不支持", local_run(snapshot, qa_call("x", "run_r"))),
          grepl("参数必须", local_run(snapshot, qa_call("x", "reanalyze", "[]"))),
          grepl("参数必须", local_run(snapshot, qa_call("x", "reanalyze", "not-json"))),
          grepl("未取得结果", local_run(snapshot, qa_call("x", "reanalyze", '{"k":0}'))))
