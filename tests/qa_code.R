# 本地模拟模型请求。后台只使用 R 自带的包，安装路径限定在测试临时目录。
library(examToolkit)
options(examToolkit.profile_dir = tempfile("qa-profile-"), examToolkit.qa_library = tempfile("qa-lib-"))
fn <- function(name) getFromNamespace(paste0(".qa_", name), "examToolkit")
code_call <- function(code, id = "calc") {
  args <- as.character(jsonlite::toJSON(list(code = code), auto_unbox = TRUE))
  list(id = id, type = "function", `function` = list(name = "run_r", arguments = args))
}
execute <- fn("execute")
batch <- function(snapshot, calls) {
  done <- FALSE
  result <- NULL
  cancel <- execute(snapshot, calls, function(values) {
    result <<- values
    done <<- TRUE
  })
  on.exit(if (!done) cancel())
  deadline <- Sys.time() + 30
  while (!done && Sys.time() < deadline) later::run_now(timeoutSecs = 0.05)
  stopifnot(done, length(result) == length(calls))
  result
}

marks <- read_exam_data(exam_example("multivariate/six.csv"))
spec <- list(fun = "run_pca", args = list(vars = names(marks), k = 2L))
fit <- run_pca(marks, names(marks), k = 2L)
snapshot <- list(module = "pca", data = marks, spec = spec, tables = fn("query_tables")(fit))
normality <- code_call(paste(
  'stopifnot(is.data.frame(data), "特征值与贡献率" %in% names(tables))',
  'vapply(data[spec$args$vars], function(x) shapiro.test(x)$p.value, numeric(1))',
  sep = "\n"))

# 默认关，伪造的调用也不能在主进程中启动代码。
stopifnot(grepl("不支持", batch(snapshot, list(normality))[[1L]]))
snapshot$allow_r <- TRUE
stopifnot(grepl("不支持", fn("run_local")(snapshot, normality)))
checks <- code_call(paste0(
  'stopifnot(Sys.getpid() != ', Sys.getpid(), ', nzchar(getOption("repos")[["CRAN"]]))\n',
  'data$V1 <- 0; message("开始"); warning("注意"); stop("示例中断")'), "check")
results <- batch(snapshot, list(checks, normality, code_call("cat(strrep('x', 15000))", "output")))
stopifnot(grepl("开始", results[[1L]]), grepl("警告：注意", results[[1L]]),
          grepl("R 错误：示例中断", results[[1L]]), nchar(results[[3L]]) < 12100L)
p_values <- vapply(marks, function(x) shapiro.test(x)$p.value, numeric(1))
observed <- scan(text = tail(strsplit(results[[2L]], "\n")[[1L]], 1L), quiet = TRUE)
stopifnot(isTRUE(all.equal(observed, unname(p_values), tolerance = 1e-6)))

# 先提问再切换工作表，应继续使用首问数据。更换接口或关闭工具会撤回执行权限。
server <- fn("server")
topic <- shiny::reactiveVal(list(module = "pca", res = NULL, time = NULL, data = marks))
record <- new.env()
post <- function(config, messages, finished) {
  record$names <- vapply(config$tools, function(tool) tool[["function"]]$name, character(1))
  record$messages <- messages
  record$done <- finished
  function() record$cancelled <- TRUE
}
deliver <- function(snapshot, calls, finished) {
  record$data <- snapshot$data
  record$deliver <- function() finished(list("模拟统计结果"))
  function() record$stopped <- TRUE
}
shiny::testServer(server, args = list(analysis = topic, post = post, execute = deliver), {
  session$setInputs(provider = "custom", custom_model = "mock", base = "https://example.invalid/v1",
                    custom_key = "mock-key", use_tools = TRUE, allow_r = FALSE, table = "",
                    question = "先看题型", send = 1)
  stopifnot(length(record$names) == 0L)
  record$done(list(answer = "主成分分析"))
  session$flushReact()
  topic(list(module = "pca", res = NULL, time = NULL, data = marks[1:10, ]))
  session$setInputs(allow_r = TRUE, question = "各科成绩符合正态分布吗", send = 2)
  stopifnot(!same_topic(), identical(record$names, c("describe_data", "run_r")),
            grepl("run_r", record$messages[[1L]]$content))
  call <- code_call("print(names(data))\nnrow(data)")
  assistant <- list(role = "assistant", content = "", tool_calls = list(call))
  record$done(list(assistant = assistant))
  stopifnot(identical(record$data, marks))
  record$deliver()
  stopifnot(identical(tail(record$messages, 1L)[[1L]]$content, "模拟统计结果"))
  record$done(list(answer = "检验完成。"))
  session$flushReact()
  stopifnot(identical(thread()$turns[[2L]]$work[[1L]]$args, "print(names(data))\nnrow(data)"),
            is.null(thread()$snapshot$allow_r))

  session$setInputs(question = "继续", send = 3)
  record$done(list(assistant = assistant))
  session$setInputs(use_tools = FALSE)
  record$deliver()
  stopifnot(is.null(pending()), record$stopped, !allow_r(), length(thread()$turns) == 2L)
  session$setInputs(use_tools = TRUE)
  stopifnot(!allow_r())
  session$setInputs(allow_r = FALSE)
  session$setInputs(allow_r = TRUE)
  stopifnot(allow_r())
  session$setInputs(base = "https://other.invalid/v1")
  stopifnot(!allow_r())
  session$setInputs(base = "https://example.invalid/v1")
  stopifnot(!allow_r())
})
