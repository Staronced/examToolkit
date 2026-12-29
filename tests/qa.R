# 使用本地模拟回答检查 API 负载、会话隔离与取消，不访问第三方服务。
library(examToolkit)
options(examToolkit.profile_dir = tempfile("exam-profile-"))
fn <- function(name) getFromNamespace(paste0(".qa_", name), "examToolkit")
endpoint <- fn("endpoint")
config <- fn("config")
reply <- fn("reply")
context <- fn("context")
server <- fn("server")
fails <- function(expr) inherits(try(force(expr), silent = TRUE), "try-error")

url <- "https://example.invalid/v1"
path <- paste0(url, "/chat/completions")
stopifnot(identical(endpoint(paste0(url, "/")), path), identical(endpoint(path), path),
          fails(endpoint("http://remote.invalid/v1")), fails(endpoint("http://localhost.example/v1")),
          fails(endpoint("https://user@example.invalid/v1")), fails(endpoint("file:///tmp")),
          fails(endpoint("https://example.invalid/v1?key=secret")))
Sys.setenv(EXAMTOOLKIT_API_KEY = "local-test-key", EXAMTOOLKIT_BASE_URL = url)
stopifnot(config("custom", url, "mock", "")$key == "local-test-key",
          fails(config("custom", "https://other.invalid/v1", "mock", "")),
          fails(config("custom", url, "mock", "key\r\nheader")),
          !grepl("local-test-key", as.character(fn("ui")("qa")), fixed = TRUE))
stopifnot(!grepl("secret", reply(list(status_code = 401L, content = charToRaw("secret")))$error),
          !is.null(reply(list(status_code = 200L, content = charToRaw("not-json")))$error))
body <- charToRaw('{"choices":[{"message":{"content":"回答","reasoning_content":"private"}}]}')
stopifnot(identical(reply(list(status_code = 200L, content = body))$answer, "回答"))

data <- read_exam_data(exam_example("multivariate/six.csv"))
data$student <- paste0("PRIVATE-", seq_len(nrow(data)))
fit <- run_pca(data, names(data)[1:6], id_col = "student", k = 2)
fit$meta$source_name <- "PRIVATE-file.csv"
fit$call_code <- "PRIVATE-script"
brief <- context(fit)
extra <- context(fit, "个体得分")
stopifnot(grepl("特征值与贡献率", brief), !grepl("PRIVATE-", brief),
          grepl("PRIVATE-1", extra), !grepl("PRIVATE-file|PRIVATE-script", extra),
          grepl("仅列前", extra), fails(context(fit, "不存在的表")))

topic <- shiny::reactiveVal(list(module = "pca", res = fit, time = Sys.time()))
record <- new.env()
fake_post <- function(config, messages, finished) {
  record$sent <- messages
  record$done <- finished
  record$cancelled <- FALSE
  function() record$cancelled <- TRUE
}
shiny::testServer(server, args = list(analysis = topic, post = fake_post), {
  session$setInputs(provider = "custom", base = url, custom_model = "mock", table = "")
  session$setInputs(question = "选几个主成分？", send = 1)
  first <- record$sent[[2]]$content
  stopifnot(grepl("特征值与贡献率", first), !grepl("PRIVATE-|local-test-key", first))
  record$done(list(answer = "保留两个。"))
  session$flushReact()
  original <- active()
  stopifnot(output$title == "主成分与主成分回归",
            !grepl("模型回答|reading-status|专注书写|[0-9]{2}:[0-9]{2}:[0-9]{2}", output$answer$html))
  topic(list(module = "fa", res = NULL, time = NULL))
  session$flushReact()
  session$setInputs(question = "为什么？", send = 2)
  stopifnot(identical(record$sent[[2]]$content, first), record$sent[[3]]$content == "保留两个。",
            record$sent[[4]]$content == "为什么？", !same_topic())
  record$done(list(answer = "两个特征值大于 1。"))
  session$flushReact()
  session$setInputs(new = 1)
  session$setInputs(question = "如何旋转？", send = 3)
  stopifnot(length(record$sent) == 2L, grepl("因子分析", record$sent[[2]]$content),
            !grepl("保留两个", record$sent[[2]]$content))
  record$done(list(answer = "看旋转后的载荷。"))
  session$flushReact()
  stopifnot(length(threads()) == 2L)
  session$setInputs(choose = original)
  session$setInputs(question = "换个说法", send = 4)
  stopifnot(length(record$sent) == 6L, identical(record$sent[[2]]$content, first))
  session$setInputs(stop = 1)
  record$done(list(answer = "已取消的回答"))
  session$flushReact()
  stopifnot(record$cancelled, length(thread()$turns) == 2L)
  session$setInputs(base = "https://other.invalid/v1", custom_key = "other-key", send = 5)
  stopifnot(is.null(pending()), grepl("原接口", status()))
  session$setInputs(clear = 1)
  stopifnot(length(threads()) == 1L, !nzchar(active()))
})
