# 只有用户另行开启代码执行时，才把这个工具提供给模型。
.qa_code_schema <- function() {
  code <- list(type = "string", description = "完整的 R 代码，不带 Markdown 围栏。打印所需的统计汇总。")
  list(type = "function", `function` = list(
    name = "run_r",
    description = paste0(
      "在本机对首问的数据框 data 执行 R 代码，可调用 install.packages()，已配置 CRAN。",
      "spec 是原分析的函数名和参数列表（spec$fun、spec$args），tables 是汇总表列表。未运行分析时两者为空。",
      "每次调用重新从 data 开始，已安装的包可以复用。返回控制台输出和可见值。"),
    parameters = list(type = "object", properties = list(code = code),
                      required = list("code"), additionalProperties = FALSE)))
}

.qa_code_instruction <- paste0(
  "用户已允许用 run_r 直接分析首问数据。预设工具不能完成的问题（例如逐科做正态性检验）请直接写 R 代码计算，",
  "不要仅凭汇总表判断或让用户自行运行。用 names(data) 或 spec$args 确认变量和分析范围，按题意处理缺失值、分组和排除行。",
  "优先用现有包，确有需要时先用 requireNamespace 检查，再安装缺少的包。每次调用提供可独立运行的代码。",
  "只执行用户要求的分析及必要的安装，不读取无关文件、凭据或环境变量。只输出必要统计量，避免打印个人记录。",
  "根据实际输出回答，遇到错误先检查原因并修正。"
)

# 把安装目录与应用的依赖分开。不同 R 次版本、平台独立保存，之后的代码调用可直接加载。
.qa_code_library <- function() {
  version <- paste(R.version$major, sub("[.].*", "", R.version$minor), sep = ".")
  path <- file.path(tools::R_user_dir("examToolkit", "data"), "library", R.version$platform, version)
  getOption("examToolkit.qa_library", path)
}

# 仅由后台 R 进程调用。临时工作目录隔开计算产生的文件，但进程仍有本机用户权限。
.qa_prepare_code <- function(library_dir) {
  if (!dir.exists(library_dir)) dir.create(library_dir, recursive = TRUE, mode = "0700")
  if (file.access(library_dir, 2L) != 0L) stop("问答专用 R 包目录不可写。")
  .libPaths(c(library_dir, .libPaths()))
  setwd(tempdir())
  options(timeout = max(300, getOption("timeout")), max.print = 2000L, width = 120L)
}

# 像控制台一样逐条求值。每次调用都提供一份原题数据和独立的变量环境。
.qa_eval_code <- function(snapshot, code) {
  scope <- new.env(parent = .GlobalEnv)
  scope$data <- snapshot$data
  scope$spec <- snapshot$spec
  scope$tables <- snapshot$tables
  expressions <- parse(text = code, keep.source = FALSE)
  for (expr in expressions) {
    result <- withVisible(eval(expr, envir = scope))
    if (result$visible) print(result$value)
  }
  invisible(NULL)
}

# 捕获显式输出、可见值及诊断信息，错误返回模型用于修正下一次调用。
.qa_run_code <- function(snapshot, args) {
  if (!identical(names(args), "code") || !nzchar(.qa_text(args$code))) {
    return("请用 code 提供一段非空的 R 代码。")
  }
  message_output <- function(m) {
    cat(trimws(conditionMessage(m)), "\n", sep = "")
    invokeRestart("muffleMessage")
  }
  warning_output <- function(w) {
    cat("警告：", conditionMessage(w), "\n", sep = "")
    invokeRestart("muffleWarning")
  }
  output <- utils::capture.output(tryCatch(
    withCallingHandlers(.qa_eval_code(snapshot, args$code), message = message_output, warning = warning_output),
    error = function(e) cat("R 错误：", conditionMessage(e), "\n", sep = "")
  ))

  text <- trimws(paste(output, collapse = "\n"))
  if (!nzchar(text)) return("运行完成，没有控制台输出。需要数值时请显式打印统计结果。")
  if (nchar(text) <= 12000L) return(text)
  paste0(substr(text, 1L, 8000L), "\n…输出过长，已省略中间部分…\n", substring(text, nchar(text) - 3999L))
}
