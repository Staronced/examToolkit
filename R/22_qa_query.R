# 描述统计与参数重算共用列范围。排除指定的对象列及常见标识列，不按行或取值检索。
.qa_query_columns <- function(snapshot) {
  fields <- names(snapshot$data)
  args <- snapshot$spec$args
  identifiers <- c(args[["id_col"]], args[["id"]])
  marker <- paste0("(^|[_. -])(id|name|seqn|email|phone|mobile|ssn|pid|uuid)($|[_. -])|",
                   "^(student|subject|patient|respondent|record|case|user)(id|name)$|",
                   "编号|标识|学号|姓名|身份证|病历号|住院号|电话|手机|邮箱|序号|行号")
  safe <- !fields %in% identifiers & !grepl(marker, fields, ignore.case = TRUE)
  fields[safe & nzchar(fields) & nchar(fields) <= 128L & !grepl("[[:cntrl:]]", fields)]
}

# 仅补充可按需查询的组级或模型级表。主界面与原有首问摘要保持不变。
.qa_query_extra <- list(
  pca = c("相关阵", "协方差阵", "矩阵性质", "组合权重", "线性组合", "岭回归路径"),
  fa = c("相关阵", "未旋转载荷", "结构载荷", "残差相关阵", "提取方法对照", "描述统计"),
  cluster = c("各指标概况", "敏感性交叉表"),
  da = c("不同指标组合LDA", "实际与判定交叉表", "各轮入选候选检验", "最终模型剔除检验",
         "重心间距离检验", "训练集界值对照"),
  hw1 = c("selection_steps_p", "best_subsets", "correlation_matrix", "partial_cor_matrix", "partial_cor_p"),
  hw2 = "assumption_tests",
  hw3_factorial = "sum_contrast_coefs",
  hw3_group = "dummy_coefficients",
  hw4_ancova = c("unadjusted_vs_diff_tests", "ancova_coefficients", "adjusted_multiple_comparisons")
)

# 仅在建立对话快照时调用。聚类的代表对象、单例等沿用首问摘要的过滤规则。
.qa_query_tables <- function(res) {
  if (!length(res$tables)) return(list())
  allowed <- c(.qa_table_fields[[res$module]], .qa_query_extra[[res$module]])
  result <- list()
  for (key in intersect(allowed, names(res$tables))) {
    tab <- .qa_summary_table(res, key)
    if (!is.data.frame(tab) || !nrow(tab) || !ncol(tab)) next
    # 单例组的均值等于原始记录，无法作为汇总统计提供。
    if (key %in% c("group_summary", "group_descriptive", "cut_group_summary", "cell_means")) {
      count <- if (key == "cell_means") tab[["n"]] else tab[["N"]]
      if (length(count)) tab <- tab[which(count >= 2L), , drop = FALSE]
    }
    if (!nrow(tab)) next
    rownames(tab) <- NULL
    result[[key]] <- tab
  }
  result
}

.qa_query_schemas <- function(snapshot) {
  position <- list(type = "integer", minimum = 1L, description = "起始行号，默认 1")
  columns <- list(type = "array", items = list(type = "string", maxLength = 128L),
                  minItems = 1L, maxItems = 60L, uniqueItems = TRUE,
                  description = "指定列名，省略时按原表顺序列出可用变量")
  describe <- list(
    name = "describe_data",
    description = "按变量查看本题数据的列名、类型、有效数、缺失数及数值列的均值和标准差。每行一个变量。",
    parameters = list(type = "object", properties = list(columns = columns, start = position),
                      additionalProperties = FALSE))
  tools <- list(list(type = "function", `function` = describe))
  if (!length(snapshot$tables)) return(tools)

  table <- list(type = "string", enum = as.list(names(snapshot$tables)), description = "原分析汇总表的键")
  column <- list(type = "integer", minimum = 1L, description = "宽表起始列号，默认 1")
  read <- list(
    name = "read_summary",
    description = "分批读取首问时已计算的汇总表，不包含后续重算结果。可按返回的 start 或 column 继续。",
    parameters = list(type = "object", properties = list(table = table, start = position, column = column),
                      required = list("table"), additionalProperties = FALSE))
  c(tools, list(list(type = "function", `function` = read)))
}

.qa_query_index <- function(args, key, size) {
  if (!key %in% names(args)) return(1L)
  value <- args[[key]]
  if (!is.numeric(value) || length(value) != 1L || !is.finite(value) ||
      value < 1 || value > size || value %% 1 != 0) {
    stop(sprintf("%s 应为 1 到 %d 之间的整数。", key, size))
  }
  as.integer(value)
}

# 汇总只使用有限数值。分类字段提供水平数，不发送取值列表或个案。
.qa_query_variable <- function(field, data) {
  x <- data[[field]]
  type <- if (is.factor(x)) "因子" else if (inherits(x, c("Date", "POSIXt"))) "日期时间" else {
    switch(typeof(x), double = "数值", integer = "整数", character = "字符", logical = "逻辑", "其他")
  }
  missing <- sum(is.na(x))
  values <- if (is.numeric(x)) x[is.finite(x)] else x[!is.na(x)]
  n <- length(values)
  measure <- is.numeric(values) && n >= 2L
  data.frame(变量 = field, 类型 = type, 有效数 = n, 缺失数 = missing,
             无穷值数 = length(x) - missing - n, 不同取值数 = length(unique(values)),
             均值 = if (measure) mean(values) else NA_real_,
             标准差 = if (measure) stats::sd(values) else NA_real_)
}

# 复用首问的表头、精度和整行截取。分页位置按实际发出的行数计算，避免长文本截掉中间几行。
.qa_query_page <- function(page, key, start, column, total_rows, total_cols) {
  text <- .qa_table_text(page, key, 5500L, attached = TRUE)
  lines <- strsplit(text, "\n", fixed = TRUE)[[1L]]
  if (length(lines) < 3L) stop("这页的表头或首行过长，请在统计表中查看。")
  last <- start + length(lines) - 3L
  right <- column + ncol(page) - 1L
  heading <- sprintf("%s 第 %d–%d 行（共 %d 行），第 %d–%d 列（共 %d 列）。",
                     sub("】.*", "】", lines[1L]), start, last, total_rows, column, right, total_cols)
  paste(c(heading, lines[-1L],
          if (last < total_rows) sprintf("下一批行用 start=%d。", last + 1L),
          if (right < total_cols) sprintf("下一批列用 column=%d。", right + 1L)), collapse = "\n")
}

.qa_describe_data <- function(snapshot, args) {
  fields <- .qa_query_columns(snapshot)
  if ("columns" %in% names(args)) {
    selected <- args[["columns"]]
    if (!is.list(selected) || !is.null(names(selected)) || !length(selected) || length(selected) > 60L ||
        anyDuplicated(selected) || !all(vapply(selected, function(x) {
          is.character(x) && length(x) == 1L && x %in% fields
        }, logical(1)))) stop("columns 应为 1 至 60 个不重复的可用列名。")
    fields <- unlist(selected, use.names = FALSE)
  }
  if (!length(fields)) stop("本题没有可以汇总的变量。")
  start <- .qa_query_index(args, "start", length(fields))
  batch <- fields[seq.int(start, min(length(fields), start + 59L))]
  tab <- do.call(rbind, lapply(batch, .qa_query_variable, data = snapshot$data))
  title <- sprintf("本题输入数据（%d 行，按列统计，建模例数以分析结果为准）", nrow(snapshot$data))
  .qa_query_page(tab, title, start, 1L, length(fields), ncol(tab))
}

# 只接受工具定义中的 JSON 对象。表名必须与过滤后的快照完全匹配。
.qa_query <- function(snapshot, name, args) {
  if (!is.character(name) || length(name) != 1L) stop("请指定查询工具。")
  allowed <- switch(name, describe_data = c("columns", "start"), read_summary = c("table", "start", "column"),
                    stop("没有这个查询工具。"))
  if (!is.list(args) || length(names(args)) != length(args) || anyDuplicated(names(args)) ||
      !all(names(args) %in% allowed)) stop("请按查询工具的参数定义填写。")
  if (name == "describe_data") return(.qa_describe_data(snapshot, args))

  key <- args[["table"]]
  if (!is.character(key) || length(key) != 1L || !key %in% names(snapshot$tables)) {
    stop("请从本题可查的汇总表中选择表名。")
  }
  tab <- snapshot$tables[[key]]
  start <- .qa_query_index(args, "start", nrow(tab))
  column <- .qa_query_index(args, "column", ncol(tab))
  rows <- seq.int(start, min(start + 59L, nrow(tab)))
  cols <- seq.int(column, min(column + 23L, ncol(tab)))
  .qa_query_page(tab[rows, cols, drop = FALSE], key, start, column, nrow(tab), ncol(tab))
}
