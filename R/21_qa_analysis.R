# 预设的 reanalyze 工具只重算首问所在的分析，不接受函数名、公式或脚本。
# 同一份参数定义供接口和本地校验使用，避免模型可见的选项和实际可用范围不一致。
.qa_options <- function(fun, wide) {
  choice <- function(values, label) list(type = "string", enum = as.list(unname(values)), description = label)
  flag <- function(label) list(type = "boolean", description = label)
  text <- function(label) list(type = "string", maxLength = 128L, description = label)
  num <- function(low, high, label, type = "number") {
    list(type = type, minimum = low, maximum = high, description = label)
  }
  int <- function(low, high, label) num(low, high, label, "integer")
  array <- function(label, max = 60L, item = list(type = "string", maxLength = 128L), min = 1L) {
    list(type = "array", items = item, minItems = min, maxItems = max, uniqueItems = TRUE, description = label)
  }
  indicators <- list(vars = array("新的指标或自变量列名，按分析顺序"),
                     all_numeric = flag("使用全部可选数值指标，排除标识、结局和分组列。与 vars 二选一"))
  alpha <- num(.0001, .9999, "检验水准")
  seed <- int(0, .Machine$integer.max, "随机种子")
  prior <- choice(c("sample", "equal"), "样本先验或等先验")
  reduction <- c(indicators, list(
    rule = choice(c("kaiser", "manual", "cumulative"), "特征值法、固定个数或累计贡献率法"),
    k = int(1, 60, "指定保留个数，自动用 manual"),
    target = num(.01, 1, "累计贡献率目标，用比例填写如 0.85，自动用 cumulative"), alpha = alpha))

  switch(fun,
    run_pca = c(reduction, list(
      basis = choice(c("cor", "cov"), "相关阵或协方差阵"), y = text("主成分回归结局列，空串取消回归"),
      orient = choice(c("largest", "sum", "eigen", "rotation"), "主轴方向"),
      ridge_lambda = num(0, 1e5, "岭回归惩罚参数"))),
    run_fa = c(reduction, list(
      method = choice(names(fa_method_names), "提取方法，pc 主成分、pa 主因子、ml 极大似然、minres 最小残差"),
      rotation = choice(names(fa_rotation_names), "不旋转、正交或斜交旋转"),
      normalize = flag("旋转前做 Kaiser 标准化"), score = choice(c("regression", "bartlett"), "得分法"),
      cutoff = num(0, 1, "载荷阈值"), h2_limit = num(0, 1, "共同度阈值"),
      compare = flag("对比提取方法"), parallel_reps = int(0, 200, "平行分析次数，0 关闭，开启至少 10"), seed = seed)),
    run_cluster = c(indicators, list(
      target = choice(c("Q", "R", "corr"), "对象聚类、变量聚类或输入相关阵"),
      strategy = choice(c("both", "hierarchy", "kmeans"), "同时比较、仅系统、仅 K 均值"),
      k = int(2, 40, "类数"), standardize = flag("标准化"),
      distance = choice(names(.cl_distance), "对象距离"), linkage = choice(names(.cl_linkage), "类间距离"),
      similarity = choice(names(.cl_similarity), "变量相似系数"), transform = choice(names(.cl_transforms), "相似系数转距离"),
      cut_height = num(0, 1e10, "截树高度，与 k 二选一"), power = num(1, 20, "明氏距离幂次"),
      compare = flag("比较系统聚类方法"), nstart = int(1, 100, "随机起点个数"), seed = seed)),
    run_da = c(indicators, list(
      method = choice(names(.da_names), "重点解读的判别规则"), prior = prior,
      selection = choice(c("all", "stepwise", "forward"), "全部进入、逐步偏 F 或向前偏 F。全指标筛选时另给 all_numeric=true"),
      f_in = num(0, 1e6, "进入 F 界值"), f_out = num(0, 1e6, "剔除 F 界值"),
      keep = array("筛选时强制保留的候选指标", min = 0L),
      compare_vars = array("另作 LDA 对照的候选指标，扩大范围筛选时默认与原指标对照"),
      validation = choice(c("loo", "split", "none"), "留一法、随机留出或只回代"),
      nested = flag("筛选后留一验证时，是否在每折重新筛选。默认沿用原题"),
      train_fraction = num(.01, .99, "留出法训练比例"), seed = seed, alpha = alpha,
      fn_cost = num(.001, 1e6, "漏判代价"), fp_cost = num(.001, 1e6, "误报代价"))),
    run_classify = c(indicators, list(
      method = choice(c("bayes", "ml", "logistic"), "朴素 Bayes、最大似然或 Logistic"), prior = prior,
      cutoff = num(.0001, .9999, "阳性概率界值"), smooth = num(0, 1e5, "频数平滑常数"),
      factors = array("Logistic 中按分类处理的数值指标", min = 0L))),
    run_hw1 = c(indicators, list(y = text("因变量列名"),
      alpha_in = num(.0001, .9999, "引入阈值"), alpha_out = num(.0001, .9999, "剔除阈值"))),
    run_hw2 = c(indicators, list(y = text("因变量列名"),
      robust_type = choice(c("HC0", "HC1", "HC2", "HC3"), "稳健标准误"),
      exclude_rows = array("改用指定排除行号，从 1 开始。空数组表示恢复全部", 50L, int(1, 20000, "原行号"), 0L))),
    run_hw3 = list(y = text("因变量列名"), factors = array("一个或两个因素列", 2L),
      block = text("区组列，空串移除"), covar = text("协变量列，空串移除"),
      covar_cut = array("协变量切点", 10L, list(type = "number")), ref = text("首个因素的参考水平")),
    run_hw3_cut = list(y = text("因变量列名"), x = text("切组变量列名"),
      cuts = array("一套递增切点，空数组使用自动切组", 10L, list(type = "number"), 0L), right = flag("区间右闭")),
    run_ancova = list(y = text("结局列名"), group = text("分组列名"), base = text("基线列名"), ref = text("参考组")),
    run_rm_anova = c(list(between = text("组间因素列名，空串取消分组"), ref_between = text("组间参考组")),
      if (wide) list(wide_cols = array("按时间顺序选取测量列", 24L, min = 2L)) else
        list(dv = text("结局列名"), time_levels = array("全体时点的顺序", 24L, min = 2L))),
    stop("当前分析无法重算。"))
}

.qa_analysis_schema <- function(snapshot) {
  spec <- snapshot$spec
  properties <- .qa_options(spec$fun, length(spec$args[["wide_cols"]]) > 0L)
  label <- names(exam_modules)[match(snapshot$module, exam_modules)]
  description <- paste0("在本机重做本题的", label, "，返回汇总数字。只提供需变更的参数，",
                        "每次从原题设置开始。比较多个方案时分别调用。列名不确定先查 describe_data。")
  list(type = "function", `function` = list(name = "reanalyze", description = description,
    parameters = list(type = "object", properties = properties, additionalProperties = FALSE)))
}

# JSON 数组在 parse_json(simplifyVector = FALSE) 下是无名列表。
# 逐项核对后才转换为向量，避免混合类型被静默转换或把对象当作向量。
.qa_analysis_value <- function(value, rule, field) {
  reject <- function() stop("请按参数定义填写 ", field, "。", call. = FALSE)
  if (rule$type == "array") {
    if (!is.list(value) || !is.null(names(value)) || length(value) < rule$minItems ||
        length(value) > rule$maxItems) reject()
    values <- unlist(lapply(value, .qa_analysis_value, rule = rule$items, field = field), use.names = FALSE)
    if (anyDuplicated(values)) reject()
    return(values)
  }
  if (!is.atomic(value) || length(value) != 1L || is.na(value)) reject()
  if (rule$type == "string") {
    if (!is.character(value) || nchar(value) > 128L || grepl("[[:cntrl:]]", value)) reject()
    if (length(rule$enum) && !value %in% unlist(rule$enum, use.names = FALSE)) reject()
  } else if (rule$type == "boolean") {
    if (!is.logical(value)) reject()
  } else {
    if (!is.numeric(value) || !is.finite(value)) reject()
    if (length(rule$minimum) && (value < rule$minimum || value > rule$maximum)) reject()
    if (rule$type == "integer" && value != floor(value)) reject()
  }
  value
}

# 把问答用的统一指标字段还原为各个 run_* 的参数。只从原始快照取值，
# 每个方案都独立复算，保留当前分组、先验、考核方式和随机种子。
.qa_analysis_args <- function(snapshot, args) {
  spec <- snapshot$spec
  rules <- .qa_options(spec$fun, length(spec$args[["wide_cols"]]) > 0L)
  if (!is.list(args) || is.null(names(args)) || anyDuplicated(names(args)) ||
      !all(names(args) %in% names(rules))) stop("只支持当前模块列出的参数，每个参数只能提供一次。")
  for (field in names(args)) {
    args[field] <- list(.qa_analysis_value(args[[field]], rules[[field]], field))
  }

  original <- spec$args
  fits <- original
  fits[names(args)] <- args
  for (field in intersect(c("between", "block", "covar", "y"), names(args))) {
    if (identical(args[[field]], "")) fits[[field]] <- NULL
  }
  if (isTRUE(args$all_numeric)) {
    if (length(args$vars)) stop("请在 all_numeric 和 vars 中二选一。")
    data <- snapshot$data
    possible <- .qa_query_columns(snapshot)
    reserved <- c(fits[["group"]], fits[["y"]], fits[["test_col"]], fits[["init_col"]])
    columns <- setdiff(possible, reserved)
    fits$vars <- columns[vapply(data[columns], is.numeric, logical(1))]
    if (!length(fits$vars)) stop("没有可用的数值指标。")
  }
  fits$all_numeric <- NULL
  changed <- !identical(fits$vars, original$vars)
  if (spec$fun %in% c("run_pca", "run_fa")) {
    if (length(args$k) && length(args$target)) stop("固定个数与累计贡献率目标只能选一种。")
    if (length(args$rule) && (length(args$k) && args$rule != "manual" ||
        length(args$target) && args$rule != "cumulative")) stop("指定的保留准则与个数或贡献率目标不一致。")
    if (length(args$k)) fits$rule <- "manual"
    if (length(args$target)) fits$rule <- "cumulative"
    if (changed || any(c("rule", "k", "target", "basis", "rotation", "method") %in% names(args))) {
      fits$axis_names <- fits$factor_names <- fits$flip <- NULL
    }
    if (changed) fits$weights <- fits$drop_vars <- NULL
  }
  if (spec$fun == "run_da") fits <- .qa_da_args(fits, original, args)
  if (spec$fun == "run_cluster") fits <- .qa_cluster_args(fits, args)
  if (spec$fun %in% c("run_hw1", "run_hw2") && length(fits$vars)) {
    fits$x <- fits$vars
    fits$vars <- NULL
    if (!all(fits$x %in% original$x)) fits$new_pt <- NULL
  }
  if (spec$fun == "run_hw3") {
    if (!identical(fits$factors[1], original$factors[1])) fits$ref_levels <- NULL
    if (length(args$ref)) fits$ref_levels <- setNames(args$ref, fits$factors[1])
    fits$ref <- NULL
    if (!identical(fits$covar, original$covar) && is.null(args$covar_cut)) fits$covar_cut <- NULL
  }
  if (spec$fun == "run_hw3_cut" && "cuts" %in% names(args)) {
    if (length(args$cuts) && is.unsorted(args$cuts)) stop("请按递增顺序输入切点。")
    fits$break_sets <- if (length(args$cuts)) list(args$cuts) else list()
    fits$cuts <- NULL
  }
  if (spec$fun == "run_ancova" && length(args$group) && !length(args$ref)) fits$ref <- NULL
  if (spec$fun == "run_rm_anova") {
    if ("between" %in% names(args) && !length(args$ref_between)) fits$ref_between <- NULL
    if (length(args$wide_cols)) fits$time_levels <- NULL
  }
  fits
}

.qa_da_args <- function(fits, original, args) {
  # 原来手填的待判值按原指标顺序排列，换指标后不能再按位置匹配。
  if (!identical(fits$vars, original$vars)) {
    fits$new_cases <- NULL
    fits$case <- 0
    if (!length(fits$compare_vars) && all(original$vars %in% fits$vars)) fits$compare_vars <- original$vars
  }
  if (!all(c(fits$keep, fits$compare_vars, fits$transform_vars) %in% fits$vars)) {
    stop("保留项、对照项、变换项必须来自候选指标。")
  }
  selecting <- isTRUE(fits$selection %in% c("stepwise", "forward"))
  loo <- is.null(fits$validation) || fits$validation == "loo"
  if (isTRUE(args$nested) && (!selecting || !loo)) stop("每折重新筛选需要指定逐步或向前法以及留一法。")
  if (selecting) {
    if (is.null(fits$f_in)) fits$f_in <- formals(run_da)$f_in
    if (is.null(fits$f_out)) fits$f_out <- formals(run_da)$f_out
    if (fits$selection == "stepwise" && fits$f_out > fits$f_in) stop("剔除界值不能高于进入界值。")
  }
  fits
}

.qa_cluster_args <- function(fits, args) {
  if (length(args$k) && length(args$cut_height)) stop("截树高度与类数请二选一。")
  if (length(args$k)) fits$cut_height <- NULL
  variable <- isTRUE(fits$target %in% c("R", "corr"))
  if (variable || length(fits$distance) && fits$distance != "euclidean" || length(fits$cut_height)) {
    if (length(args$strategy) && args$strategy != "hierarchy") stop("该距离或截树规则只支持系统聚类。")
    fits$strategy <- "hierarchy"
  }
  if (variable || length(fits$distance) && !fits$distance %in% c("euclidean", "mahalanobis")) {
    if (!length(args$linkage) && !isTRUE(fits$linkage %in% .cl_general)) fits$linkage <- "average"
  }
  if (variable || !identical(fits$distance, "gower")) fits$nominal <- NULL
  fits
}

# 任何可替换的列均须属于同一份数据，现有标识列只可用于对齐。
# 同时约束分类展开、子集搜索、留一筛选和距离矩阵等高开销操作。
.qa_check_roles <- function(snapshot, params) {
  d <- snapshot$data
  fun <- snapshot$spec$fun
  fields <- c("vars", "group", "x", "y", "factors", "base", "block", "covar", "between", "wide_cols", "dv", "within")
  selected <- unlist(params[intersect(names(params), fields)], use.names = FALSE)
  if (!all(selected %in% .qa_query_columns(snapshot)) ||
      any(grepl("[`\\\\;~{}$]|^[.]{1,3}$", selected))) stop("请仅使用本题的可分析列，排除标识列和特殊列名。")
  if (fun == "run_classify" && !all(params$factors %in% params$vars)) stop("分类处理的列需要在所选指标中。")
  if (fun %in% c("run_hw1", "run_hw2", "run_hw3", "run_hw3_cut", "run_ancova") &&
      !length(params[["y"]])) stop("需要指定结局列。")
  if (fun == "run_da" && any(params$vars %in% c(params$group, params$test_col))) {
    stop("候选指标中不能包含分组或考核标记列。")
  }
  if (length(params$exclude_rows) && any(params$exclude_rows > nrow(d))) stop("排除行号超出数据范围。")

  p <- length(unique(selected))
  n <- nrow(d)
  if (fun == "run_cluster" && n > .cl_pair_limit) {
    only_kmeans <- identical(params$strategy, "kmeans") &&
      !isTRUE(params$init %in% c("ward", "density")) && !isTRUE(params$target %in% c("R", "corr"))
    if (!only_kmeans) stop("距离矩阵规模过大，请减少记录或仅运行随机初值的 K 均值。")
  }
  if (fun == "run_rm_anova") {
    subjects <- length(unique(d[[params$id]]))
    times <- if (length(params$wide_cols)) length(params$wide_cols) else length(unique(d[[params$within]]))
    if (subjects > 1000L || subjects * times > 4000L) stop("重复测量设计矩阵较大，请减少时点或在主界面运行。")
  }
  if (p > 64L || n > 20000L || n * p > 500000L ||
      (fun == "run_hw1" && length(params$x) > 12L) ||
      (fun == "run_da" && (is.null(params$validation) || params$validation == "loo") && n > 2000L) ||
      (fun == "run_fa" && length(params$n_obs) && isTRUE(params$n_obs > 20000L))) {
    stop("这次计算规模较大，请缩小指标范围或在主界面运行。")
  }
  categories <- c(params[["group"]], params$factors, params$between, params$within, params$block)
  if (fun %in% c("run_classify", "run_hw1", "run_hw2")) {
    columns <- c(params$vars, params$x)
    categorical <- !vapply(d[columns], is.numeric, logical(1))
    categories <- c(categories, columns[categorical])
  }
  for (nm in unique(categories)) {
    if (length(unique(d[[nm]])) > 24L) stop("分类水平过多，请核对分组和分类指标。")
  }
}

# 对照表原本每行都列出整组指标，改为只列一次入选项与指定对照项，
# 给回代和留一的分母、漏判、误报留足空间。
.qa_da_comparison <- function(result, params) {
  tab <- result$tables[["不同指标组合LDA"]]
  if (!NROW(tab)) return(NULL)
  note <- if (any(tab$考核 == "嵌套留一")) {
    "筛选后方案在每折重新筛选，其他对照固定指标。下面的入选项来自完整训练集。"
  } else if (any(tab$考核 == "留一")) "先在完整训练集筛选，再固定入选指标做留一。"
  comparison <- if (any(tab$方案 == "指定对照")) {
    paste("指定对照", paste(params$compare_vars, collapse = "、"))
  }
  tab$指标 <- NULL
  tab$错判率 <- ifelse(is.finite(tab$错判率), sprintf("%.2f%%", 100 * tab$错判率), "未估计")
  selected <- paste0("候选 ", length(params$vars), " 项，入选 ", result$meta$p, " 项，",
                     paste(result$meta$vars, collapse = "、"))
  threshold <- paste0("偏 F 进入条件 F > ", params$f_in,
                      if (params$selection == "stepwise") paste0("，剔除条件 F < ", params$f_out) else "，只进不出")
  steps <- result$tables[["逐步进出记录"]]
  if (NROW(steps)) {
    steps <- .qa_table_text(steps[c("操作", "指标", "偏F", "P值", "模型Λ")], "逐步进出记录", 1300L, attached = TRUE)
  }
  paste(c(threshold, note, selected, comparison, .qa_table_text(tab, "不同指标组合LDA", 1500L), steps), collapse = "\n")
}

# 统计函数报错可能包含原始值或对象标识，按错误类别返回简洁的修正建议。
.qa_analysis_error <- function(error) {
  message <- conditionMessage(error)
  advice <- if (grepl("奇异|共线|秩|不可逆|正定", message)) {
    "矩阵奇异或不满足求逆条件，请减少共线指标。"
  } else if (grepl("不足|水平|样本|空组合|完整记录", message)) {
    "请检查完整样本量、分类水平与各组的有效例数。"
  } else if (grepl("因子个数|主成分个数|收敛|特征值", message)) {
    "请减少保留个数或更换提取方法。"
  } else "请核对变量类型、参数组合和缺失情况。"
  stop("重算未完成。", advice, call. = FALSE)
}

.qa_reanalyze <- function(snapshot, args) {
  # 函数与分析分支均由本地快照决定，模型参数只能覆盖列出的选项。
  fun <- switch(snapshot$module,
    pca = run_pca, fa = run_fa, cluster = run_cluster, da = run_da, classify = run_classify,
    hw1 = run_hw1, hw2 = run_hw2,
    hw3 = if (identical(snapshot$spec$fun, "run_hw3_cut")) run_hw3_cut else run_hw3,
    hw4_ancova = run_ancova, hw4_rm = run_rm_anova, stop("当前模块无法重算。"))
  params <- .qa_analysis_args(snapshot, args)
  .qa_check_roles(snapshot, params)
  tryCatch({
    result <- do.call(fun, c(list(data = snapshot$data), params))
    result$meta$alpha <- if (length(params[["alpha"]])) params[["alpha"]] else .05
    # 分组或切点可以由模型指定，单例均值不能作为组级摘要交给模型。
    for (key in c("group_summary", "cell_means", "cut_group_summary", "group_descriptive", "descriptive_stats")) {
      table <- result$tables[[key]]
      count <- if (key == "cell_means") table[["n"]] else table[["N"]]
      if (any(count < 2L, na.rm = TRUE)) return("存在单例分组，无法提供该组的汇总结果。请更换分组或切点。")
    }
    extra <- if (snapshot$module == "da") .qa_da_comparison(result, params)
    if (length(extra)) result$tables[["逐步进出记录"]] <- NULL
    content <- paste(c(extra, .qa_context(result)), collapse = "\n\n")
    if (nchar(content) <= 6000L) return(content)
    lines <- strsplit(content, "\n", fixed = TRUE)[[1]]
    keep <- cumsum(nchar(lines) + 1L) <= 5960L
    paste(c(lines[keep], "（其余汇总内容已省略）"), collapse = "\n")
  }, error = .qa_analysis_error)
}
