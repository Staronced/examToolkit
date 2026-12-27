# 工作台的模块、内置数据与变量初选。示例只依赖项目内的文件。
mv_modules <- c("主成分与主成分回归" = "pca", "因子分析" = "fa", "聚类分析" = "cluster",
                "判别分析" = "da", "分类资料与 Logistic 判别" = "classify")
reg_modules <- c("多重线性回归" = "hw1", "回归诊断与强影响点" = "hw2",
                 "一般线性模型" = "hw3", "协方差分析" = "hw4_ancova",
                 "重复测量方差分析" = "hw4_rm")
exam_modules <- c(mv_modules, reg_modules)

exam_samples <- c(
  "六门成绩 · 主成分 / 因子" = "multivariate/six.csv",
  "九项能力测验 · 因子" = "multivariate/hs.csv",
  "左右手握力 · 二维主轴" = "multivariate/grip.csv",
  "小学生 · 综合评价" = "multivariate/students.csv",
  "血糖 · 主成分回归与岭回归" = "multivariate/datasetB.csv",
  "六个民族 · Q 型聚类" = "multivariate/ex1.csv",
  "人体指标相关阵 · 变量聚类" = "multivariate/ex2_corr.csv",
  "31 省卫生服务 · 聚类" = "multivariate/provinces.csv",
  "胃癌 · 两组判别" = "multivariate/gastric_cancer.csv",
  "鸢尾花 · 三组判别" = "multivariate/iris.csv",
  "WDBC · 形态指标" = "multivariate/wdbc.csv",
  "2023 · data1 空气污染" = "2023/data1.sav",
  "2023 · data2 问卷 17 项" = "2023/data2.sav",
  "2023 · data3 耳部测量" = "2023/data3.sav",
  "2023 · data4 三组资料" = "2023/data4.sav",
  "2023 · data5 心梗与对照" = "2023/data5.sav",
  "回归 · datasetA" = "regression/datasetA.csv",
  "诊断 · datasetB" = "regression/datasetB.csv",
  "筛选 · 糖尿病 27 例" = "regression/diabetes27_hw.csv",
  "一般线性模型 · datasetC" = "regression/datasetC_glm.csv",
  "析因 · 两种药物剂量" = "regression/data.csv",
  "协方差 · 血压" = "regression/bp.csv",
  "协方差 · 三组膝关节" = "regression/knee3.csv",
  "重复测量 · 宽表" = "regression/dm.csv",
  "重复测量 · 长表" = "regression/df_long.csv",
  "重复测量 · 卒中" = "regression/stroke.csv"
)
# 在本机原有的课程项目中，仍可用原始示例复算课件。
# 安装包和从 GitHub 下载的源代码只含独立生成的模拟数据。
course_examples <- function() {
  !isNamespace(environment(course_examples)) && file.exists("examples/multivariate/six.csv")
}

if (course_examples()) {
  exam_samples["31 省卫生服务 · 聚类"] <- "multivariate/卫生服务利用_31省_2023.csv"
}

exam_resource <- function(...) {
  if (isNamespace(environment(exam_resource))) {
    return(system.file(..., package = "examToolkit", mustWork = TRUE))
  }
  file.path("inst", ...)
}

# 返回示例索引或指定示例的完整路径，安装版不依赖当前工作目录。
exam_example <- function(file = NULL) {
  if (is.null(file)) return(exam_samples)
  if (length(file) != 1L || !file %in% exam_samples) {
    stop("请用 exam_example() 查看可用的示例文件名。", call. = FALSE)
  }
  if (course_examples()) return(normalizePath(file.path("examples", file), mustWork = TRUE))
  exam_resource("examples", file)
}

exam_defaults <- c(pca = "multivariate/six.csv", fa = "multivariate/hs.csv",
                   cluster = "multivariate/ex1.csv", da = "multivariate/gastric_cancer.csv",
                   classify = "regression/datasetC_glm.csv", hw1 = "regression/datasetA.csv",
                   hw2 = "regression/datasetB.csv", hw3 = "regression/datasetC_glm.csv",
                   hw4_ancova = "regression/bp.csv", hw4_rm = "regression/dm.csv")

# 采用列名匹配课内数据。上传数据未命中时，只给出候选列，需核对变量角色。
exam_roles <- function(df, module) {
  fields <- setdiff(names(df), attr(df, "exam_derived"))
  numeric_cols <- fields[vapply(df[fields], is.numeric, logical(1))]
  first_match <- function(names, fallback = "") {
    found <- fields[match(tolower(names), tolower(fields), nomatch = 0L)]
    if (length(found)) found[1] else fallback
  }
  identifiers <- c("学号", "学生编号", "student_id", "studentid", "患者编号", "病历号", "patient_id",
                   "受试者编号", "subject_id", "受访者编号", "问卷编号", "respondent_id", "id", "seqn", "编号")
  id <- first_match(c(identifiers, "姓名", "学生姓名", "name", "地区", "地区名称", "民族", "省份", "城市", "企业名称", "day"))
  if (!nzchar(id) && nrow(df) + 1L == ncol(df) &&
      setequal(df[[1]], fields[-1])) id <- fields[1]
  group <- first_match(c("group", "g", "diagnosis", "species", "class", "类别", "分组", "组别", "ov"))
  if (module %in% c("da", "classify") && !nzchar(group) && length(attr(df, "exam_cluster"))) {
    group <- attr(df, "exam_cluster")
  }
  if (module %in% c("da", "classify") && !nzchar(group)) {
    counts <- vapply(df[fields], function(v) length(unique(v[!is.na(v)])), integer(1))
    candidates <- setdiff(fields[counts >= 2 & counts <= 8], id)
    if (length(candidates)) group <- tail(candidates, 1L)
  }
  id_fields <- fields[tolower(fields) %in% identifiers]
  vars <- setdiff(numeric_cols, c(id, id_fields, group, "group_label"))
  if (all(paste0("x", 1:9) %in% fields) && "school" %in% fields) vars <- paste0("x", 1:9)
  if (all(c("bmi", "waist", "age", "glu") %in% fields)) vars <- c("bmi", "waist", "age")
  if (all(c("EC", "EK", "EZ", "EI", "AI", "EX", "ECX") %in% fields)) vars <- c("EC", "EK", "EZ")
  if (all(c("地区", "每千人口入院人次", "床位周转次数") %in% fields)) {
    vars <- intersect(c("每千人口入院人次", "床位周转次数", "3岁以下儿童系统管理率(%)",
                        "孕产妇系统管理率(%)"), fields)
  }
  if (all(c("diagnosis", "concave_points_worst", "radius_worst", "texture_worst") %in% fields)) {
    vars <- if (module %in% c("da", "classify")) {
      c("concave_points_worst", "radius_worst", "texture_worst")
    } else grep("_mean$", fields, value = TRUE)
  }
  if (module == "classify" && all(c("sex", "bmi3", "ov") %in% fields)) {
    group <- "sex"
    vars <- "bmi3"
  }
  scores <- intersect(attr(df, "exam_scores"), names(df))
  if (module %in% c("cluster", "da") && length(scores)) vars <- scores
  list(vars = vars, group = group, id = id)
}

exam_maybe <- function(x) {
  if (length(x) && nzchar(trimws(x))) trimws(x) else NULL
}

exam_prediction <- function(df, x, text) {
  if (is.null(exam_maybe(text))) return(NULL)
  values <- trimws(strsplit(text, "[,，]")[[1]])
  if (length(values) != length(x)) stop("请按所选自变量的顺序各填一个值，用逗号分隔。")
  point <- df[1, x, drop = FALSE]
  for (i in seq_along(x)) {
    v <- df[[x[i]]]
    if (is.numeric(v)) {
      val <- suppressWarnings(as.numeric(values[i]))
      if (!is.finite(val)) stop("请为 ", x[i], " 填写一个数值。")
    } else {
      val <- values[i]
      if (!val %in% as.character(v)) stop("请从 ", x[i], " 的实际取值中选择，可选值有 ", paste(unique(v[!is.na(v)]), collapse = "、"), "。")
    }
    point[[i]] <- val
  }
  point
}

# 每一条分析路径只在这里组装一次参数，同一份设置用于计算和重现。
exam_arguments <- function(input, df, exclude_override = NULL) {
  m <- input$module
  if (m %in% mv_modules) {
    vars <- input$mv_vars
    if (!length(vars)) stop("请至少选择一个分析指标。")
    id <- exam_maybe(input$mv_id)
    group <- if (m %in% c("da", "classify")) exam_maybe(input$mv_group)
    if (m %in% c("da", "classify") && is.null(group)) stop("请选择已知分组列。")
    if (anyDuplicated(c(vars, id, group))) stop("同一列只能选作分析指标、对象标识或已知分组中的一项。")
    common <- list(vars = vars, id_col = id)
    if (!is.null(group)) common$group <- group
    specific <- switch(m, pca = pca_args(input), fa = fa_args(input),
                       cluster = cluster_args(input), da = da_args(input),
                       classify = classify_args(input))
    return(list(fun = paste0("run_", m), args = c(common, specific)))
  }
  if (m %in% c("hw1", "hw2")) {
    x <- input$reg_x
    y <- input$reg_y
    if (!length(y) || !nzchar(y) || !length(x) || y %in% x) stop("请选择因变量和至少一个不同的自变量。")
    if (m == "hw1") {
      return(list(fun = "run_hw1", args = list(y = y, x = x, alpha_in = input$hw1_alpha_in,
        alpha_out = input$hw1_alpha, new_pt = exam_prediction(df, x, input$hw1_prediction))))
    }
    exclude <- if (is.null(exclude_override)) input$hw2_exclude else exclude_override
    return(list(fun = "run_hw2", args = list(y = y, x = x, id_col = exam_maybe(input$hw2_id),
      exclude_rows = exam_rows(exclude, nrow(df)), robust_type = input$hw2_hc)))
  }
  if (m == "hw3" && input$hw3_mode == "cut") {
    return(list(fun = "run_hw3_cut", args = list(y = input$hw3_y, x = input$hw3_cutx,
      break_sets = .parse_break_sets(input$hw3_breaks), right = as.logical(input$hw3_right))))
  }
  if (m == "hw3") {
    f <- input$hw3_factors
    if (!length(f)) stop("请选择一个或两个分类因子。")
    ref <- exam_maybe(input$hw3_ref)
    if (!is.null(ref)) names(ref) <- f[1]
    cut <- switch(input$hw3_covcut, auto = numeric(), manual = {
      sets <- .parse_break_sets(input$hw3_covcut_breaks)
      if (length(sets) != 1L) stop("请只填一套协变量切点，多个切点之间用逗号分隔。")
      sets[[1]]
    }, NULL)
    return(list(fun = "run_hw3", args = list(y = input$hw3_y, factors = f,
      block = exam_maybe(input$hw3_block), covar = exam_maybe(input$hw3_covar),
      ref_levels = ref, covar_cut = cut)))
  }
  if (m == "hw4_ancova") {
    return(list(fun = "run_ancova", args = list(y = input$anc_y, group = input$anc_group,
      base = input$anc_base, ref = exam_maybe(input$anc_ref))))
  }
  args <- list(id = input$rm_id, between = exam_maybe(input$rm_between),
               ref_between = exam_maybe(input$rm_ref))
  if (input$rm_shape == "wide") {
    if (length(input$rm_wide_cols) < 2L) stop("请按顺序选择至少两个时点。")
    args$wide_cols <- input$rm_wide_cols
  } else {
    args$dv <- input$rm_dv
    args$within <- input$rm_within
    order <- exam_maybe(input$rm_time_levels)
    if (!is.null(order)) args$time_levels <- trimws(strsplit(order, "[,，]")[[1]])
  }
  list(fun = "run_rm_anova", args = args)
}

# 用行号对齐结果，不依赖行名或 ID 的唯一性。未纳入分析的行留空。
exam_augment <- function(data, res, retained = seq_len(nrow(data))) {
  tab <- switch(res$module, pca = , fa = res$tables[["个体得分"]],
                cluster = res$tables[["分类结果"]], da = , classify = res$tables[["个案判别"]])
  if (is.null(tab)) return(NULL)
  index <- intersect(c("原行号", "行号"), names(tab))
  if (!length(index)) return(NULL)
  use <- which(!is.na(tab[[index[1]]]))
  pos <- retained[tab[[index[1]]][use]]
  if (!length(pos) || anyNA(pos) || anyDuplicated(pos)) return(NULL)
  keep <- setdiff(names(tab), c(index, "标识", "对象", "编号", "用途", "实际"))
  if (!length(keep)) return(NULL)
  extra <- tab[use, keep, drop = FALSE]
  names(extra) <- paste0(toupper(res$module), "_", keep)
  ans <- cbind(data, extra[match(seq_len(nrow(data)), pos), , drop = FALSE])
  names(ans) <- make.unique(names(ans))
  added <- names(ans)[ncol(data) + seq_along(keep)]
  attr(ans, "exam_derived") <- c(attr(data, "exam_derived"), added)
  # 只把本次保留的轴作为下一步默认指标。重名时沿用 make.unique 的实际列名。
  attr(ans, "exam_scores") <- if (res$module %in% c("pca", "fa")) {
    added[grepl("^(PC|F)[0-9]+$", keep)]
  } else attr(data, "exam_scores")
  attr(ans, "exam_score_inputs") <- if (res$module %in% c("pca", "fa")) {
    res$tables$描述统计$变量
  } else attr(data, "exam_score_inputs")
  attr(ans, "exam_cluster") <- if (res$module == "cluster") added[keep == "类别"] else attr(data, "exam_cluster")
  attr(ans, "exam_labels") <- attr(data, "exam_labels")
  attr(ans, "exam_values") <- attr(data, "exam_values")
  attr(ans, "exam_domains") <- attr(data, "exam_domains")
  attr(ans, "exam_course_labels") <- attr(data, "exam_course_labels")
  attr(ans, "exam_subject") <- attr(data, "exam_subject")
  attr(ans, "exam_file_rows") <- attr(data, "exam_file_rows")
  ans
}

# 上传文件重跑时重新选择，避免把临时上传路径或数据内容写进脚本。
exam_script <- function(steps, options, source, sample) {
  path <- if (source == "sample") call("exam_example", sample) else quote(file.choose())
  read_call <- as.call(c(list(quote(read_exam_data), path), options))
  lines <- if (isNamespace(environment(exam_script))) {
    "library(examToolkit)"
  } else {
    c('# 在 exam_toolkit 项目根目录运行',
      'source("R/00_utils_report.R", encoding = "UTF-8")',
      'load_exam_toolkit(".")')
  }
  lines <- c(lines, paste0("df <- ", exam_literal(read_call)))
  for (i in seq_along(steps)) {
    step <- steps[[i]]
    if (length(step$excluded)) {
      lines <- c(lines, "before <- df", paste0("keep <- setdiff(seq_len(nrow(df)), ", exam_literal(step$excluded), ")"),
                 "df <- before[keep, , drop = FALSE]", 'attr(df, "exam_file_rows") <- keep')
    }
    if (length(step$subject)) {
      lines <- c(lines, paste0('attr(df, "exam_subject") <- ', exam_literal(step$subject)))
    }
    lines <- c(lines, mv_call_code(step$spec$fun, step$spec$args))
    if (i < length(steps)) {
      join <- if (length(step$excluded)) "exam_augment(before, res, keep)" else "exam_augment(df, res)"
      lines <- c(lines, paste0("df <- ", join))
    }
  }
  paste(lines, collapse = "\n")
}
