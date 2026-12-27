# 判别课件第 38 页预告。分类指标按类内条件独立模型计算，也可用二项 Logistic 回归。
classify_controls <- function(df, vars) {
  shiny::tagList(
    shiny::selectInput("classify_method", "判别规则",
      c("分类指标 · 朴素 Bayes" = "bayes", "分类指标 · 最大似然" = "ml",
        "二组 · Logistic 回归" = "logistic")),
    shiny::helpText("分组留空表示待判。用组别已知且指标齐全的记录建立模型，并计算回代错判率。"),
    shiny::conditionalPanel("input.classify_method == 'bayes'",
      shiny::selectInput("classify_prior", "先验概率", c("样本构成" = "sample", "各组相等" = "equal"))),
    shiny::conditionalPanel("input.classify_method != 'logistic'",
      shiny::numericInput("classify_smooth", "每格平滑常数（0 为原频率）", 0, min = 0, step = .5),
      shiny::helpText("每个取值按一个类别处理，连续指标请改用判别分析或 Logistic。")),
    shiny::conditionalPanel("input.classify_method == 'logistic'",
      shiny::textInput("classify_positive", "阳性组编码（留空时取第二个水平）"),
      shiny::numericInput("classify_cut", "判为阳性的概率下限", .5, min = 0, max = 1, step = .05),
      shiny::selectizeInput("classify_factor", "按分类处理的数值列", choices = vars, multiple = TRUE))
  )
}

classify_args <- function(input) {
  list(method = input$classify_method, prior = input$classify_prior, smooth = input$classify_smooth,
       positive = exam_maybe(input$classify_positive), cutoff = input$classify_cut,
       factors = input$classify_factor)
}

# 每组在对数尺度上累加各指标的条件概率，避免多项概率直接相乘下溢。
classify_discrete <- function(x, y, train, method, prior, smooth) {
  if (!is.finite(smooth) || smooth < 0) stop("平滑常数须为非负数。")
  groups <- levels(y)
  count <- as.numeric(table(y[train]))
  q <- if (method == "ml" || prior == "equal") rep(1 / length(groups), length(groups)) else count / sum(count)
  score <- matrix(log(q), nrow(x), length(q), byrow = TRUE, dimnames = list(NULL, groups))
  tabs <- list()
  for (name in names(x)) {
    z <- factor(x[[name]][train])
    if (nlevels(z) > 50L || nlevels(z) == sum(train)) stop(name, " 的类别太多，请核对是否为连续指标或编号。")
    freq <- table(y[train], z)
    cond <- unclass(prop.table(freq + smooth, margin = 1))
    observed <- match(as.character(x[[name]]), levels(z))
    score <- score + t(log(cond[, observed, drop = FALSE]))
    tabs[[name]] <- data.frame(指标 = name, 组别 = rep(groups, times = ncol(cond)),
      水平 = rep(colnames(cond), each = length(groups)), 频数 = as.vector(freq), 条件概率 = as.vector(cond))
  }
  max_log <- apply(score, 1, max)
  probs <- exp(score - max_log)
  probs <- probs / rowSums(probs)
  decided <- rowSums(score == max_log) == 1 & is.finite(max_log)
  pred <- groups[max.col(score, ties.method = "first")]
  pred[!decided] <- NA
  rule <- if (method == "ml") {
    "将各项条件概率相乘，归入似然最大的组。"
  } else {
    setting <- if (prior == "equal") "各组先验概率相等" else "用训练集中各组的比例估计先验概率"
    paste0(setting, "，按后验概率最大原则归类。")
  }
  smoothing <- if (smooth > 0) sprintf("各格频数加 %.3g 后计算条件概率。", smooth)
  unresolved <- rep("的最高得分并列，暂不归类", length(pred))
  unresolved[is.na(max_log)] <- "的某项指标取值在训练集中未出现，暂不归类"
  unresolved[is.infinite(max_log)] <- "在各组的似然均为零，暂不归类"
  list(pred = pred, prob = probs, unresolved = unresolved,
       text = paste0(if (ncol(x) > 1L) "假定组内各指标相互独立。", smoothing, rule),
       tables = list(组别权重 = data.frame(组别 = groups, 训练例数 = count, 权重 = q),
                     条件概率 = do.call(rbind, tabs)))
}

classify_logit <- function(x, y, train, positive, cutoff, factors) {
  if (nlevels(y) != 2L) stop("二项 Logistic 需要两个已知组。")
  if (is.null(positive)) positive <- levels(y)[2]
  if (!positive %in% levels(y)) stop("阳性组须为 ", paste(levels(y), collapse = " 或 "))
  negative <- setdiff(levels(y), positive)
  if (!is.finite(cutoff) || cutoff <= 0 || cutoff >= 1) stop("界值须严格在 0 与 1 之间。")
  for (nm in intersect(names(x), factors)) x[[nm]] <- factor(x[[nm]])
  model_data <- x[train, , drop = FALSE]
  if (".event" %in% names(x)) stop("请将重名指标 .event 改名。")
  model_data$.event <- as.integer(y[train] == positive)
  fit <- stats::glm(.event ~ ., data = model_data, family = stats::binomial())
  # 新水平没有可估计的系数。只把对应待判行留空，不损失其余预测。
  for (nm in names(fit$xlevels)) {
    x[[nm]] <- factor(x[[nm]], levels = fit$xlevels[[nm]])
  }
  p <- stats::predict(fit, newdata = x, type = "response", na.action = stats::na.pass)
  prob <- cbind(1 - p, p)
  colnames(prob) <- c(negative, positive)
  b <- summary(fit)$coefficients
  ci <- b[, 2] * stats::qnorm(.975)
  coef_table <- data.frame(项 = rownames(b), 系数 = b[, 1], 标准误 = b[, 2],
    OR = exp(b[, 1]), 下限 = exp(b[, 1] - ci), 上限 = exp(b[, 1] + ci), P值 = fmt_p(b[, 4]),
    row.names = NULL)
  unstable <- !fit$converged || anyNA(coef(fit)) || any(fitted(fit) < 1e-8 | fitted(fit) > 1 - 1e-8)
  effects <- if (unstable) {
    "模型存在极端拟合概率、未收敛或系数不可估的情形，优势比估计不稳定。"
  } else {
    terms <- coef_table[-1, , drop = FALSE]
    lines <- sprintf("%s 的优势比为 %.4g（95%% 置信区间 %.4g～%.4g，%s）",
                     terms$项, terms$OR, terms$下限, terms$上限, p_phrase(terms$P值))
    paste0(if (ncol(x) > 1) "控制其余指标后，", paste(lines, collapse = "。"), "。")
  }
  reference <- if (length(fit$xlevels)) {
    ref <- vapply(fit$xlevels, function(values) values[1], character(1))
    paste0("参照水平为 ", paste(names(ref), ref, sep = " = ", collapse = "、"), "。")
  }
  list(pred = ifelse(p >= cutoff, positive, negative), prob = prob, effects = effects,
       unresolved = rep("的某项指标取值在训练集中未出现，暂不归类", length(p)), reference = reference,
       tables = list(Logistic回归 = coef_table), fit = fit, positive = positive, stable = !unstable)
}

#' 分组缺失且指标齐全的行仅用于预测。返回训练混淆矩阵、个案概率和方法明细。
run_classify <- function(data, vars, id_col = NULL, group, method = "bayes", prior = "sample",
                         smooth = 0, positive = NULL, cutoff = .5, factors = NULL) {
  args <- mget(setdiff(names(formals(run_classify)), "data"), envir = environment())
  if (!length(vars) || group %in% vars || anyDuplicated(c(group, vars, id_col))) stop("请核对指标及分组。")
  if (!method %in% c("bayes", "ml", "logistic") || !prior %in% c("sample", "equal")) stop("请核对判别规则与先验设置。")
  if (!all(c(id_col, group, vars) %in% names(data))) stop("所选变量不在数据表中。")
  complete <- stats::complete.cases(data[vars])
  for (nm in vars) {
    if (is.numeric(data[[nm]])) complete <- complete & is.finite(data[[nm]])
  }
  rows <- which(complete)
  x <- data[rows, vars, drop = FALSE]
  y <- factor(data[[group]][rows])
  y[!nzchar(trimws(as.character(y)))] <- NA
  y <- droplevels(y)
  train <- !is.na(y)
  if (nlevels(y) < 2 || any(table(y) < 2)) stop("至少需要两个已知组，每组至少有两条完整记录。")
  ans <- if (method == "logistic") classify_logit(x, y, train, positive, cutoff, factors) else
    classify_discrete(x, y, train, method, prior, smooth)
  pred <- ans$pred
  evaluated <- train & !is.na(pred)
  n <- sum(evaluated)
  wrong <- sum(pred[evaluated] != y[evaluated])
  rate <- if (n) wrong / n else NA_real_
  cm <- table(y[train], factor(pred[train], levels = levels(y)), useNA = "ifany")
  confusion <- data.frame(实际 = rownames(cm), unclass(cm), check.names = FALSE, row.names = NULL)
  names(confusion) <- c("实际", paste0("判为_", ifelse(is.na(colnames(cm)), "未决", colnames(cm))))
  cases <- data.frame(行号 = rows, 编号 = if (is.null(id_col)) exam_file_rows(data)[rows] else data[[id_col]][rows],
    实际 = y, 判定 = pred, check.names = FALSE)
  names_prob <- paste0(if (method == "ml") "归一似然_" else "概率_", colnames(ans$prob))
  cases[names_prob] <- as.data.frame(ans$prob)
  name <- switch(method, bayes = "朴素 Bayes 判别", ml = "最大似然判别", logistic = "二项 Logistic 判别")
  subject <- exam_subject(data)
  references <- exam_ref(data, id_col, rows)
  display <- .da_group_labels(levels(y), attr(data, "exam_values")[[group]])
  note <- sprintf("训练集共 %s，分为 %d 组。用 %d 项指标进行%s。",
                  exam_count(sum(train), subject), nlevels(y), length(vars), name)
  if (any(!complete)) note <- paste0(note, "另有 ", exam_count(sum(!complete), subject), "因指标不全被排除。")
  rule <- ans$text
  if (method == "logistic") {
    pos <- display[ans$positive]
    neg <- display[setdiff(levels(y), ans$positive)]
    rule <- paste0(sprintf("以%s为阳性组。", pos), ans$reference,
                   sprintf("预测概率达到 %.3g 时判为 %s，否则判为 %s。", cutoff, pos, neg))
  }
  err <- if (n) {
    paste0(sprintf("回代时，已归类的 %s中错判 %s，错判率为 %.2f%%。",
                   exam_count(n, subject), exam_count(wrong, subject, full = FALSE), rate * 100),
           if (sum(train) > n) paste0("另有 ", exam_count(sum(train) - n, subject), "的最高得分并列，暂不归类。"))
  } else "回代时最高得分均并列，无法计算错判率。"
  brief <- c(样本与方法 = note, 判别规则 = rule, 优势比 = ans$effects, 回代效果 = err)
  if (any(!train)) {
    unresolved <- ans$unresolved[!train & is.na(pred)]
    brief["待判结果"] <- .da_pending_text(references[!train], pred[!train], display, subject, unresolved)
  }
  report <- paste(brief, collapse = "\n\n")
  new_exam_res("classify", "分类资料与二项 Logistic 判别", mv_call_code("run_classify", args),
               c(list(回代混淆矩阵 = confusion, 个案判别 = cases), ans$tables),
               report_text = report, meta = list(n = sum(train), k = nlevels(y), p = length(vars),
                                                error = rate, validation_error = NA_real_, brief = brief,
                                                stable = ans$stable, positive = ans$positive,
                                                subject = subject, references = references, group_labels = display),
               models = list(fit = ans$fit))
}
