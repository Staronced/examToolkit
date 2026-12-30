# 判别课件第 38 页预告。分类指标按类内条件独立模型计算，也可用二项 Logistic 回归。
classify_controls <- function(df, vars) {
  shiny::tagList(
    shiny::selectInput("classify_method", "判别规则",
      c("分类指标 · 朴素 Bayes" = "bayes", "分类指标 · 最大似然" = "ml",
        "二组 · Logistic 回归" = "logistic")),
    shiny::helpText("分组列为空的记录会作为待判对象。程序使用组别已知且指标完整的记录建模，并计算回代错判率。"),
    shiny::conditionalPanel("input.classify_method == 'bayes'",
      shiny::selectInput("classify_prior", "先验概率", c("样本构成" = "sample", "各组相等" = "equal"))),
    shiny::conditionalPanel("input.classify_method != 'logistic'",
      shiny::numericInput("classify_smooth", "每格平滑常数（0 为原频率）", 0, min = 0, step = .5),
      shiny::helpText("离散判别会将指标的每个取值视为一个类别，若分析连续指标请改用判别分析或 Logistic 回归。")),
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
  if (!is.finite(smooth) || smooth < 0) stop("平滑常数必须为非负数。")
  groups <- levels(y)
  count <- as.numeric(table(y[train]))
  q <- if (method == "ml" || prior == "equal") rep(1 / length(groups), length(groups)) else count / sum(count)
  score <- matrix(log(q), nrow(x), length(q), byrow = TRUE, dimnames = list(NULL, groups))
  tabs <- list()
  for (name in names(x)) {
    z <- factor(x[[name]][train])
    if (nlevels(z) > 50L || nlevels(z) == sum(train)) stop(name, " 的不同取值过多，请核对是否误选了连续指标或编号列。")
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
    "将各指标的条件概率相乘得到似然，把对象归入似然最大的组。"
  } else {
    setting <- if (prior == "equal") "假定各组先验概率相等" else "以训练集中各组的比例作为先验概率"
    paste0(setting, "，将先验概率与各指标条件概率连乘，按后验概率最大原则归类。")
  }
  smoothing <- if (smooth > 0) sprintf("为避免零频数导致条件概率为 0，各格频数均加 %.3g 后再估计条件概率。", smooth)
  unresolved <- rep("因最高得分并列而暂不归类", length(pred))
  unresolved[is.na(max_log)] <- "因某项指标取值在训练集中未出现而暂不归类"
  unresolved[is.infinite(max_log)] <- "因在各组的似然均为 0 而暂不归类"
  list(pred = pred, prob = probs, unresolved = unresolved,
       text = paste0(if (ncol(x) > 1L) "模型假定同一组内各指标相互独立。", smoothing, rule),
       tables = list(组别权重 = data.frame(组别 = groups, 训练例数 = count, 权重 = q),
                     条件概率 = do.call(rbind, tabs)))
}

classify_logit <- function(x, y, train, positive, cutoff, factors) {
  if (nlevels(y) != 2L) stop("二项 Logistic 回归仅适用于两个已知组别。")
  if (is.null(positive)) positive <- levels(y)[2]
  if (!positive %in% levels(y)) stop("所填阳性组编码不在分组水平中，可选值为 ", paste(levels(y), collapse = " 或 "), "。")
  negative <- setdiff(levels(y), positive)
  if (!is.finite(cutoff) || cutoff <= 0 || cutoff >= 1) stop("判为阳性的概率下限必须严格在 0 与 1 之间。")
  for (nm in intersect(names(x), factors)) x[[nm]] <- factor(x[[nm]])
  model_data <- x[train, , drop = FALSE]
  if (".event" %in% names(x)) stop("指标名与内部保留名 .event 冲突，请先将该列改名。")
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
  labels <- .regression_terms(fit)
  effects <- if (unstable) {
    "模型拟合出现未收敛、系数无法估计或预测概率紧贴 0 和 1 的情况，此时优势比估计不稳定，不宜直接据此下结论。"
  } else {
    terms <- coef_table[-1, , drop = FALSE]
    lines <- sprintf("%s，阳性的优势比（OR）为 %.4g（95%% 置信区间 %.4g～%.4g，%s）",
                     labels$leads, terms$OR, terms$下限, terms$上限, p_phrase(terms$P值))
    paste0(if (ncol(x) > 1) "控制其余指标后，", paste(lines, collapse = "。"), "。")
  }
  ref <- labels$references
  reference <- if (length(ref)) {
    paste0("分类指标的参照水平设为 ", paste(names(ref), ref, sep = " = ", collapse = "、"), "。")
  }
  list(pred = ifelse(p >= cutoff, positive, negative), prob = prob, effects = effects,
       unresolved = rep("因某项指标取值在训练集中未出现而暂不归类", length(p)), reference = reference,
       tables = list(Logistic回归 = coef_table), fit = fit, positive = positive, stable = !unstable)
}

# 保留每条记录的预测概率作为横坐标。相近的点依次堆叠，避免抖动改变界值两侧的判定。
.classify_probability_plot <- function(probability, truth, positive, cutoff, display) {
  keep <- is.finite(probability)
  probability <- probability[keep]
  actual <- as.integer(truth[keep] == positive) + 1L
  predicted <- as.integer(probability >= cutoff) + 1L
  mistakes <- tabulate(actual[actual != predicted], 2L)
  groups <- c(setdiff(names(display), positive), positive)
  threshold <- as.character(cutoff)
  hint <- sprintf("每个点代表一条记录，阳性预测概率达到 %s 就判为%s。上排红点是误报（%d 条），下排红点是漏判（%d 条）。",
                  threshold, .space_before_label(display[positive]), mistakes[1], mistakes[2])

  exam_plot(function() {
    palette <- .toolkit_palette
    graphics::par(mar = c(3.8, 1, 2.5, 1), mgp = c(2.2, .55, 0), bg = "white")
    graphics::plot.new()
    graphics::plot.window(xlim = c(-.023, 1.023), ylim = c(-.06, 2.2), xaxs = "i", yaxs = "i")
    graphics::axis(1, at = seq(0, 1, .2), tick = FALSE)
    graphics::title(main = "两组的预测概率分布 · 回代", xlab = "预测为阳性的概率")
    labels <- .classification_labels(display[groups], .44, .96)
    rows <- sprintf("实际%s · %s（n = %d）", c("阴性", "阳性"), labels, tabulate(actual, 2L))
    graphics::text(0, c(1.83, .83), rows, adj = 0, font = 2, cex = .96)
    graphics::text(1, c(1.83, .83), paste(c("误报", "漏判"), mistakes), adj = 1,
                   col = palette$red, cex = .96)
    graphics::segments(0, 0:1, 1, 0:1, col = grDevices::adjustcolor(palette$grey, .45))
    graphics::segments(cutoff, c(0, 1), cutoff, c(.72, 1.72), col = palette$blue, lty = 2, lwd = 2)
    caption <- paste("界值", threshold)
    margin <- graphics::strwidth(caption) / 2
    graphics::text(max(margin, min(1 - margin, cutoff)), 2.08, caption, col = palette$blue)
    if (!length(probability)) return(invisible(NULL))

    bins <- round(probability * 50)
    stack <- stats::ave(probability, actual, bins, FUN = seq_along)
    spacing <- min(.059, .68 / max(stack))
    colour <- ifelse(actual == predicted, palette$teal, palette$red)
    graphics::points(probability, 2 - actual + spacing * stack, pch = 16,
                     cex = min(1, max(.45, 18 * spacing)), col = grDevices::adjustcolor(colour, .8))
  }, height = 5.1, hint = hint)
}

#' 分组缺失且指标齐全的行仅用于预测。返回训练混淆矩阵、个案概率和方法明细。
run_classify <- function(data, vars, id_col = NULL, group, method = "bayes", prior = "sample",
                         smooth = 0, positive = NULL, cutoff = .5, factors = NULL) {
  args <- mget(setdiff(names(formals(run_classify)), "data"), envir = environment())
  if (!length(vars) || group %in% vars || anyDuplicated(c(group, vars, id_col))) stop("请至少选择 1 个指标和 1 个分组列，且指标、编号与分组列不能重复。")
  if (!method %in% c("bayes", "ml", "logistic") || !prior %in% c("sample", "equal")) stop("请检查判别规则与先验概率设置是否有效。")
  if (!all(c(id_col, group, vars) %in% names(data))) stop("所选变量不在数据表中，请重新选择。")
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
  if (nlevels(y) < 2 || any(table(y) < 2)) stop("至少需要两个已知组别，且每组至少包含 2 条完整记录。")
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
  counts <- as.numeric(table(y[train]))
  freq <- paste(display, exam_count(counts, subject, full = FALSE), collapse = "，")
  note <- sprintf("训练集共 %s（%s），用 %d 项指标进行%s。",
                  exam_count(sum(train), subject), freq, length(vars), name)
  if (any(!complete)) note <- paste0(note, "另有 ", exam_count(sum(!complete), subject), "因指标缺失或含非有限值被排除。")
  rule <- ans$text
  if (method == "logistic") {
    pos <- display[ans$positive]
    neg <- display[setdiff(levels(y), ans$positive)]
    rule <- paste0(sprintf("以%s为阳性组。", .space_before_label(pos)), ans$reference,
                   sprintf("当预测概率达到 %.3g 时判为%s，否则判为%s。", cutoff, .space_before_label(pos), .space_before_label(neg)))
  }
  err <- if (n) {
    paste0(sprintf("回代考核时，已归类的 %s中错判 %s，错判率为 %.2f%%（正确率 %.2f%%）。",
                   exam_count(n, subject), exam_count(wrong, subject, full = FALSE), rate * 100, (1 - rate) * 100),
           if (sum(train) > n) paste0("另有 ", exam_count(sum(train) - n, subject), "因最高得分并列而暂不归类，不计入分母。"))
  } else "回代考核时所有记录的最高得分均并列，无法计算错判率。"
  brief <- c(样本与方法 = note, 判别规则 = rule, 优势比 = ans$effects, 回代效果 = err)
  if (any(!train)) {
    unresolved <- ans$unresolved[!train & is.na(pred)]
    brief["待判结果"] <- .da_pending_text(references[!train], pred[!train], display, subject, unresolved)
  }
  detail <- brief
  if (method != "logistic") {
    detail["判别规则"] <- paste0(detail["判别规则"], "各指标在各组内的频数和条件概率见「条件概率」表。")
  } else if (isTRUE(ans$stable)) {
    detail["优势比"] <- paste0(detail["优势比"], "阳性优势等于阳性概率除以阴性概率。优势比大于 1 表示阳性概率较高，小于 1 表示阳性概率较低。")
  }
  detail["回代效果"] <- paste0(detail["回代效果"], "回代法在训练集上考核，通常会低估新数据的错判率。")
  report <- paste(detail, collapse = "\n\n")
  if (ncol(cm) > length(display)) colnames(cm)[ncol(cm)] <- "未决"
  plots <- list(混淆矩阵 = .classification_matrix_plot(list(回代 = cm), display, name))
  if (method == "logistic") {
    plots$预测概率分布 <- .classify_probability_plot(ans$prob[train, 2L], y[train], ans$positive, cutoff, display)
  }
  new_exam_res("classify", "分类资料与二项 Logistic 判别", mv_call_code("run_classify", args),
               c(list(回代混淆矩阵 = confusion, 个案判别 = cases), ans$tables),
               plots = plots,
               report_text = report, meta = list(n = sum(train), k = nlevels(y), p = length(vars),
                                                error = rate, validation_error = NA_real_, brief = brief,
                                                stable = ans$stable, positive = ans$positive,
                                                subject = subject, references = references, group_labels = display),
               models = list(fit = ans$fit))
}
