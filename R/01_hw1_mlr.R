## ======================================================================
## 01_hw1_mlr.R — Lecture 1: Multiple Linear Regression Toolkit
## ======================================================================

# 两个回归模块共用检查。因子要以完整样本中实际出现的水平拟合。
.regression_frame <- function(df, y, x) {
  if (length(y) != 1L || !length(x) || anyDuplicated(c(y, x))) stop("请选择一个因变量和互不重复的自变量。")
  if (!all(c(y, x) %in% names(df))) stop("所选变量不在数据中，请核对列名。")
  if (!is.numeric(df[[y]])) stop("线性回归的因变量应为连续数值型变量。")
  for (v in c(y, x)) {
    if (is.character(df[[v]]) || is.logical(df[[v]])) df[[v]] <- factor(df[[v]])
    if (is.factor(df[[v]]) && any(table(df[[v]]) == 0)) df[[v]] <- droplevels(df[[v]])
    if (is.numeric(df[[v]]) && any(!is.finite(df[[v]]))) stop("变量 ", v, " 含非有限值，请检查原始数据。")
    if (length(unique(df[[v]])) < 2L) stop("变量 ", v, " 在完整样本中为常数或仅剩一个水平，无法估计回归系数。")
  }
  df
}

.regression_check <- function(fit, min_df) {
  alias <- names(stats::coef(fit))[is.na(stats::coef(fit))]
  if (length(alias)) {
    stop("设计矩阵不满秩，以下项因完全共线或存在空组合而无法单独估计，请核对重复列、派生变量和哑变量编码，涉及项为 ",
         paste(alias, collapse = "、"), "。")
  }
  if (stats::df.residual(fit) < min_df) stop("剩余自由度不足，请核对有效样本量和分类变量水平数。")
  y <- stats::model.response(stats::model.frame(fit))
  if (!is.numeric(y) || stats::sd(y) == 0) stop("请选用存在变异的连续数值型因变量。")
  if (stats::deviance(fit) <= .Machine$double.eps^2 * 100 * sum((y - mean(y))^2)) {
    stop("模型几乎完全拟合，残差变异为零或低于数值精度，请检查是否误选因变量的重编码列。")
  }
}

.build_hw1_code <- function(data_name, y, x, alpha_out, new_pt, alpha_in = 0.05) {
  call <- as.call(list(as.name("run_hw1"), data = as.name(data_name), y = y, x = x,
                       new_pt = new_pt, alpha_out = alpha_out, alpha_in = alpha_in))
  paste(c(paste0("res <- ", exam_literal(call)),
          "fit_full <- res$models$full", "summary(fit_full)", "confint(fit_full)",
          "drop1(fit_full, test = 'F')", "res$tables$selection_summary",
          "predict(fit_full, newdata = res$meta$new_pt, interval = 'confidence')",
          "predict(fit_full, newdata = res$meta$new_pt, interval = 'prediction')"), collapse = "\n")
}

# 预测点按训练样本的实际水平编码，避免新水平被悄悄置为缺失。
.regression_point <- function(df, x, new_pt) {
  supplied <- !is.null(new_pt)
  if (supplied && (!is.data.frame(new_pt) || nrow(new_pt) != 1L || !all(x %in% names(new_pt)))) {
    stop("预测点应为包含全部自变量的一行数据框。")
  }
  point <- df[1L, x, drop = FALSE]
  for (v in x) {
    train <- df[[v]]
    if (is.factor(train)) {
      value <- if (supplied) as.character(new_pt[[v]]) else levels(train)[1]
      if (!value %in% levels(train)) {
        stop("变量 ", v, " 指定的预测水平未出现在建模样本中，可选水平为 ", paste(levels(train), collapse = "、"), "。")
      }
      point[[v]] <- factor(value, levels = levels(train), ordered = is.ordered(train))
    } else {
      value <- if (supplied) new_pt[[v]] else mean(train)
      if (!is.numeric(value) || !is.finite(value)) stop("变量 ", v, " 的预测值须为有限数值。")
      point[[v]] <- value
    }
  }
  point
}

.regression_domain <- function(df, x, point, fit, se_ci) {
  outside <- character()
  for (v in x) {
    if (!is.numeric(df[[v]])) next
    limits <- range(df[[v]])
    if (point[[v]] < limits[1] || point[[v]] > limits[2]) {
      outside <- c(outside, sprintf("%s（样本范围 %.5g 至 %.5g）", v, limits[1], limits[2]))
    }
  }
  if (length(outside)) {
    return(paste0("预测点中 ", paste(outside, collapse = "、"), " 超出建模样本的观测范围，属于外推。"))
  }
  h <- (se_ci / stats::sigma(fit))^2
  largest <- max(stats::hatvalues(fit))
  if (h > largest + 1e-8) {
    return(sprintf("各自变量均在样本范围内，预测点的杠杆值为 %.4f，高于样本最大值 %.4f，联合取值可能涉及外推。", h, largest))
  }
  "预测点中各自变量的取值及联合位置均在建模样本的观测范围内，属于内插预测。"
}

# 无交互项的线性和 Logistic 模型共用。用实际编码识别参照水平，
# 避免从拼在一起的列名猜测变量和组别。其他对比编码保留原项名。
.regression_terms <- function(fit) {
  mm <- stats::model.matrix(fit)
  assignment <- attr(mm, "assign")[-1L]
  labels <- colnames(mm)[-1L]
  leads <- paste(labels, "每增加 1 个单位")
  references <- character()
  frame <- stats::model.frame(fit)
  variables <- .unbt(attr(stats::terms(fit), "term.labels"))
  for (name in intersect(variables, names(frame))) {
    values <- frame[[name]]
    if (is.numeric(values)) next
    cols <- which(assignment == match(name, variables))
    first <- !duplicated(values)
    groups <- as.character(values[first])
    codes <- mm[first, cols + 1L, drop = FALSE]
    if (!all(codes %in% 0:1) || any(colSums(codes) != 1) || any(rowSums(codes) > 1)) next
    reference <- groups[rowSums(codes) == 0]
    if (length(reference) != 1L) next
    compared <- groups[apply(codes, 2, which.max)]
    references[name] <- reference
    leads[cols] <- sprintf("在 %s 中，%s 与参考组 %s 相比", name, compared, reference)
    labels[cols] <- sprintf("I(%s = %s)", name, compared)
  }
  list(labels = labels, leads = leads, references = references)
}

# 依据实际设计矩阵识别参考编码，其他对比沿用模型的系数名称。
.regression_slopes <- function(df, fit, x, y, coef_tbl, drop_table) {
  mm <- stats::model.matrix(fit)
  term_id <- attr(mm, "assign")
  cf <- summary(fit)$coefficients
  bounds <- stats::confint(fit)
  lines <- character()
  explained_std <- FALSE
  for (i in seq_along(x)) {
    var <- x[i]
    indices <- which(term_id == i)
    factor_var <- is.factor(df[[var]])
    if (factor_var) {
      test <- drop_table[i + 1L, ]
      lines <- c(lines, sprintf("分类变量 %s 的整体偏 F 检验结果为 F(%d, %d) = %.3f，%s，%s。",
                 var, test$Df, stats::df.residual(fit), test[["F value"]], p_phrase(test[["Pr(>F)"]]),
                 if (isTRUE(test[["Pr(>F)"]] < .05)) "各组均值存在统计学差异" else "各组均值差异无统计学意义"))
    }
    for (j in indices) {
      term <- colnames(mm)[j]
      b <- cf[j, 1]
      sig_flag <- cf[j, 4] < .05
      direction <- if (b > 0) "增加" else if (b < 0) "减少" else "基本不变"
      change_txt <- if (b == 0) {
        sprintf("%s 的均值预计基本不变", y)
      } else {
        sprintf("%s 的均值预计%s %s 个单位", y, direction, .fmt_num(abs(b)))
      }
      if (factor_var) {
        code <- mm[match(levels(df[[var]]), df[[var]]), j]
        ref <- rowSums(abs(mm[, indices, drop = FALSE])) == 0
        treatment <- any(ref) && all(code %in% c(0, 1)) && sum(code) == 1
        if (treatment) {
          grp_lv <- levels(df[[var]])[which(code == 1)]
          ref_lv <- as.character(df[[var]][which(ref)[1]])
          lead <- sprintf("当 %s 取 %s 时，与参考组 %s 相比", var, grp_lv, ref_lv)
          evidence <- if (sig_flag) "两组差异有统计学意义（95% 置信区间不含 0）" else "两组差异无统计学意义（95% 置信区间包含 0）"
        } else {
          lead <- paste0("按当前对比编码，", term, " 每增加 1 个单位")
          evidence <- if (sig_flag) "该效应有统计学意义（95% 置信区间不含 0）" else "该效应无统计学意义（95% 置信区间包含 0）"
        }
      } else {
        lead <- paste0(var, " 每增加 1 个单位")
        evidence <- if (sig_flag) "该偏回归效应有统计学意义（95% 置信区间不含 0）" else "该偏回归效应无统计学意义（95% 置信区间包含 0）"
      }
      txt <- sprintf("%s，%s（偏回归系数 b = %s，95%% 置信区间 [%s, %s]，t = %.3f，%s），%s。",
                     lead, change_txt, .fmt_num(b), .fmt_num(bounds[j, 1]), .fmt_num(bounds[j, 2]),
                     cf[j, 3], p_phrase(cf[j, 4]), evidence)
      if (!factor_var) {
        if (!explained_std) {
          txt <- paste0(txt, sprintf("其标准化偏回归系数 b* = %.4f（消除量纲后的相对作用大小），偏相关系数 r = %.4f（控制其余变量后的线性相关强度）。",
                                     coef_tbl$Std_Beta[j], coef_tbl$Partial_r[j]))
          explained_std <- TRUE
        } else {
          txt <- paste0(txt, sprintf("其标准化偏回归系数 b* = %.4f，偏相关系数 r = %.4f。",
                                     coef_tbl$Std_Beta[j], coef_tbl$Partial_r[j]))
        }
      }
      lines <- c(lines, txt)
    }
  }
  paste(lines, collapse = "\n")
}

.regression_adjustment <- function(tbl) {
  reverse <- which(tbl$Crude_b * tbl$Adj_b < 0)
  changed <- which(is.finite(tbl$Pct_Change) & abs(tbl$Pct_Change) >= 10)
  near <- which(!is.finite(tbl$Pct_Change))
  notes <- character()
  if (length(reverse)) {
    notes <- paste0("对比单因素粗回归与多因素调整模型，控制其余自变量后，",
                    paste(tbl$Term[reverse], collapse = "、"), " 的回归系数方向发生反转。")
  }
  if (length(changed)) {
    i <- changed[which.max(abs(tbl$Pct_Change[changed]))]
    notes <- c(notes, sprintf("调整前后共有 %d 项的回归系数相对变化幅度达到或超过 10%%，其中 %s 的变化最明显，系数由单因素粗回归的 %.4f 调整为 %.4f（相对变化 %+.2f%%），提示控制其余变量对该项估计影响较大。",
                              length(changed), tbl$Term[i], tbl$Crude_b[i], tbl$Adj_b[i], tbl$Pct_Change[i]))
  } else if (length(near) < nrow(tbl)) {
    notes <- c(notes, "对比单因素粗回归与多因素调整模型，各可比较项的回归系数相对变化幅度均小于 10%，调整前后估计较为稳定。")
  }
  if (length(near)) {
    notes <- c(notes, paste0(paste(tbl$Term[near], collapse = "、"),
                             " 的单因素粗回归系数接近 0，不宜用相对变化百分比衡量，请结合表中的绝对变化量判断。"))
  }
  paste(notes, collapse = "")
}

.regression_selection <- function(sel, alpha_in, alpha_out) {
  methods <- sel$summary[-1, , drop = FALSE]
  sets <- unique(methods$Selected)
  intro <- sprintf("变量筛选采用引入 P 值阈值 %g、剔除 P 值阈值 %g。", alpha_in, alpha_out)
  if (length(sets) == 1L) {
    return(paste0(intro, "P 值法、赤池信息准则（AIC）法及最优子集法的结果一致，均", .selection_result(sets), "。"))
  }
  selected <- function(label) .selection_result(methods$Selected[methods$Method == label][1])
  paste0(intro, "不同筛选方法共得到 ", length(sets), " 种变量组合，其中 P 值逐步法", selected("逐步法 (P 值)"),
         "，按赤池信息准则（AIC，越小越优）的逐步法", selected("逐步法 (AIC)"), "，最终模型宜结合专业意义与拟合指标综合确定。")
}

.selection_result <- function(terms) {
  if (identical(terms, "(仅截距)")) return("仅保留截距项")
  paste0("选出 ", terms)
}

.backward_alpha <- function(fit, data, alpha_out = 0.10) {
  cur <- fit
  steps <- list()
  step_i <- 1L
  repeat {
    d1 <- stats::drop1(cur, test = "F")
    terms_rows <- rownames(d1)[-1]
    if (length(terms_rows) <= 1L) break
    pvals <- d1[terms_rows, "Pr(>F)"]
    idx_max <- which.max(pvals)
    max_p <- pvals[idx_max]
    if (is.na(max_p) || max_p <= alpha_out) break
    drop_term <- terms_rows[idx_max]
    steps[[step_i]] <- data.frame(
      Step = step_i,
      Removed = drop_term,
      F_value = round(d1[drop_term, "F value"], 4),
      P_value = signif(max_p, 4),
      AIC_after = NA_real_,
      stringsAsFactors = FALSE
    )
    new_fml <- stats::update.formula(stats::formula(cur), paste(". ~ . -", drop_term))
    cur <- stats::lm(new_fml, data = data)
    steps[[step_i]]$AIC_after <- round(stats::AIC(cur), 3)
    step_i <- step_i + 1L
  }
  list(
    final_fit = cur,
    steps_df = if (length(steps) > 0) do.call(rbind, steps) else NULL
  )
}

#' Run Lecture 1 Multiple Linear Regression Suite
#'
#' @param data data.frame
#' @param y character, outcome column name
#' @param x character vector, predictor column names
#' @param new_pt optional 1-row data.frame for CI vs PI prediction (defaults to sample means/modes)
#' @param alpha_out numeric threshold for sequential backward drop1() (default 0.10)
#' @param data_name label used in reproducible R code output
#' @return object of class \code{exam_res}
run_hw1 <- function(data, y, x, new_pt = NULL, alpha_out = 0.10, alpha_in = 0.05,
                    data_name = "df") {
  stopifnot(is.data.frame(data), length(y) == 1L, length(x) >= 1L)
  vars <- unique(c(y, x))
  missing_vars <- setdiff(vars, names(data))
  if (length(missing_vars) > 0) stop("数据中缺少以下变量，请核对列名，缺少项为 ", paste(missing_vars, collapse = "、"), "。")

  df <- data[, vars, drop = FALSE]
  n_raw <- nrow(df)
  df <- df[stats::complete.cases(df), , drop = FALSE]
  n_used <- nrow(df)
  if (n_used < length(x) + 3L) stop("完整记录不足，请核对缺失值和变量个数。")

  df <- .regression_frame(df, y, x)
  if (!isTRUE(0 < alpha_in && alpha_in <= alpha_out && alpha_out < 1)) {
    stop("筛选阈值须满足 0 < 引入阈值 ≤ 剔除阈值 < 1。")
  }

  fml <- make_formula(y, bt(x))
  fit <- stats::lm(fml, data = df)
  .regression_check(fit, 2L)
  sm <- summary(fit)
  df_res <- stats::df.residual(fit)

  ## 1. Descriptive stats & correlations for numeric vars
  num_cols <- vars[vapply(df[, vars, drop = FALSE], is.numeric, logical(1))]
  desc_df <- if (length(num_cols) > 0) {
    do.call(rbind, lapply(num_cols, function(v) {
      val <- df[[v]]
      data.frame(
        Variable = v,
        N = length(val),
        Mean = round(mean(val), 4),
        SD = round(stats::sd(val), 4),
        Median = round(stats::median(val), 4),
        Min = round(min(val), 4),
        Max = round(max(val), 4),
        stringsAsFactors = FALSE
      )
    }))
  } else NULL

  cor_df <- if (length(num_cols) >= 2L) {
    cm <- round(stats::cor(df[, num_cols, drop = FALSE]), 4)
    cbind(Variable = rownames(cm), as.data.frame(cm), row.names = NULL, stringsAsFactors = FALSE)
  } else NULL

  ## 2. Full model coefficients + standardized beta* + partial correlation
  coef_tbl <- tidy_lm_coefs(fit)
  sd_y <- stats::sd(df[[y]])
  mm <- stats::model.matrix(fit)
  std_beta <- rep(NA_real_, nrow(coef_tbl))
  for (i in seq_len(nrow(coef_tbl))) {
    nm <- coef_tbl$Term[i]
    if (nm != "(Intercept)" && nm %in% colnames(mm)) {
      sd_x <- stats::sd(mm[, nm])
      if (is.finite(sd_x) && sd_x > 0 && is.finite(sd_y) && sd_y > 0) {
        std_beta[i] <- round(stats::coef(fit)[i] * sd_x / sd_y, 4)
      }
    }
  }
  partial_r <- ifelse(
    coef_tbl$Term == "(Intercept)",
    NA_real_,
    round(sm$coefficients[, 3] / sqrt(sm$coefficients[, 3]^2 + df_res), 4)
  )
  coef_tbl$Std_Beta <- std_beta
  coef_tbl$Partial_r <- partial_r

  ## 3. Crude vs Adjusted comparison (confounding detection)
  crude_rows <- list()
  for (xv in x) {
    fit_c <- stats::lm(make_formula(y, bt(xv)), data = df)
    sc <- tidy_lm_coefs(fit_c)
    sc <- sc[sc$Term != "(Intercept)", , drop = FALSE]
    for (r_i in seq_len(nrow(sc))) {
      tm <- sc$Term[r_i]
      adj_row <- coef_tbl[coef_tbl$Term == tm, , drop = FALSE]
      b_c <- sc$Estimate[r_i]
      b_a <- if (nrow(adj_row) == 1L) adj_row$Estimate else NA_real_
      pct <- if (!is.na(b_c) && abs(b_c) > 1e-12 && !is.na(b_a)) {
        round((b_a - b_c) / b_c * 100, 2)
      } else NA_real_
      crude_rows[[length(crude_rows) + 1L]] <- data.frame(
        Term = tm,
        Crude_b = b_c,
        Crude_P = sc$P_fmt[r_i],
        Adj_b = b_a,
        Adj_P = if (nrow(adj_row) == 1L) adj_row$P_fmt else NA_character_,
        Pct_Change = pct,
        Note = if (length(x) == 1L) "仅一个自变量" else if (is.na(pct)) "粗系数接近零，不比较百分比" else if (b_c * b_a < 0) "方向改变" else if (abs(pct) >= 10) "变化达到 10%" else "变化小于 10%",
        stringsAsFactors = FALSE
      )
    }
  }
  crude_vs_adj <- do.call(rbind, crude_rows)

  ## 4. Overall model stats & Type I vs drop1
  fstat <- sm$fstatistic
  overall_p <- if (!is.null(fstat)) {
    stats::pf(fstat[1], fstat[2], fstat[3], lower.tail = FALSE)
  } else NA_real_

  model_fit_df <- data.frame(
    N = n_used,
    Dropped_NA = n_raw - n_used,
    R2 = round(sm$r.squared, 4),
    Adj_R2 = round(sm$adj.r.squared, 4),
    Residual_SD = round(sm$sigma, 4),
    F_stat = round(unname(fstat[1]), 4),
    df1 = unname(fstat[2]),
    df2 = unname(fstat[3]),
    Overall_P = fmt_p(overall_p),
    AIC = round(stats::AIC(fit), 3),
    stringsAsFactors = FALSE
  )

  d1 <- stats::drop1(fit, test = "F")
  drop1_df <- data.frame(
    Term = rownames(d1),
    Df = d1$Df,
    Sum_Sq = round(d1$`Sum of Sq`, 4),
    RSS = round(d1$RSS, 4),
    AIC = round(d1$AIC, 3),
    F_value = round(d1$`F value`, 4),
    P_fmt = fmt_p(d1$`Pr(>F)`),
    stringsAsFactors = FALSE,
    row.names = NULL
  )

  ## 5. Backward selection (alpha_out and AIC)
  bw_res <- .backward_alpha(fit, df, alpha_out = alpha_out)
  step_aic_fit <- if (length(x) >= 2L) stats::step(fit, direction = "backward", trace = 0) else fit
  comp_models_df <- data.frame(
    Model = c("Full model", paste0("Backward(alpha=", alpha_out, ")"), "Stepwise(AIC)"),
    Formula = c(
      paste(deparse(stats::formula(fit)), collapse = " "),
      paste(deparse(stats::formula(bw_res$final_fit)), collapse = " "),
      paste(deparse(stats::formula(step_aic_fit)), collapse = " ")
    ),
    R2 = round(c(summary(fit)$r.squared, summary(bw_res$final_fit)$r.squared, summary(step_aic_fit)$r.squared), 4),
    Adj_R2 = round(c(summary(fit)$adj.r.squared, summary(bw_res$final_fit)$adj.r.squared, summary(step_aic_fit)$adj.r.squared), 4),
    AIC = round(c(stats::AIC(fit), stats::AIC(bw_res$final_fit), stats::AIC(step_aic_fit)), 3),
    stringsAsFactors = FALSE
  )

  ## 6. Prediction: Mean 95% CI vs Individual 95% PI
  new_pt <- .regression_point(df, x, new_pt)
  p_ci <- stats::predict(fit, newdata = new_pt, interval = "confidence", se.fit = TRUE)
  p_pi <- stats::predict(fit, newdata = new_pt, interval = "prediction", se.fit = TRUE)
  se_ci <- as.numeric(p_ci$se.fit[1])
  se_pi <- sqrt(sm$sigma^2 + se_ci^2)
  ci_w <- p_ci$fit[1, "upr"] - p_ci$fit[1, "lwr"]
  pi_w <- p_pi$fit[1, "upr"] - p_pi$fit[1, "lwr"]
  pred_df <- data.frame(
    Interval_Type = c("均值的 95% 置信区间 (CI)", "单次观测的 95% 预测区间 (PI)"),
    Fit = round(c(p_ci$fit[1, "fit"], p_pi$fit[1, "fit"]), 4),
    SE = round(c(se_ci, se_pi), 4),
    Lower = round(c(p_ci$fit[1, "lwr"], p_pi$fit[1, "lwr"]), 4),
    Upper = round(c(p_ci$fit[1, "upr"], p_pi$fit[1, "upr"]), 4),
    Width = round(c(ci_w, pi_w), 4),
    Width_Ratio_PI_CI = round(c(1, pi_w / ci_w), 2),
    stringsAsFactors = FALSE
  )

  ## 7. Plots
  plots <- list()
  pred_rows <- coef_tbl[coef_tbl$Term != "(Intercept)" & !is.na(coef_tbl$Std_Beta), , drop = FALSE]
  if (nrow(pred_rows) > 0) {
    plots$hw1_effects <- exam_plot(function() {
      graphics::par(mfrow = c(1, 2), mar = c(4.3, 6.2, 2.5, 1.5), las = 1,
                    tcl = -0.3, mgp = c(2.4, 0.65, 0), cex = 0.9, bg = .toolkit_palette$bg)
      ord <- order(abs(pred_rows$Std_Beta))
      pr_o <- pred_rows[ord, , drop = FALSE]
      cols_bar <- ifelse(pr_o$P_value < 0.05, .toolkit_palette$blue, "#8C9BA5")
      graphics::barplot(
        abs(pr_o$Std_Beta), names.arg = pr_o$Term, horiz = TRUE,
        col = cols_bar, border = NA, xlim = c(0, max(abs(pr_o$Std_Beta), 0.1) * 1.25),
        xlab = "|标准化偏回归系数 b*|", main = "(a) 标准化系数绝对值 (深蓝 P<0.05)"
      )

      cr_sub <- crude_vs_adj[crude_vs_adj$Term %in% pred_rows$Term, , drop = FALSE]
      mat <- rbind("粗回归 b" = cr_sub$Crude_b, "调整后 b" = cr_sub$Adj_b)
      graphics::barplot(
        mat, beside = TRUE, names.arg = cr_sub$Term,
        col = c(.toolkit_palette$amber, .toolkit_palette$blue), border = NA,
        ylab = "偏回归系数估计值", main = "(b) 单因素与联合模型系数对比"
      )
      graphics::abline(h = 0, lty = 3, col = "grey45")
      graphics::legend("topright", c("单因素粗回归", "多因素调整后"),
                       fill = c(.toolkit_palette$amber, .toolkit_palette$blue),
                       border = NA, bty = "n", cex = 0.82)
    }, width = 10.2, height = 4.2)
  }

  focal_num <- num_cols[num_cols != y][1]
  if (!is.na(focal_num)) {
    plots$hw1_ci_pi <- exam_plot(function() {
      graphics::par(mar = c(4.3, 4.4, 2.6, 1.2), las = 1,
                    tcl = -0.3, mgp = c(2.4, 0.65, 0), cex = 0.92, bg = .toolkit_palette$bg)
      xr <- seq(min(df[[focal_num]]), max(df[[focal_num]]), length.out = 100)
      nd_seq <- new_pt[rep(1, 100), , drop = FALSE]
      nd_seq[[focal_num]] <- xr
      pci <- stats::predict(fit, newdata = nd_seq, interval = "confidence")
      ppi <- stats::predict(fit, newdata = nd_seq, interval = "prediction")
      yl <- range(c(ppi[, "lwr"], ppi[, "upr"], df[[y]]))
      graphics::plot(df[[focal_num]], df[[y]], pch = 19, cex = 0.65,
                     col = grDevices::rgb(0.17, 0.36, 0.52, 0.32),
                     ylim = yl, xlab = paste0(focal_num, " (其余自变量固定于基准点)"),
                     ylab = y, main = sprintf("%s 与 %s 的拟合关系及区间估计", focal_num, y))
      graphics::polygon(c(xr, rev(xr)), c(ppi[, "lwr"], rev(ppi[, "upr"])),
                        col = grDevices::rgb(0.69, 0.23, 0.18, 0.14), border = NA)
      graphics::polygon(c(xr, rev(xr)), c(pci[, "lwr"], rev(pci[, "upr"])),
                        col = grDevices::rgb(0.17, 0.36, 0.52, 0.28), border = NA)
      graphics::lines(xr, pci[, "fit"], col = .toolkit_palette$blue, lwd = 2.4)
      graphics::lines(xr, ppi[, "lwr"], col = .toolkit_palette$red, lty = 2, lwd = 1.4)
      graphics::lines(xr, ppi[, "upr"], col = .toolkit_palette$red, lty = 2, lwd = 1.4)
      graphics::legend("topleft", c("样本散点", "调整后拟合线", "均值 95% CI", "单次观测 95% PI"),
                       col = c(grDevices::rgb(0.17, 0.36, 0.52, 0.5), .toolkit_palette$blue,
                               grDevices::rgb(0.17, 0.36, 0.52, 0.45), .toolkit_palette$red),
                       pch = c(19, NA, NA, NA), lty = c(NA, 1, 1, 2),
                       lwd = c(NA, 2.4, 7, 1.5), bty = "n", cex = 0.82)
    }, width = 7.4, height = 4.6)
  }

  ## 8. 先解释全模型，再比较不同变量筛选规则，预测沿用全模型。
  num_x <- x[vapply(df[, x, drop = FALSE], is.numeric, logical(1))]
  sel <- if (length(x) >= 2L) run_variable_selection(df, y, x, alpha_in = alpha_in, alpha_out = alpha_out) else NULL
  pcm <- if (length(num_x) >= 2L) tryCatch(partial_cor_matrix(df, c(y, num_x)), error = function(e) NULL) else NULL
  formula_text <- paste(deparse(fml), collapse = " ")
  overall <- sprintf("%s建立线性回归模型（%s），模型整体方差分析 F(%d, %d) = %.3f，%s，%s。决定系数 R² = %.4f（共解释因变量总变异的 %.2f%%），调整自变量个数后的决定系数为 %.4f，残差标准误为 %.4f。",
                     .regression_sample(n_used, n_raw), formula_text, model_fit_df$df1, model_fit_df$df2, model_fit_df$F_stat,
                     p_phrase(overall_p), if (overall_p < .05) "模型整体有统计学意义，至少有一个自变量的回归系数不为 0" else "模型整体无统计学意义",
                     sm$r.squared, 100 * sm$r.squared, sm$adj.r.squared, sm$sigma)
  slope_intro <- if (length(x) > 1L) "以下分别解释各回归系数。每次比较都固定其余自变量。\n" else ""
  slopes <- .regression_slopes(df, fit, x, y, coef_tbl, d1)
  numeric_rows <- which(attr(mm, "assign") %in% which(x %in% num_x))
  ranking <- if (length(numeric_rows) > 1L) {
    ord <- numeric_rows[order(-abs(coef_tbl$Std_Beta[numeric_rows]))]
    paste0("按标准化偏回归系数 b* 的绝对值从大到小排序，各数值自变量的相对作用依次为 ",
           paste(coef_tbl$Term[ord], collapse = "、"),
           "（反映各自变量每变化 1 个样本标准差时，因变量均值的相对变化幅度）。")
  }
  selection <- if (!is.null(sel)) {
    removed <- if (is.null(bw_res$steps_df)) "未剔除任何自变量" else paste0("依次剔除 ", paste(bw_res$steps_df$Removed, collapse = "、"))
    paste0("向后剔除法（至少保留 1 个自变量）", removed, "，保留模型为 ", comp_models_df$Formula[2], "。",
           .regression_selection(sel, alpha_in, alpha_out))
  }
  point_label <- paste(names(new_pt), vapply(new_pt, function(v) if (is.numeric(v)) sprintf("%.5g", v) else as.character(v), character(1)),
                       sep = " = ", collapse = "，")
  prediction <- sprintf("利用全模型预测，当 %s 时，%s 的点预测值为 %.4f。该条件下总体均值的 95%% 置信区间（CI）为 [%.4f, %.4f]，单次新观测值的 95%% 预测区间（PI）为 [%.4f, %.4f]。由于个体预测还需计入个体随机误差，预测区间的宽度是置信区间的 %.2f 倍。%s",
                        point_label, y, pred_df$Fit[1], pred_df$Lower[1], pred_df$Upper[1], pred_df$Lower[2], pred_df$Upper[2],
                        pred_df$Width_Ratio_PI_CI[2], .regression_domain(df, x, new_pt, fit, se_ci))
  report_text <- paste(c(overall, paste0(slope_intro, slopes), ranking,
                         if (length(x) > 1L) .regression_adjustment(crude_vs_adj),
                         if (length(num_x) < length(x) && !is.null(pcm)) "结果表另附的偏相关系数矩阵仅控制其余数值自变量，模型回归系数表同时调整了分类因素。",
                         if (length(num_x) >= 2L && is.null(pcm)) "数值自变量相关矩阵接近奇异，未单独计算偏相关矩阵。",
                         selection, prediction), collapse = "\n\n")

  new_exam_res(
    module = "hw1",
    title = sprintf("线性回归分析 (%s)", formula_text),
    call_code = .build_hw1_code(data_name, y, x, alpha_out, new_pt, alpha_in = alpha_in),
    tables = list(
      model_fit = model_fit_df,
      coefficients = coef_tbl,
      crude_vs_adjusted = crude_vs_adj,
      drop1_partial_F = drop1_df,
      backward_steps = bw_res$steps_df,
      model_comparison = comp_models_df,
      selection_summary = if (!is.null(sel)) sel$summary,
      selection_steps_p = if (!is.null(sel)) sel$steps,
      best_subsets = if (!is.null(sel)) sel$best_subsets,
      prediction_CI_vs_PI = pred_df,
      descriptive_stats = desc_df,
      correlation_matrix = cor_df,
      partial_cor_matrix = if (!is.null(pcm)) pcm$r,
      partial_cor_p = if (!is.null(pcm)) pcm$p
    ),
    plots = plots,
    report_text = report_text,
    meta = list(y = y, x = x, new_pt = new_pt),
    models = list(full = fit, backward = bw_res$final_fit, step_aic = step_aic_fit)
  )
}
