# 纸笔短答。只从同一次分析的结果表和模型取值，避免再次拟合。
# 每个向量元素对应一项可单独誊写的答案，较长的组对明细按完整比较拆分。

.brief_p <- function(p) {
  value <- if (is.numeric(p)) fmt_p(p) else as.character(p)
  value <- gsub(" ", "", value, fixed = TRUE)
  ifelse(is.na(value) | value == "NA", "无法检验",
         ifelse(startsWith(value, "<"), paste0("P", value), paste0("P=", value)))
}

.brief_f <- function(f, df1, df2, p) {
  sprintf("F(%g,%g)=%.3f，%s", df1, df2, f, .brief_p(p))
}

.brief_ci <- function(lo, hi) sprintf("95%%CI [%.4g, %.4g]", lo, hi)

# 保持每一组的比较完整，按行分开，便于从多组比较中选取题目指定的组对。
.brief_items <- function(title, lines, per_part = 3L) {
  if (!length(lines)) return(NULL)
  parts <- split(lines, ceiling(seq_along(lines) / per_part))
  text <- vapply(parts, function(x) paste0(paste(x, collapse = "，"), "。"), character(1))
  names(text) <- if (length(text) == 1L) title else paste(title, seq_along(text))
  text
}

.brief_linear <- function(res) {
  tb <- res$tables
  fit <- res$models$full
  y <- res$meta$y
  overall <- tb$model_fit
  slopes <- tb$coefficients[-1, ]
  model <- sprintf("样本量为%d。以%s为因变量，回归模型的整体检验为%s，%s。R²=%.4f，调整R²=%.4f。",
    overall$N, y, .brief_f(overall$F_stat, overall$df1, overall$df2, overall$Overall_P),
    if (.p_val(overall$Overall_P) < .05) "至少一个自变量的系数不为零" else "整体回归未达显著",
    overall$R2, overall$Adj_R2)
  eq <- paste(sprintf("%+.4g×%s", slopes$Estimate, slopes$Term), collapse = " ")
  equation <- sprintf("%s的拟合均值=%.4g %s。", y, tb$coefficients$Estimate[1], eq)
  labels <- slopes$Term
  factor_notes <- character()
  if (length(fit$xlevels)) {
    matrix <- stats::model.matrix(fit)
    assignment <- attr(matrix, "assign")[-1]
    for (name in names(fit$xlevels)) {
      term <- match(name, res$meta$x)
      cols <- which(assignment == term)
      coding <- matrix[, cols + 1L, drop = FALSE]
      base <- which(rowSums(abs(coding)) == 0)
      if (!length(base) || !all(coding %in% 0:1)) next
      reference <- as.character(fit$model[[name]][base[1]])
      group <- vapply(seq_along(cols), function(j) as.character(fit$model[[name]][which(coding[, j] == 1)[1]]), "")
      labels[cols] <- paste0(name, "（", group, "−", reference, "）")
      f <- tb$drop1_partial_F[term + 1L, ]
      factor_notes <- c(factor_notes, sprintf("%s以%s为参照，整体偏%s", name, reference,
        .brief_f(f$F_value, f$Df, overall$df2, f$P_fmt)))
    }
  }
  lines <- sprintf("%s的系数为%+.4g（%s，%s）", labels, slopes$Estimate,
                   .brief_ci(slopes$CI_low, slopes$CI_high), .brief_p(slopes$P_fmt))
  coefficients <- .brief_items("系数", lines, 2L)
  if (length(res$meta$x) > 1L) coefficients[] <- paste0("控制其余自变量后，", coefficients)
  selection <- tb$selection_summary
  selected <- selection[selection$Method == "逐步法 (P 值)", ]
  stepwise <- if (NROW(selected)) sprintf("逐步法（%s）%s。", selected$Criterion, .selection_result(selected$Selected))
  pt <- res$meta$new_pt
  values <- vapply(pt, function(x) if (is.numeric(x)) sprintf("%.5g", x) else as.character(x), "")
  pred <- tb$prediction_CI_vs_PI
  prediction <- sprintf("当%s时，全模型对%s的预测值为%.4g。总体均值的95%%置信区间为[%.4g, %.4g]，单次新观测的95%%预测区间为[%.4g, %.4g]。%s",
    paste(names(values), values, sep = "=", collapse = "，"), y, pred$Fit[1],
    pred$Lower[1], pred$Upper[1], pred$Lower[2], pred$Upper[2],
    if (grepl("外推", res$report_text)) "此预测涉及外推。" else "")
  c(整体拟合 = model, 方程 = equation, .brief_items("分类因素", factor_notes), coefficients,
    筛选 = stepwise, 预测 = prediction)
}

.brief_diagnostics <- function(res) {
  tb <- res$tables
  tests <- tb$assumption_tests
  test <- function(pattern, label, issue, quiet) {
    row <- tests[grep(pattern, tests$Test), ]
    if (!nrow(row) || !is.finite(row$P_value[1])) return(paste0(label, "未作检验。"))
    sprintf("%s %s，%s，%s。", label, row$Statistic[1], .brief_p(row$P_value[1]),
            if (row$P_value[1] < .05) issue else quiet)
  }
  shape <- paste0(test("RESET", "RESET", "均值模型可能设定不当", "未见明显设定偏差"),
                  test("Shapiro", "Shapiro-Wilk", "残差偏离正态", "未见明显非正态"))
  variance <- tests[grep("NCV|Breusch", tests$Test), ]
  variance <- variance[is.finite(variance$P_value), ]
  variance_note <- if (nrow(variance)) {
    significant <- variance$P_value < .05
    finding <- if (all(significant)) "有异方差证据" else if (any(significant)) "异方差检验结论不一致" else "未见明显异方差"
    labels <- ifelse(grepl("NCV", variance$Test), "NCV", "BP")
    paste0(paste(labels, .brief_p(variance$P_value), collapse = "，"), "，", finding, "。")
  } else "未能检验方差齐性。"
  serial <- test("Durbin", "按当前行序，DW检验", "提示相邻残差相关", "未见明显一阶自相关")
  rows <- tb$all_obs_diagnostics
  top <- tb$top_influential[1, ]
  flag <- sprintf("共%d个观测点。外学生化残差绝对值超过2的有%d个，高杠杆点有%d个，Cook距离超过筛查线的有%d个。",
    nrow(rows), sum(rows$Flag_Rstudent), sum(rows$Flag_Leverage), sum(rows$Flag_Cook))
  if (is.finite(top$Cooks_D)) flag <- paste0(flag, sprintf("第%s行的Cook距离最大，为%.4g。", top$Row_Idx, top$Cooks_D))
  detail <- tb$删点系数与区间
  changes <- if (NROW(detail) > 0L) {
    reversal <- unique(detail$变量[detail$方向改变])
    flips <- unique(detail$变量[(detail$原P < .05) != (detail$删后P < .05)])
    paste0("删点复算后，", if (length(reversal)) paste0(paste(reversal, collapse = "、"), "的系数反号") else "各斜率方向不变",
           "，", if (length(flips)) paste0(paste(flips, collapse = "、"), "的P值跨过0.05") else "显著性判断不变", "。")
  }
  vif <- tb$collinearity_vif
  collinear <- if (NROW(vif)) {
    j <- which.max(vif$Adj_GVIF_Sq)
    mx <- vif$Adj_GVIF_Sq[j]
    sprintf("%s的等效VIF最大（%.3f），%s。", vif$Variable[j], mx,
      if (mx >= 10) "存在严重共线性" else if (mx >= 5) "有共线性提示" else "未见明显共线性")
  } else if (length(res$meta$x) == 1L) "仅一个自变量，无需检验多重共线性。"
  ridge <- tb$ridge_comparison
  if (NROW(ridge)) collinear <- paste0(collinear, sprintf("岭回归的GCV在λ=%g处最小%s。", ridge$Best_Lambda_GCV[1],
    if (grepl("网格上界", res$report_text)) "，已到搜索上界" else ""))
  hc <- tb$robust_HC3_vs_OLS
  robust <- if ("HC_P" %in% names(hc)) {
    slopes <- hc[hc$Term != "(Intercept)", ]
    j <- which.max(abs(log(slopes$SE_Ratio_HC_OLS)))
    sprintf("稳健校正后，%s的标准误由%.4g变为%.4g，%s，%s。", slopes$Term[j], slopes$OLS_SE[j],
      slopes$HC_SE[j], .brief_ci(slopes$HC_CI_low[j], slopes$HC_CI_high[j]), .brief_p(slopes$HC_P[j]))
  } else "高杠杆或数值问题使稳健标准误无法估计。"
  c(模型假设 = shape, 方差与自相关 = paste0(variance_note, serial), 影响点 = flag, 敏感性 = changes, 共线性 = collinear, 稳健估计 = robust)
}

.brief_group <- function(res) {
  tab <- res$tables
  groups <- tab$group_summary
  eq <- tab$ttest_glm_equivalence
  f <- tab$anova_table
  treatment <- nrow(f) - 1L
  means <- paste(sprintf("%s %.3f", groups$Group, groups$Mean), collapse = "，")
  description <- sprintf("样本量为%d。各组原始均值为%s，参考组为%s。", sum(groups$N), means, groups$Group[1])
  if (NROW(eq)) {
    unequal <- isTRUE(eq$P_value[1] < .05)
    j <- if (unequal) 3L else 2L
    return(c(描述 = description,
      方法 = sprintf("方差齐性检验%s，%s，采用%s。", eq$Stat[1], .brief_p(eq$P_value[1]),
                  if (unequal) "Welch t检验" else "等方差成组t检验"),
      组间差 = sprintf("%s为%+.4g，95%%CI [%s]，%s，%s。", eq$Note[j], eq$Diff_or_Effect[j],
                      sub(" ~ ", ", ", eq$CI_95[j], fixed = TRUE), eq$Stat[j], .brief_p(eq$P_value[j])),
      结论 = if (eq$P_value[j] < .05) "两组均值差异显著。" else "两组均值差异不显著。"))
  }
  block <- tab$block_vs_noblock
  test <- sprintf("%s%s的组间检验%s，%s。", if (NROW(block)) "控制区组后，" else "", f$Term[treatment],
    .brief_f(f$F_value[treatment], f$Df[treatment], f$Df[treatment+1], f$P_fmt[treatment]),
    if (.p_val(f$P_fmt[treatment]) < .05) "组间均值差异显著" else "未见明确组间差异")
  if (NROW(block)) {
    coefficients <- utils::tail(tab$dummy_coefficients, nrow(groups)-1L)
    contrasts <- sprintf("%s相对%s的调整差为%+.4g（%s，%s）", groups$Group[-1], groups$Group[1],
      coefficients$Estimate, .brief_ci(coefficients$CI_low, coefficients$CI_high), .brief_p(coefficients$P_fmt))
    return(c(描述 = description, 组间检验 = test,
      区组 = sprintf("模型先纳入区组，%s。加入区组后残差标准误由%.4g变为%.4g。",
        .brief_f(f$F_value[1], f$Df[1], f$Df[3], f$P_fmt[1]), block$Residual_SD[1], block$Residual_SD[2]),
      .brief_items("参照组比较", contrasts, 2L)))
  }
  pairs <- tab$tukey_hsd
  sig <- if (NROW(pairs)) which(.p_val(pairs$P_fmt) < .05)
  comparison <- if (length(sig)) {
    paste0("Tukey校正后，以下组间均值差异显著。", paste(sprintf("%s（差%+.3f，%s）", pairs$Contrast[sig], pairs$diff[sig],
      .brief_p(pairs$P_fmt[sig])), collapse = "，"), "。")
  } else if (NROW(pairs)) "Tukey校正后，各组两两比较的差异均不显著。"
  c(描述 = description, 单因素方差分析 = test, 两两比较 = comparison)
}

.brief_factorial <- function(res) {
  tab <- res$tables
  f <- tab$typeI_vs_typeIII
  design <- sprintf("采用%s×%s析因方差分析，%s，以III型平方和检验。", f$Term[1], f$Term[2],
    if (length(unique(tab$cell_means$n)) == 1L) "各水平组合的样本量相等" else "各水平组合的样本量不等")
  significant <- .p_val(f$Type_III_P[3]) < .05
  interaction <- sprintf("交互作用%s，%s。", .brief_f(f$Type_III_F[3], f$Df[3], f$Df[4], f$Type_III_P[3]),
    if (significant) "一个因素的效应随另一因素水平变化" else "未发现明确交互作用")
  if (significant) {
    s <- tab$simple_effects
    lines <- sprintf("%s时均值为%s，F=%.3f，Holm校正后%s", s$Direction, s$水平均值, s$合并误差F, .brief_p(s$Holm_P))
    return(c(设计 = design, 交互作用 = interaction, .brief_items("简单效应", lines, 2L)))
  }
  main <- sprintf("%s主效应%s，%s。", f$Term[1:2],
    .brief_f(f$Type_III_F[1:2], f$Df[1:2], f$Df[4], f$Type_III_P[1:2]),
    ifelse(.p_val(f$Type_III_P[1:2]) < .05, "边际均值有差异", "未见明确边际均值差异"))
  c(设计 = design, 交互作用 = interaction, 主效应 = paste(main, collapse = ""))
}

.brief_cut <- function(res) {
  tab <- res$tables
  slope <- tab$continuous_coefficients[2, ]
  response <- all.vars(stats::formula(res$models$continuous))[1]
  comparison <- tab$cut_vs_continuous
  f <- tab$cut_oneway_anova
  idx <- seq(1L, nrow(f), by = 2L)
  groups <- sprintf("%s的组间%s，AIC=%.2f", f$Scheme[idx], .brief_f(f$F_value[idx], f$Df[idx], f$Df[idx+1L],
    f$P_value[idx]), comparison$AIC[-1])
  order_aic <- order(comparison$AIC)
  gap <- diff(comparison$AIC[order_aic[1:2]])
  choice <- if (order_aic[1] == 1) "连续形式" else comparison$Criterion[order_aic[1]]
  c(连续模型 = sprintf("%s每增加1个单位，%s的平均变化量为%+.4g（%s，t=%.3f，%s），AIC=%.2f。",
    slope$Term, response, slope$Estimate, .brief_ci(slope$CI_low, slope$CI_high), slope$t_value,
    .brief_p(slope$P_value), comparison$AIC[1]),
    .brief_items("切组比较", groups, 2L),
    选择 = sprintf("%s的AIC最低，比次优模型低%.2f，%s。", choice, gap, if (gap < 2) "拟合差异较小" else
      if (order_aic[1] == 1L) "优先保留连续信息" else "提示可能存在非线性关系"))
}

.brief_ancova <- function(res) {
  tab <- res$tables
  pa <- tab$parallelism_test[2, ]
  columns <- all.vars(stats::formula(res$models$interaction))
  g <- columns[2]
  x <- columns[3]
  test <- sprintf("%s与%s交互%s，%s。", g, x, .brief_f(pa$F_value, pa$Df, pa$Res_Df, res$meta$par_p),
    if (res$meta$nonparallel) "组间差随协变量取值而变" else "可采用共同斜率模型")
  slopes <- tab$group_slopes
  if (res$meta$nonparallel) {
    rows <- slopes[-nrow(slopes), ]
    slope_text <- paste0("各组", x, "的斜率为", paste(sprintf("%s %+.4g", rows$Group, rows$Group_Slope), collapse = "，"), "。")
    effects <- tab$协变量分层组间差
    if (!NROW(effects)) return(c(交互作用 = test, 组内斜率 = slope_text,
                              比较范围 = "各组协变量的取值范围没有共同交集，在同一取值下比较需要外推。"))
    lines <- sprintf("%s=%.4g时%s为%+.4g（%s，Holm校正后%s）", x, effects$协变量值, effects$Contrast,
      effects$Adj_Diff, .brief_ci(effects$CI_low, effects$CI_high), .brief_p(effects$Holm_P))
    return(c(交互作用 = test, 组内斜率 = slope_text, .brief_items("条件组间差", lines, 2L)))
  }

  adjusted <- tab$adjusted_means
  k <- nrow(adjusted)
  endpoint <- res$module == "hw4_ancova"
  if (endpoint) {
    group_row <- tab$type1_vs_drop1_comparison[3, ]
    at <- adjusted$Grand_Mean_Base[1]
    pairs <- tab$adjusted_pairwise_diff
    p <- .brief_p(pairs$Holm_P)
    correction <- if (k > 2) "Holm校正后" else ""
    interval <- paste0(.brief_ci(pairs$CI_low, pairs$CI_high), "，")
  } else {
    group_row <- tab$type3_anova[1, ]
    at <- adjusted$Covar_At[1]
    pairs <- tab$adjusted_tukey_pairwise
    p <- .brief_p(pairs$Tukey_HSD_P)
    correction <- if (k > 2) "Tukey校正后" else ""
    interval <- ""
  }
  means <- paste(sprintf("%s %.4g", adjusted$Group, adjusted$Adj_Mean), collapse = "，")
  condition <- sprintf("%s固定于%.4g时，调整均值为%s。", x, at, means)
  if (any(at < slopes$协变量最小值 | at > slopes$协变量最大值)) {
    condition <- paste0(condition, "部分组的调整均值涉及外推。")
  }
  group_test <- sprintf("共同斜率为%+.4g，调整后组间%s，%s。", slopes$Group_Slope[k+1L],
    .brief_f(group_row$F_value, k-1L, pa$Res_Df + pa$Df, group_row$P_fmt),
    if (.p_val(group_row$P_fmt) < .05) "调整均值的组间差异显著" else "组间差异未达显著")
  lines <- sprintf("%s为%+.4g（%s%s%s）", pairs$Contrast, pairs$Adj_Diff, interval, correction, p)
  sensitivity <- if (NROW(tab$ancova_model_fit) == 3L) {
    sprintf("协变量按连续形式和分组形式入模时，AIC分别为%.2f和%.2f。", tab$ancova_model_fit$AIC[2], tab$ancova_model_fit$AIC[3])
  }
  c(平行性 = test, 协方差分析 = group_test, 调整均值 = condition, .brief_items("调整差", lines, 2L),
    协变量切组 = sensitivity)
}

.brief_rm <- function(res) {
  tab <- res$tables
  sph <- tab$sphericity_test
  test <- tab$rm_anova_table
  gg <- isTRUE(res$meta$use_gg)
  within <- test[startsWith(test$Stratum, "受试者内"), ]
  between <- test[startsWith(test$Stratum, "受试者间"), ]
  multi <- nrow(between) > 0L
  correction <- if (sph$Time_Levels == 2L) "两个时点无需球形检验。" else
    sprintf("Mauchly检验W=%.3f，%s，%s。", sph$Mauchly_W, .brief_p(sph$Mauchly_P),
      if (gg) sprintf("组内效应按GG校正（ε=%.3f）", sph$GG_epsilon) else "采用未校正结果")
  design <- sprintf("对%s在%d个时点的测量值作重复测量方差分析。%s", res$meta$included, sph$Time_Levels, correction)
  p <- if (gg) within$P_GG else within$P_uncorr
  eps <- if (gg) res$meta$epsilon_gg else 1
  within_f <- function(i) .brief_f(within$F_value[i], round(within$Df[i]*eps, 2),
                                     round(within$Df[nrow(within)]*eps, 2), p[i])
  main <- paste0("时间主效应", within_f(1), "。")
  if (multi) {
    main <- paste0(main, "组别主效应", .brief_f(between$F_value[1], between$Df[1], between$Df[2], between$P_uncorr[1]), "。")
    interaction <- sprintf("组别与时间交互%s，%s。", within_f(2),
      if (.p_val(p[2]) < .05) "各组随时间的变化趋势不同" else "各组随时间的变化趋势无显著差异")
    if (.p_val(p[2]) >= .05) {
      interpretation <- paste0(if (.p_val(p[1]) < .05) "各时点总体均值差异显著。" else "未见明确时间效应。",
                               if (.p_val(between$P_uncorr[1]) < .05) "跨时点平均水平有组间差异。" else "跨时点平均水平未见明确组间差异。")
      return(c(方法 = design, 交互作用 = interaction, 主效应 = main, 结论 = interpretation))
    }
  } else {
    interaction <- NULL
    main <- paste0(main, if (.p_val(p[1]) < .05) "各时点均值差异显著。" else "未见明确的时间效应。")
  }
  # 每组前 k−1 行依次用其余各时点减去首时点，选取末次与首次的差。
  pair <- tab$simple_effects_time_by_group
  ix <- seq(sph$Time_Levels - 1L, nrow(pair), by = choose(sph$Time_Levels, 2L))
  labels <- if (multi) paste0(pair$Group[ix], " ") else ""
  changes <- sprintf("%s%+.4g（%s）", labels, pair$Mean_Diff[ix], .brief_p(pair$Paired_P_Bonf[ix]))
  change <- paste0("末次与首次相比，平均变化量为", paste(changes, collapse = "，"), "，配对检验采用Bonferroni校正。")
  last <- if (multi) {
    row <- utils::tail(tab$simple_effects_group_by_time, 1L)
    estimate <- if (!is.na(row$Mean_Diff)) sprintf("%s为%+.4g", row$Comparison, row$Mean_Diff) else
      sprintf("组间F=%.3f", row$CrossSectional_t)
    sprintf("末次测量%s，按时点数校正后%s。", estimate, .brief_p(row$Bonferroni_P))
  }
  c(设计 = design, 交互作用 = interaction, 主效应 = main, 首末比较 = change, 末次组间差 = last)
}

#' 根据回归课程各模块的 exam_res 生成带短标题的手写答案，其他模块返回空向量。
regression_brief <- function(res) {
  answer <- switch(res$module,
    hw1 = .brief_linear(res),
    hw2 = .brief_diagnostics(res),
    hw3_group = .brief_group(res),
    hw3_factorial = .brief_factorial(res),
    hw3_cut = .brief_cut(res),
    hw3_glm_ancova = , hw4_ancova = .brief_ancova(res),
    hw4_rm_anova = .brief_rm(res),
    character())
  answer[!is.na(answer) & nzchar(answer)]
}
