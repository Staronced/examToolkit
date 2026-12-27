# 纸笔短答。只从同一次分析的结果表和模型取值，避免再次拟合。
# 每个向量元素对应一项可单独誊写的答案，较长的组对明细按完整比较拆分。

.brief_p <- function(p) {
  ifelse(is.na(p) | p == "NA", "无法检验", p_phrase(p))
}

.brief_f <- function(f, df1, df2, p) {
  sprintf("F(%g, %g) = %.3f，%s", df1, df2, f, .brief_p(p))
}

.brief_ci <- function(lo, hi) sprintf("95%% 置信区间 [%.4g, %.4g]", lo, hi)

# 保持每一组的比较完整，按行分开，便于从多组比较中选取题目指定的组对。
.brief_items <- function(title, lines, per_part = 3L) {
  if (!length(lines)) return(NULL)
  parts <- split(lines, ceiling(seq_along(lines) / per_part))
  text <- vapply(parts, function(x) paste0(paste(x, collapse = "。"), "。"), character(1))
  names(text) <- if (length(text) == 1L) title else paste(title, seq_along(text))
  text
}

.brief_linear <- function(res) {
  tb <- res$tables
  fit <- res$models$full
  y <- res$meta$y
  overall <- tb$model_fit
  slopes <- tb$coefficients[-1, , drop = FALSE]
  model <- sprintf("样本量为 %d。以 %s 为因变量，整体检验 %s，%s。决定系数 R² = %.4f，调整 R² = %.4f。",
    overall$N, y, .brief_f(overall$F_stat, overall$df1, overall$df2, overall$Overall_P),
    if (.p_val(overall$Overall_P) < .05) "至少有一个自变量的回归系数不为 0" else "整体回归不显著",
    overall$R2, overall$Adj_R2)
  terms <- .regression_terms(fit)
  eq <- paste(sprintf("%+.4g×%s", slopes$Estimate, terms$labels), collapse = " ")
  equation <- sprintf("%s 的拟合均值 = %.4g %s。", y, tb$coefficients$Estimate[1], eq)
  if (length(terms$references)) equation <- paste0(equation, "括号内条件成立时 I 取 1，否则取 0。")
  factor_notes <- character()
  for (name in names(terms$references)) {
    term <- match(name, res$meta$x)
    f <- tb$drop1_partial_F[term + 1L, ]
    factor_notes <- c(factor_notes, sprintf("%s 以 %s 为参考组，偏 %s，%s", name, terms$references[name],
      .brief_f(f$F_value, f$Df, overall$df2, f$P_fmt),
      if (.p_val(f$P_fmt) < .05) "各组均值存在统计学差异" else "各组均值差异无统计学意义"))
  }
  lines <- vapply(seq_len(nrow(slopes)), function(i) {
    est <- slopes$Estimate[i]
    change <- if (est == 0) "不变" else sprintf("%s %.4g 个单位", if (est > 0) "增加" else "减少", abs(est))
    conclusion <- if (.p_val(slopes$P_fmt[i]) < .05) "" else "，该系数不显著"
    sprintf("%s，%s 的均值预计%s（%s，%s）%s", terms$leads[i], y, change,
            .brief_ci(slopes$CI_low[i], slopes$CI_high[i]), .brief_p(slopes$P_fmt[i]), conclusion)
  }, character(1))
  coefficients <- .brief_items("系数", lines, 2L)
  if (length(res$meta$x) > 1L) coefficients[] <- paste0("控制其余自变量后，", coefficients)
  selection <- tb$selection_summary
  selected <- selection[selection$Method == "逐步法 (P 值)", ]
  stepwise <- if (NROW(selected)) sprintf("按 P 值逐步回归（%s）%s。", selected$Criterion, .selection_result(selected$Selected))
  pt <- res$meta$new_pt
  values <- vapply(pt, function(x) if (is.numeric(x)) sprintf("%.5g", x) else as.character(x), "")
  pred <- tb$prediction_CI_vs_PI
  prediction <- sprintf("当 %s 时，全模型预测 %s 为 %.4g。均值的 95%% 置信区间为 [%.4g, %.4g]，单个新观测的 95%% 预测区间为 [%.4g, %.4g]。%s",
    paste(names(values), values, sep = " = ", collapse = "，"), y, pred$Fit[1],
    pred$Lower[1], pred$Upper[1], pred$Lower[2], pred$Upper[2],
    if (grepl("属于外推", res$report_text)) "预测点超出样本范围，属于外推。" else
      if (grepl("涉及外推", res$report_text)) "各变量的联合取值可能涉及外推。" else "")
  c(整体拟合 = model, 方程 = equation, .brief_items("分类因素", factor_notes), coefficients,
    筛选 = stepwise, 预测 = prediction)
}

.brief_diagnostics <- function(res) {
  tb <- res$tables
  tests <- tb$assumption_tests
  test <- function(pattern, label, eng, issue, quiet) {
    row <- tests[grep(pattern, tests$Test), ]
    if (!nrow(row) || !is.finite(row$P_value[1])) return(paste0(label, "（", eng, "）未作检验。"))
    stat_txt <- sub(" \\(([^)]+)\\)", "，\\1", row$Statistic[1])
    sprintf("%s（%s，%s，%s）%s。", label, eng, stat_txt, .brief_p(row$P_value[1]),
            if (row$P_value[1] < .05) issue else quiet)
  }
  shape <- paste0(test("RESET", "模型设定检验", "Ramsey RESET", "提示可能存在非线性或遗漏项", "未见明显设定偏差"),
                  test("Shapiro", "残差正态性检验", "Shapiro-Wilk", "提示残差偏离正态分布", "未见残差明显偏离正态"))
  variance <- tests[grep("NCV|Breusch", tests$Test), ]
  variance <- variance[is.finite(variance$P_value), ]
  variance_note <- if (nrow(variance)) {
    significant <- variance$P_value < .05
    finding <- if (all(significant)) "提示存在异方差" else if (any(significant)) "两项异方差检验结论不一致，需结合残差图判断" else "未见明显异方差"
    labels <- ifelse(grepl("NCV", variance$Test), "方差非恒定检验（NCV）", "Breusch-Pagan（BP）检验")
    paste0(paste(labels, .brief_p(variance$P_value), collapse = "，"), "，", finding, "。")
  } else "残差方差齐性检验未能计算。"
  serial <- test("Durbin", "按当前行序，一阶自相关检验", "Durbin-Watson", "提示相邻残差可能存在自相关", "未见明显一阶自相关")
  rows <- tb$all_obs_diagnostics
  top <- tb$top_influential[1, ]
  flag <- sprintf("共诊断 %d 个观测点，外学生化残差绝对值超过 2 的离群点有 %d 个，高杠杆点有 %d 个，Cook 距离超过筛查线的强影响点有 %d 个。",
    nrow(rows), sum(rows$Flag_Rstudent), sum(rows$Flag_Leverage), sum(rows$Flag_Cook))
  if (is.finite(top$Cooks_D)) flag <- paste0(flag, sprintf("其中第 %s 行的 Cook 距离最大，为 %.4g。", top$Row_Idx, top$Cooks_D))
  detail <- tb$删点系数与区间
  changes <- if (NROW(detail) > 0L) {
    reversal <- unique(detail$变量[detail$方向改变])
    flips <- unique(detail$变量[(detail$原P < .05) != (detail$删后P < .05)])
    paste0("剔除强影响点复算后，",
           if (length(reversal)) paste0(paste(reversal, collapse = "、"), " 的回归系数正负号反转") else "各斜率方向未变",
           "，",
           if (length(flips)) paste0(paste(flips, collapse = "、"), " 的 P 值跨过 0.05") else "各变量显著性判断未变",
           "。")
  }
  vif <- tb$collinearity_vif
  collinear <- if (NROW(vif)) {
    j <- which.max(vif$Adj_GVIF_Sq)
    mx <- vif$Adj_GVIF_Sq[j]
    sprintf("方差膨胀因子（VIF）最大的是 %s（%.3f），%s。", vif$Variable[j], mx,
      if (mx >= 10) "达到 10 的警戒线，存在严重多重共线性" else if (mx >= 5) "提示中度多重共线性" else "低于 5，未见明显多重共线性")
  } else if (length(res$meta$x) == 1L) "仅含 1 个自变量，无需检验多重共线性。"
  ridge <- tb$ridge_comparison
  if (NROW(ridge)) {
    collinear <- paste0(collinear, sprintf("岭回归按广义交叉验证准则（GCV）求得最优惩罚参数 λ = %g%s。",
      ridge$Best_Lambda_GCV[1],
      if (grepl("网格上界", res$report_text)) "，已达当前搜索网格上界，需扩大范围复算" else ""))
  }
  hc <- tb$robust_HC3_vs_OLS
  robust <- if ("HC_P" %in% names(hc)) {
    slopes <- hc[hc$Term != "(Intercept)", ]
    j <- which.max(abs(log(slopes$SE_Ratio_HC_OLS)))
    sprintf("异方差稳健标准误修正后，系数估计不变，标准误变化最大的是 %s，由 %.4g 变为 %.4g，%s，%s。", slopes$Term[j], slopes$OLS_SE[j],
      slopes$HC_SE[j], .brief_ci(slopes$HC_CI_low[j], slopes$HC_CI_high[j]), .brief_p(slopes$HC_P[j]))
  } else "受高杠杆点或数值条件限制，异方差稳健标准误无法可靠估计。"
  c(模型假设 = shape, 方差与自相关 = paste0(variance_note, serial), 影响点 = flag, 敏感性 = changes, 共线性 = collinear, 稳健估计 = robust)
}

.brief_group <- function(res) {
  tab <- res$tables
  groups <- tab$group_summary
  eq <- tab$ttest_glm_equivalence
  f <- tab$anova_table
  treatment <- nrow(f) - 1L
  means <- paste(sprintf("%s %.3f", .grp_label(groups$Group), groups$Mean), collapse = "、")
  description <- sprintf("有效样本量为 %d，各组原始均值依次为 %s，以 %s 作为参考组。",
                         sum(groups$N), means, .grp_label(groups$Group[1]))
  if (NROW(eq)) {
    unequal <- isTRUE(eq$P_value[1] < .05)
    j <- if (unequal) 3L else 2L
    lv1 <- groups$Group[1]
    lv2 <- groups$Group[2]
    d_val <- eq$Diff_or_Effect[j]
    return(c(描述 = description,
      方法 = sprintf("方差齐性检验 %s，%s，%s，采用%s。", eq$Stat[1], .brief_p(eq$P_value[1]),
                  if (unequal) "两组方差不齐" else "两组方差差异不显著",
                  if (unequal) "Welch t 检验" else "等方差成组 t 检验"),
      组间差 = sprintf("%s，均值差（%s − %s）为 %+.4g，95%% 置信区间 [%s]，%s，%s。",
                      .cmp_phrase(lv2, lv1, d_val), lv2, lv1, d_val,
                      sub(" ~ ", ", ", eq$CI_95[j], fixed = TRUE), eq$Stat[j], .brief_p(eq$P_value[j])),
      结论 = if (eq$P_value[j] < .05) "两组均值差异有统计学意义。" else "两组均值差异无统计学意义。"))
  }
  block <- tab$block_vs_noblock
  test <- sprintf("%s%s 的组间检验 %s，%s。", if (NROW(block)) "控制区组后，" else "", f$Term[treatment],
    .brief_f(f$F_value[treatment], f$Df[treatment], f$Df[treatment + 1L], f$P_fmt[treatment]),
    if (.p_val(f$P_fmt[treatment]) < .05) "各组均值存在统计学差异" else "各组均值差异无统计学意义")
  if (NROW(block)) {
    coefficients <- utils::tail(tab$dummy_coefficients, nrow(groups) - 1L)
    contrasts <- vapply(seq_len(nrow(coefficients)), function(i) {
      d_val <- coefficients$Estimate[i]
      sprintf("%s相对%s的调整均值差为 %+.4g（%s，%s）",
              .grp_label(groups$Group[i + 1L]), .space_before_label(.grp_label(groups$Group[1])),
              d_val, .brief_ci(coefficients$CI_low[i], coefficients$CI_high[i]), .brief_p(coefficients$P_fmt[i]))
    }, character(1))
    return(c(描述 = description, 组间检验 = test,
      区组 = sprintf("模型先纳入区组，检验结果 %s，纳入区组后模型残差标准误由 %.4g 变为 %.4g。",
        .brief_f(f$F_value[1], f$Df[1], f$Df[3], f$P_fmt[1]), block$Residual_SD[1], block$Residual_SD[2]),
      .brief_items("参照组比较", contrasts, 2L)))
  }
  pairs <- tab$tukey_hsd
  sig <- if (NROW(pairs)) which(.p_val(pairs$P_fmt) < .05)
  comparison <- if (length(sig)) {
    items <- vapply(sig, function(idx) {
      pr <- .split_pair(pairs$Contrast[idx], groups$Group)
      sprintf("%s（差值 %+.3f，%s）", .cmp_phrase(pr[1], pr[2], pairs$diff[idx]),
              pairs$diff[idx], .brief_p(pairs$P_fmt[idx]))
    }, character(1))
    paste0("经 Tukey HSD 多重比较校正，差异有统计学意义的组对为", .space_before_label(paste(items, collapse = "，")), "。")
  } else if (NROW(pairs)) "经 Tukey HSD 多重比较校正，任意两组间的均值差异均无统计学意义。"
  c(描述 = description, 单因素方差分析 = test, 两两比较 = comparison)
}

.brief_factorial <- function(res) {
  tab <- res$tables
  f <- tab$typeI_vs_typeIII
  design <- sprintf("采用 %s × %s 双因素析因方差分析，%s，按 III 型偏平方和检验。", f$Term[1], f$Term[2],
    if (length(unique(tab$cell_means$n)) == 1L) "各水平组合样本量均衡" else "各水平组合样本量不均衡")
  significant <- .p_val(f$Type_III_P[3]) < .05
  interaction <- sprintf("两因素交互作用 %s，%s。", .brief_f(f$Type_III_F[3], f$Df[3], f$Df[4], f$Type_III_P[3]),
    if (significant) "一个因素的效应随另一因素的水平变化，需分层比较" else "交互作用不显著，可分别解释主效应")
  if (significant) {
    s <- tab$simple_effects
    lines <- vapply(seq_len(nrow(s)), function(idx) {
      parts <- strsplit(s$Direction[idx], " | ", fixed = TRUE)[[1]]
      cond <- strsplit(parts[2], "=", fixed = TRUE)[[1]]
      sprintf("当 %s 取“%s”水平时，%s 各水平均值为 %s，简单效应 F(%d, %d) = %.3f，Holm 校正后 %s，%s",
              cond[1], cond[2], parts[1], s$水平均值[idx], s$Df1[idx], s$合并误差自由度[idx],
              s$合并误差F[idx], .brief_p(s$Holm_P[idx]),
              if (s$Holm_P[idx] < .05) "差异有统计学意义" else "差异无统计学意义")
    }, character(1))
    return(c(设计 = design, 交互作用 = interaction, .brief_items("简单效应", lines, 2L)))
  }
  main <- sprintf("%s 主效应 %s，%s。", f$Term[1:2],
    .brief_f(f$Type_III_F[1:2], f$Df[1:2], f$Df[4], f$Type_III_P[1:2]),
    ifelse(.p_val(f$Type_III_P[1:2]) < .05, "边际均值差异有统计学意义", "边际均值差异无统计学意义"))
  c(设计 = design, 交互作用 = interaction, 主效应 = paste(main, collapse = ""))
}

.brief_cut <- function(res) {
  tab <- res$tables
  slope <- tab$continuous_coefficients[2, ]
  response <- all.vars(stats::formula(res$models$continuous))[1]
  comparison <- tab$cut_vs_continuous
  f <- tab$cut_oneway_anova
  idx <- seq(1L, nrow(f), by = 2L)
  groups <- sprintf("按%s划分时，组间 %s，AIC = %.2f", f$Scheme[idx],
                    .brief_f(f$F_value[idx], f$Df[idx], f$Df[idx + 1L], f$P_value[idx]),
                    comparison$AIC[-1])
  order_aic <- order(comparison$AIC)
  gap <- diff(comparison$AIC[order_aic[1:2]])
  choice <- if (order_aic[1] == 1L) "连续形式" else comparison$Criterion[order_aic[1]]
  dir_w <- if (slope$Estimate > 0) "增加" else if (slope$Estimate < 0) "减少" else "基本不变"
  eff_txt <- if (slope$Estimate == 0) {
    sprintf("%s 均值预计基本不变", response)
  } else {
    sprintf("%s 均值预计%s %.4g 个单位", response, dir_w, abs(slope$Estimate))
  }
  c(连续模型 = sprintf("%s 每增加 1 个单位，%s（%s，t = %.3f，%s）。赤池信息准则（AIC）为 %.2f。",
    slope$Term, eff_txt, .brief_ci(slope$CI_low, slope$CI_high), slope$t_value,
    .brief_p(slope$P_value), comparison$AIC[1]),
    .brief_items("切组比较", groups, 2L),
    选择 = sprintf("%s的 AIC 最低，比次优模型低 %.2f，%s。", choice, gap, if (gap < 2) "两者拟合相近，建议优先保留连续信息" else
      if (order_aic[1] == 1L) "拟合更优，优先保留连续形式" else "拟合更优，提示可能存在非线性关系"))
}

.brief_ancova <- function(res) {
  tab <- res$tables
  pa <- tab$parallelism_test[2, ]
  columns <- all.vars(stats::formula(res$models$interaction))
  g <- columns[2]
  x <- columns[3]
  test <- sprintf("%s 与协变量 %s 的交互项检验 %s，%s。", g, x, .brief_f(pa$F_value, pa$Df, pa$Res_Df, res$meta$par_p),
    if (res$meta$nonparallel) "斜率不平行，组间差随协变量取值而变化，改用含交互项模型" else "各组斜率差异不显著，可采用共同斜率模型")
  slopes <- tab$group_slopes
  if (res$meta$nonparallel) {
    rows <- slopes[-nrow(slopes), , drop = FALSE]
    slope_text <- paste0("各组内 ", x, " 的斜率依次为 ", paste(sprintf("%s %+.4g", .grp_label(rows$Group), rows$Group_Slope), collapse = "、"), "。")
    effects <- tab$协变量分层组间差
    if (!NROW(effects)) return(c(交互作用 = test, 组内斜率 = slope_text,
                              比较范围 = "各组协变量的观测范围没有共同交集，在同一取值下直接比较各组均值将涉及外推。"))
    lines <- vapply(seq_len(nrow(effects)), function(idx) {
      sprintf("当 %s = %.4g 时，调整均值差（%s）为 %+.4g（%s，Holm 校正后 %s）",
              x, effects$协变量值[idx], effects$Contrast[idx], effects$Adj_Diff[idx],
              .brief_ci(effects$CI_low[idx], effects$CI_high[idx]), .brief_p(effects$Holm_P[idx]))
    }, character(1))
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
    correction <- if (k > 2) "Holm 校正后 " else ""
    interval <- paste0(.brief_ci(pairs$CI_low, pairs$CI_high), "，")
  } else {
    group_row <- tab$type3_anova[1, ]
    at <- adjusted$Covar_At[1]
    pairs <- tab$adjusted_tukey_pairwise
    p <- .brief_p(pairs$Tukey_HSD_P)
    correction <- if (k > 2) "Tukey 校正后 " else ""
    interval <- ""
  }
  means <- paste(sprintf("%s %.4g", .grp_label(adjusted$Group), adjusted$Adj_Mean), collapse = "、")
  condition <- sprintf("将 %s 固定于总均值 %.4g 时，各组调整均值依次为 %s。", x, at, means)
  if (any(at < slopes$协变量最小值 | at > slopes$协变量最大值)) {
    condition <- paste0(condition, "需注意，总均值超出部分组的观测范围，相应调整均值涉及外推。")
  }
  group_test <- sprintf("共同斜率为 %+.4g，控制 %s 后组间检验 %s，%s。", slopes$Group_Slope[k + 1L], x,
    .brief_f(group_row$F_value, k - 1L, pa$Res_Df + pa$Df, group_row$P_fmt),
    if (.p_val(group_row$P_fmt) < .05) "调整后组间均值差异有统计学意义" else "调整后组间均值差异无统计学意义")
  lines <- vapply(seq_len(nrow(pairs)), function(idx) {
    sprintf("调整均值差（%s）为 %+.4g（%s%s%s）",
            pairs$Contrast[idx], pairs$Adj_Diff[idx],
            if (length(interval) == 1L) interval else interval[idx],
            correction, p[idx])
  }, character(1))
  sensitivity <- if (NROW(tab$ancova_model_fit) == 3L) {
    sprintf("协变量分别按连续形式和分组形式入模时，赤池信息准则（AIC）分别为 %.2f 和 %.2f。",
            tab$ancova_model_fit$AIC[2], tab$ancova_model_fit$AIC[3])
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
  correction <- if (sph$Time_Levels == 2L) "仅有 2 个时点，天然满足球形假定，无需球形检验。" else
    sprintf("Mauchly 球形检验 W = %.3f，%s，%s。", sph$Mauchly_W, .brief_p(sph$Mauchly_P),
      if (gg) sprintf("违背球形假定，受试者内效应采用 Greenhouse-Geisser（GG）校正（ε = %.3f）", sph$GG_epsilon) else "未违背球形假定，采用未校正结果")
  design <- sprintf("对 %s 在 %d 个时点的测量值作重复测量方差分析。%s", res$meta$included, sph$Time_Levels, correction)
  p <- if (gg) within$P_GG else within$P_uncorr
  eps <- if (gg) res$meta$epsilon_gg else 1
  within_f <- function(i) .brief_f(within$F_value[i], round(within$Df[i] * eps, 2),
                                     round(within$Df[nrow(within)] * eps, 2), p[i])
  main <- paste0("时间主效应 ", within_f(1), "。")
  if (multi) {
    main <- paste0(main, "组别主效应 ", .brief_f(between$F_value[1], between$Df[1], between$Df[2], between$P_uncorr[1]), "。")
    interaction <- sprintf("组别与时间交互作用 %s，%s。", within_f(2),
      if (.p_val(p[2]) < .05) "各组随时间的变化趋势不同" else "各组随时间的变化趋势无显著差异")
    if (.p_val(p[2]) >= .05) {
      interpretation <- paste0(if (.p_val(p[1]) < .05) "各时点总体均值存在统计学差异。" else "时间主效应无统计学意义。",
                               if (.p_val(between$P_uncorr[1]) < .05) "各组跨时点均值差异显著。" else "各组跨时点均值差异不显著。")
      return(c(方法 = design, 交互作用 = interaction, 主效应 = main, 结论 = interpretation))
    }
  } else {
    interaction <- NULL
    main <- paste0(main, if (.p_val(p[1]) < .05) "各时点均值存在统计学差异。" else "各时点均值差异无统计学意义。")
  }
  # 每组前 k−1 行依次用其余各时点减去首时点，选取末次与首次的差。
  pair <- tab$simple_effects_time_by_group
  ix <- seq(sph$Time_Levels - 1L, nrow(pair), by = choose(sph$Time_Levels, 2L))
  first_contrast <- if (multi) pair$Time_Contrast[ix[1]] else pair$Contrast[ix[1]]
  tp <- .split_pair(first_contrast)
  time_span <- if (nzchar(tp[2])) sprintf("末次（%s）与首次（%s）相比", tp[1], tp[2]) else "末次与首次相比"
  changes <- vapply(ix, function(row_i) {
    d_val <- pair$Mean_Diff[row_i]
    change <- if (d_val == 0) "不变" else sprintf("%s %.4g", if (d_val > 0) "上升" else "下降", abs(d_val))
    prefix <- if (multi) paste0(.grp_label(pair$Group[row_i]), "的均值") else "均值"
    sprintf("%s%s（%s）", prefix, change, .brief_p(pair$Paired_P_Bonf[row_i]))
  }, character(1))
  change <- paste0(time_span, "，", paste(changes, collapse = "，"), "，组内配对检验经 Bonferroni 校正。")
  last <- if (multi) {
    row <- utils::tail(tab$simple_effects_group_by_time, 1L)
    if (!is.na(row$Mean_Diff)) {
      pr <- .split_pair(row$Comparison)
      sprintf("末次测量（%s）时，%s，组间均值差（%s）为 %+.4g，按时点数作 Bonferroni 校正后 %s，%s。",
              row$Time, .cmp_phrase(pr[1], pr[2], row$Mean_Diff), row$Comparison, row$Mean_Diff,
              .brief_p(row$Bonferroni_P),
              if (.p_val(row$Bonferroni_P) < .05) "差异有统计学意义" else "差异无统计学意义")
    } else {
      sprintf("末次测量（%s）时，多组间横断面比较 F = %.3f，按时点数作 Bonferroni 校正后 %s，%s。",
              row$Time, row$CrossSectional_t, .brief_p(row$Bonferroni_P),
              if (.p_val(row$Bonferroni_P) < .05) "组间差异有统计学意义" else "组间差异无统计学意义")
    }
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
