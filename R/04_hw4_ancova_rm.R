## ======================================================================
## 04_hw4_ancova_rm.R — Lecture 4: ANCOVA & Repeated Measures ANOVA
## ======================================================================

.build_ancova_code <- function(data_name, y, group, base, ref = NULL) {
  lines <- c(
    if (!is.null(ref) && nzchar(ref)) sprintf("%s$%s <- relevel(factor(%s$%s), ref = '%s')", data_name, bt(group), data_name, bt(group), ref)
    else sprintf("%s$%s <- factor(%s$%s)", data_name, bt(group), data_name, bt(group)),
    sprintf("m_int <- lm(%s ~ %s * %s, data = %s); anova(m_int) # 平行斜率检验", bt(y), bt(group), bt(base), data_name),
    sprintf("m_anc <- lm(%s ~ %s + %s, data = %s); summary(m_anc); drop1(m_anc, test = 'F')", bt(y), bt(group), bt(base), data_name),
    sprintf("nd <- data.frame(%s = levels(%s$%s), %s = mean(%s$%s))", bt(group), data_name, bt(group), bt(base), data_name, bt(base)),
    "predict(m_anc, newdata = nd, interval = 'confidence', se.fit = TRUE)",
    sprintf("emm <- emmeans::emmeans(m_anc, ~ %s); emm; pairs(emm, adjust = 'bonferroni'); pairs(emm, adjust = 'tukey')", bt(group)),
    "emmeans::contrast(emm, method = 'trt.vs.ctrl', adjust = 'dunnett')"
  )
  paste(lines, collapse = "\n")
}

.build_rm_code <- function(data_name, id, dv, within, between, wide_cols) {
  if (!is.null(wide_cols) && length(wide_cols) >= 2L) {
    cols_str <- paste(sprintf("'%s'", wide_cols), collapse = ", ")
    prep <- c(
      sprintf("df_long <- tidyr::pivot_longer(%s, cols = c(%s), names_to = 'time', values_to = 'score')", data_name, cols_str),
      sprintf("df_long$%s <- factor(df_long$%s); df_long$time <- factor(df_long$time, levels = c(%s))", bt(id), bt(id), cols_str)
    )
    dv_n <- "score"; within_n <- "time"; d_nm <- "df_long"
  } else {
    prep <- sprintf("%s$%s <- factor(%s$%s); %s$%s <- factor(%s$%s)",
                    data_name, bt(id), data_name, bt(id), data_name, bt(within), data_name, bt(within))
    dv_n <- dv; within_n <- within; d_nm <- data_name
  }
  rhs <- if (!is.null(between) && nzchar(between)) paste0(bt(between), " * ", bt(within_n)) else bt(within_n)
  paste(c(
    prep,
    sprintf("mod <- aov(%s ~ %s + Error(%s / %s), data = %s)", bt(dv_n), rhs, bt(id), bt(within_n), d_nm),
    "summary(mod)",
    "mauchly.test(lm(Y_wide ~ 1), X = ~1) # 或 lm(Y_wide ~ group)"
  ), collapse = "\n")
}

#' Run Lecture 4 Step-by-Step ANCOVA
#'
#' @param data data.frame
#' @param y character endpoint variable name
#' @param group character grouping factor name
#' @param base character baseline covariate name
#' @param ref optional character reference level for \code{group}
#' @param data_name label for reproducible code
#' @return object of class \code{exam_res}
run_ancova <- function(data, y, group, base, ref = NULL,
                       data_name = "df") {
  stopifnot(is.data.frame(data), length(y) == 1L, length(group) == 1L, length(base) == 1L)
  cols <- c(y, group, base)
  if (anyDuplicated(cols)) stop("结局、分组、基线变量不能重复。")
  miss <- setdiff(cols, names(data))
  if (length(miss) > 0) stop("数据中缺少以下变量，请核对列名，缺少项为 ", paste(miss, collapse = "、"), "。")

  df <- data[, cols, drop = FALSE]
  df <- df[stats::complete.cases(df), , drop = FALSE]
  df[[group]] <- prepare_factor(df[[group]], ref = ref)
  .check_ancova(df, y, group, base)
  if (length(ref) && nzchar(ref) && !ref %in% levels(df[[group]])) stop("参考组不在完整样本中。")
  df$.__diff__ <- df[[y]] - df[[base]]
  lvls <- levels(df[[group]])
  k_grp <- length(lvls)
  x_bar <- mean(df[[base]])

  ## 1. Group descriptive stats
  desc_df <- do.call(rbind, lapply(lvls, function(lv) {
    s <- df[df[[group]] == lv, , drop = FALSE]
    data.frame(
      Group = lv, N = nrow(s),
      Base_Mean = round(mean(s[[base]]), 3), Base_SD = round(stats::sd(s[[base]]), 3),
      Post_Mean = round(mean(s[[y]]), 3), Post_SD = round(stats::sd(s[[y]]), 3),
      Diff_Mean = round(mean(s$.__diff__), 3), Diff_SD = round(stats::sd(s$.__diff__), 3),
      stringsAsFactors = FALSE
    )
  }))

  ## 2. Unadjusted & change-score comparisons + baseline imbalance test
  cmp_rows <- list()
  add_cmp <- function(nm, fit_obj, fml_obj, is_2grp = (k_grp == 2L)) {
    if (is_2grp) {
      tt <- stats::t.test(fml_obj, data = df, var.equal = TRUE)
      ## t.test reports level1 - level2; flip to level2 - level1 (non-ref minus ref)
      ## so the sign matches adjusted_pairwise_diff.
      d_est <- unname(tt$estimate[2] - tt$estimate[1])
      ci_f <- -rev(tt$conf.int)
      cmp_rows[[length(cmp_rows) + 1L]] <<- data.frame(
        Method = sprintf("%s [%s - %s]", nm, lvls[2], lvls[1]),
        Stat = sprintf("t = %.3f (df=%.0f)", -as.numeric(tt$statistic), as.numeric(tt$parameter)),
        Diff_or_Effect = round(d_est, 4),
        CI_95 = sprintf("[%.3f, %.3f]", ci_f[1], ci_f[2]),
        P_value = signif(tt$p.value, 4),
        P_fmt = fmt_p(tt$p.value),
        stringsAsFactors = FALSE
      )
    } else {
      av <- stats::anova(fit_obj)
      cmp_rows[[length(cmp_rows) + 1L]] <<- data.frame(
        Method = nm,
        Stat = sprintf("F(%d, %d) = %.3f", av[1, "Df"], av[2, "Df"], av[1, "F value"]),
        Diff_or_Effect = NA_real_,
        CI_95 = "多组总体F检验",
        P_value = signif(av[1, "Pr(>F)"], 4),
        P_fmt = fmt_p(av[1, "Pr(>F)"]),
        stringsAsFactors = FALSE
      )
    }
  }
  add_cmp("基线均衡性检验 (Base ~ Group)", stats::lm(make_formula(base, bt(group)), df), make_formula(base, bt(group)))
  add_cmp("未校正终点检验 (Post ~ Group)", stats::lm(make_formula(y, bt(group)), df), make_formula(y, bt(group)))
  add_cmp("差值检验 ((Post - Base) ~ Group)", stats::lm(make_formula(".__diff__", bt(group)), df), make_formula(".__diff__", bt(group)))
  unadj_comp_df <- do.call(rbind, cmp_rows)
  rownames(unadj_comp_df) <- NULL

  ## 3. Parallelism check（嵌套模型 F 检验）& 各组斜率 vs 共同斜率
  pa <- ancova_parallel(df, y, group, base)
  fit_int <- pa$m_int
  p_par <- pa$p
  f_par <- pa$F
  nonparallel <- p_par < .05
  conditional <- if (nonparallel) ancova_conditional(df, group, base, pa)
  slopes_df <- pa$slopes

  ## 4. Parallel ANCOVA & centered model
  fit_anc <- stats::lm(make_formula(y, c(bt(group), bt(base))), data = df)
  df$.__base_c__ <- df[[base]] - x_bar
  fit_c <- stats::lm(make_formula(y, c(bt(group), ".__base_c__")), data = df)

  a1_gb <- stats::anova(fit_anc)
  a1_bg <- stats::anova(stats::lm(make_formula(y, c(bt(base), bt(group))), data = df))
  d1_anc <- stats::drop1(fit_anc, test = "F")

  rownames(a1_gb) <- .unbt(rownames(a1_gb))
  rownames(a1_bg) <- .unbt(rownames(a1_bg))
  rownames(d1_anc) <- .unbt(rownames(d1_anc))
  ss_order_df <- data.frame(
    Order_or_Type = c("I 型顺序检验（先分组后基线）的分组项", "I 型顺序检验（先基线后分组）的分组项", "II/III 型偏检验（drop1）的分组项", "II/III 型偏检验（drop1）的基线项"),
    Sum_Sq = round(c(a1_gb[group, "Sum Sq"], a1_bg[group, "Sum Sq"], d1_anc[group, "Sum of Sq"], d1_anc[base, "Sum of Sq"]), 4),
    F_value = round(c(a1_gb[group, "F value"], a1_bg[group, "F value"], d1_anc[group, "F value"], d1_anc[base, "F value"]), 4),
    P_fmt = fmt_p(c(a1_gb[group, "Pr(>F)"], a1_bg[group, "Pr(>F)"], d1_anc[group, "Pr(>F)"], d1_anc[base, "Pr(>F)"])),
    stringsAsFactors = FALSE
  )

  ## 5. Adjusted means at grand mean baseline & pairwise comparisons
  nd <- data.frame(g = factor(lvls, levels = lvls), b = x_bar, stringsAsFactors = FALSE)
  names(nd) <- c(group, base)
  pr_adj <- stats::predict(fit_anc, newdata = nd, interval = "confidence", se.fit = TRUE)
  adj_means_df <- data.frame(
    Group = lvls,
    Grand_Mean_Base = round(x_bar, 4),
    Adj_Mean = round(pr_adj$fit[, "fit"], 4),
    SE = round(pr_adj$se.fit, 4),
    CI_low = round(pr_adj$fit[, "lwr"], 4),
    CI_high = round(pr_adj$fit[, "upr"], 4),
    stringsAsFactors = FALSE
  )

  ## Pairwise adjusted differences (with CI & Tukey/Bonf if k >= 3)
  fml_rhs <- stats::delete.response(stats::terms(fit_anc))
  L <- stats::model.matrix(fml_rhs, data = nd)
  b_hat <- stats::coef(fit_anc)
  V_hat <- stats::vcov(fit_anc)
  df_res <- stats::df.residual(fit_anc)
  crit_t <- stats::qt(0.975, df_res)
  n_pairs <- choose(k_grp, 2)
  pair_rows <- list()
  for (i in seq_len(k_grp - 1L)) {
    for (j in (i + 1L):k_grp) {
      dvec <- L[j, ] - L[i, ]
      est <- sum(dvec * b_hat)
      se  <- sqrt(as.numeric(t(dvec) %*% V_hat %*% dvec))
      tv  <- est / se
      p_r <- 2 * stats::pt(-abs(tv), df_res)
      p_tk <- stats::ptukey(sqrt(2) * abs(tv), nmeans = k_grp, df = df_res, lower.tail = FALSE)
      pair_rows[[length(pair_rows) + 1L]] <- data.frame(
        Contrast = paste0(lvls[j], " - ", lvls[i]),
        Adj_Diff = round(est, 4),
        SE = round(se, 4),
        CI_low = round(est - crit_t * se, 4),
        CI_high = round(est + crit_t * se, 4),
        t_value = round(tv, 3),
        df = df_res,
        P_fmt = fmt_p(p_r),
        P_value = p_r,
        Tukey_P = if (k_grp >= 3L) fmt_p(p_tk) else NA_character_,
        stringsAsFactors = FALSE
      )
    }
  }
  pair_diff_df <- do.call(rbind, pair_rows)
  pair_diff_df$Holm_P <- stats::p.adjust(pair_diff_df$P_value, "holm")

  ## 6. Plot
  plots <- list()
  plots$hw4_parallel <- plot_ancova_parallel(df, y, group, base, pa)
  if (!nonparallel) plots$hw4_ancova <- exam_plot(function() {
    graphics::par(mfrow = c(1, 2), mar = c(4.4, 4.4, 2.6, 1.2), las = 1,
                  tcl = -0.3, mgp = c(2.4, 0.65, 0), cex = 0.88, bg = .toolkit_palette$bg)
    pal <- c(.toolkit_palette$blue, .toolkit_palette$amber, .toolkit_palette$teal,
             .toolkit_palette$red, "#6B5B95")[seq_len(k_grp)]
    xr <- range(df[[base]])
    x_seq <- seq(xr[1], xr[2], length.out = 100)
    graphics::plot(NA, xlim = xr + c(-0.04, 0.04) * diff(xr), ylim = range(df[[y]]),
                   xlab = paste0("基线协变量 (", base, ")"), ylab = paste0("终点结局 (", y, ")"),
                   main = sprintf("(a) 协方差平行线与基线拉平 (平行性 %s)", p_phrase(p_par)))
    for (i in seq_len(k_grp)) {
      sub <- df[df[[group]] == lvls[i], , drop = FALSE]
      graphics::points(sub[[base]], sub[[y]], pch = 18 + (i %% 3), cex = 0.72,
                       col = grDevices::adjustcolor(pal[i], alpha.f = 0.55))
      nd_line <- data.frame(g = factor(lvls[i], levels = lvls), b = x_seq, stringsAsFactors = FALSE)
      names(nd_line) <- c(group, base)
      graphics::lines(x_seq, stats::predict(fit_anc, nd_line), col = pal[i], lwd = 2.2)
      mx <- mean(sub[[base]]); my <- mean(sub[[y]])
      graphics::points(mx, my, pch = 21, bg = "white", col = pal[i], lwd = 2, cex = 1.25)
      graphics::points(x_bar, adj_means_df$Adj_Mean[i], pch = 19, col = pal[i], cex = 1.35)
      graphics::arrows(mx, my, x_bar, adj_means_df$Adj_Mean[i], length = 0.07, lty = 3, col = pal[i], lwd = 1.3)
    }
    graphics::abline(v = x_bar, lty = 2, col = "grey40")
    graphics::legend("topleft", c(lvls, "空心点为原始均值", "实心点为校正均值"),
                     col = c(pal, "grey30", "grey30"), pch = c(rep(19, k_grp), 21, 19),
                     pt.bg = c(rep(NA, k_grp), "white", "grey30"), bty = "n", cex = 0.76)

    ## Right panel: raw vs adjusted means CI
    xs_r <- seq_len(k_grp) - 0.14
    xs_a <- seq_len(k_grp) + 0.14
    se_r <- desc_df$Post_SD / sqrt(desc_df$N)
    lo_r <- desc_df$Post_Mean - stats::qt(0.975, desc_df$N - 1) * se_r
    hi_r <- desc_df$Post_Mean + stats::qt(0.975, desc_df$N - 1) * se_r
    yr <- range(c(lo_r, hi_r, adj_means_df$CI_low, adj_means_df$CI_high))
    yr <- yr + c(-0.08, 0.12) * diff(yr)
    graphics::plot(NA, xlim = c(0.5, k_grp + 0.5), ylim = yr, xaxt = "n",
                   xlab = group, ylab = paste0(y, " 估计均值与 95% CI"),
                   main = "(b) 校正前终点均值 vs 协方差校正均值")
    graphics::axis(1, at = seq_len(k_grp), labels = lvls)
    graphics::arrows(xs_r, lo_r, xs_r, hi_r, angle = 90, code = 3, length = 0.06, col = pal, lwd = 1.6, lty = 2)
    graphics::points(xs_r, desc_df$Post_Mean, pch = 21, bg = "white", col = pal, cex = 1.25, lwd = 2)
    graphics::arrows(xs_a, adj_means_df$CI_low, xs_a, adj_means_df$CI_high, angle = 90, code = 3, length = 0.06, col = pal, lwd = 2.0)
    graphics::points(xs_a, adj_means_df$Adj_Mean, pch = 19, col = pal, cex = 1.35)
    graphics::legend("topright", c("空心虚线为未校正终点", "实心实线为协方差校正"),
                     pch = c(21, 19), lty = c(2, 1), pt.bg = c("white", NA),
                     col = "grey30", bty = "n", cex = 0.78)
  }, width = 10.2, height = 4.3)

  ## 7. Narrative interpretation
  p_base <- unadj_comp_df$P_value[1]
  p_raw  <- unadj_comp_df$P_value[2]
  p_anc  <- d1_anc[group, "Pr(>F)"]
  stat_clean <- sub(" \\(df=([^)]+)\\)", "，df = \\1", unadj_comp_df$Stat)
  notes <- sprintf("%s首先检验基线协变量 %s 的组间均衡性，各组基线均值差异%s（%s，%s）。未作协方差调整时，直接比较终点 %s 与比较差值（终点减基线）的组间检验结果分别为 %s（%s）和 %s（%s）。",
    .regression_sample(nrow(df), nrow(data)), base,
    if (p_base < .05) "有统计学意义，存在基线不均衡" else "无统计学意义，基线较为均衡",
    stat_clean[1], p_phrase(p_base), y,
    stat_clean[2], p_phrase(p_raw), stat_clean[3], p_phrase(unadj_comp_df$P_value[3]))
  if (nonparallel) {
    notes <- c(notes, conditional$note)
  } else {
    means <- sprintf("%s %.3f（95%% 置信区间 [%.3f, %.3f]）", .grp_label(lvls), adj_means_df$Adj_Mean,
                     adj_means_df$CI_low, adj_means_df$CI_high)
    pairs <- vapply(seq_len(nrow(pair_diff_df)), function(idx) {
      pr <- .split_pair(pair_diff_df$Contrast[idx], lvls)
      d_val <- pair_diff_df$Adj_Diff[idx]
      p_val <- pair_diff_df$Holm_P[idx]
      sprintf("%s，调整均值差（%s）为 %+.3f（逐项 95%% 置信区间 [%.3f, %.3f]，%s%s），%s",
              .cmp_phrase(pr[1], pr[2], d_val), pair_diff_df$Contrast[idx], d_val,
              pair_diff_df$CI_low[idx], pair_diff_df$CI_high[idx],
              if (k_grp > 2) "Holm 校正后 " else "", p_phrase(p_val),
              if (p_val < .05) "差异有统计学意义" else "差异无统计学意义")
    }, character(1))
    slope_dir <- if (pa$b > 0) "增加" else if (pa$b < 0) "减少" else "基本不变"
    slope_effect <- if (pa$b == 0) sprintf("终点 %s 的均值预计基本不变", y) else sprintf("终点 %s 的均值预计%s %.4f 个单位", y, slope_dir, abs(pa$b))
    notes <- c(notes,
      sprintf("各组单独拟合的斜率依次为%s。分组与基线交互项的平行性检验结果为 F(%d, %d) = %.3f，%s，各组斜率差异不显著，可采用共同斜率模型。",
              .space_before_label(paste(sprintf("%s %.4f", .grp_label(lvls), slopes_df$Group_Slope[seq_len(k_grp)]), collapse = "、")),
              pa$test$Df[2], pa$test$Res_Df[2], f_par, p_phrase(p_par)),
      sprintf("在共同斜率模型中，同一组内基线 %s 每增加 1 个单位，%s（共同斜率 b = %+.4f，%s）。控制基线水平后，组间偏 F 检验结果为 F(%d, %d) = %.3f，%s，%s。",
              base, slope_effect, pa$b, p_phrase(pa$p_b), k_grp - 1L, df_res, d1_anc[group, "F value"], p_phrase(p_anc),
              if (p_anc < .05) "各组调整后终点均值存在统计学差异" else "各组调整后终点均值差异无统计学意义"),
      sprintf("将基线 %s 固定在全体样本的均值 %.3f 时，各组终点 %s 的调整均值（校正均值）依次为%s。", base, x_bar, y, paste(.space_before_label(means), collapse = "，")),
      .ancova_overlap(df, group, base),
      paste0(if (k_grp > 2) "进一步对调整后均值作两两比较，P 值按 Holm 法校正多重检验。" else "调整基线后的两组终点均值差如下。",
             paste(pairs, collapse = "。"), "。"))
  }
  report_text <- paste(notes, collapse = "\n\n")

  new_exam_res(
    module = "hw4_ancova",
    title = sprintf("协方差分析全套流程 (%s ~ %s + %s)", y, group, base),
    call_code = .build_ancova_code(data_name, y, group, base, ref),
    tables = list(
      group_descriptive = desc_df,
      unadjusted_vs_diff_tests = unadj_comp_df,
      parallelism_test = pa$test,
      group_slopes = slopes_df,
      协变量分层组间差 = conditional$table,
      交互模型系数 = if (nonparallel) tidy_lm_coefs(fit_int),
      type1_vs_drop1_comparison = ss_order_df,
      ancova_coefficients = tidy_lm_coefs(fit_anc),
      adjusted_means = adj_means_df,
      adjusted_pairwise_diff = pair_diff_df,
      adjusted_multiple_comparisons = .adjusted_pairwise_tukey(fit_anc, df, group, base),
      centered_coefficients = tidy_lm_coefs(fit_c)
    ),
    plots = plots,
    report_text = report_text,
    meta = list(nonparallel = nonparallel, par_p = p_par, n = nrow(df)),
    models = list(ancova = fit_anc, interaction = fit_int, centered = fit_c)
  )
}

#' Run Lecture 4 Repeated Measures ANOVA (Single-Group or Multi-Group, Wide or Long)
#'
#' @param data data.frame
#' @param id character subject ID column name
#' @param dv character outcome variable name (long format; leave NULL when using \code{wide_cols})
#' @param within character time/condition factor name (long format; leave NULL when using \code{wide_cols})
#' @param between optional character between-subject group factor name (NULL for single-group RM-ANOVA)
#' @param wide_cols optional character vector of repeated measurement columns in wide format
#' @param time_labels optional labels matching \code{wide_cols} or levels of \code{within}
#' @param ref_between optional reference level for \code{between}
#' @param data_name label for reproducible code
#' @return object of class \code{exam_res}
run_rm_anova <- function(data, id, dv = NULL, within = NULL, between = NULL,
                         wide_cols = NULL, time_levels = NULL, ref_between = NULL,
                         data_name = "df") {
  stopifnot(is.data.frame(data), length(id) == 1L)
  if (!is.null(between) && !nzchar(between)) between <- NULL
  if (!is.null(wide_cols) && length(wide_cols) == 0L) wide_cols <- NULL

  if (!id %in% names(data) || anyNA(data[[id]]) || any(!nzchar(trimws(as.character(data[[id]]))))) {
    stop("编号列缺失或含空值，请核对编号。")
  }
  n_original <- length(unique(data[[id]]))
  if (anyDuplicated(c(id, between, if (is.null(wide_cols)) c(within, dv) else wide_cols))) {
    stop("编号、组别和时点或结局列不得重复。")
  }

  ## Build balanced long data and wide matrix Y
  if (!is.null(wide_cols)) {
    if (length(wide_cols) < 2L) stop("宽表重复测量至少需要选择 2 个时点列。")
    req_cols <- c(id, between, wide_cols)
    miss <- setdiff(req_cols, names(data))
    if (length(miss) > 0) stop("数据中缺少以下变量列，请核对列名，缺少项为 ", paste(miss, collapse = "、"), "。")

    if (anyDuplicated(data[[id]])) stop("宽表中编号重复，每个编号应只占一行。")
    if (!all(vapply(data[wide_cols], is.numeric, logical(1)))) stop("各时点测量值须为数值型。")
    if (length(time_levels) && (length(time_levels) != length(wide_cols) || anyDuplicated(time_levels))) stop("时点标签须与测量列一一对应。")
    dw <- data[, req_cols, drop = FALSE]
    dw <- dw[stats::complete.cases(dw), , drop = FALSE]
    dw[[id]] <- factor(dw[[id]])
    if (!is.null(between)) dw[[between]] <- prepare_factor(dw[[between]], ref = ref_between)
    t_lvls <- if (!is.null(time_levels) && length(time_levels) == length(wide_cols)) time_levels else wide_cols
    names(dw)[match(wide_cols, names(dw))] <- t_lvls

    df_long <- tidyr::pivot_longer(dw, cols = tidyselect::all_of(t_lvls), names_to = "time", values_to = "score")
    df_long <- as.data.frame(df_long)
    df_long$time <- factor(df_long$time, levels = t_lvls)
    dv_nm <- "score"; within_nm <- "time"
    Y <- as.matrix(dw[, t_lvls, drop = FALSE])
    grp_vec <- if (!is.null(between)) dw[[between]] else NULL
  } else {
    if (is.null(dv) || is.null(within)) stop("长表格式需同时指定结局变量与时点变量，或改用宽表时点列。")
    req_cols <- c(id, dv, within, between)
    miss <- setdiff(req_cols, names(data))
    if (length(miss) > 0) stop("数据中缺少以下变量列，请核对列名，缺少项为 ", paste(miss, collapse = "、"), "。")

    dl <- data[, req_cols, drop = FALSE]
    if (!is.numeric(dl[[dv]])) stop("重复测量结局须为数值型。")
    if (anyNA(dl[[within]]) || any(!nzchar(trimws(as.character(dl[[within]]))))) stop("时点缺失，请先核对时点。")
    if (anyDuplicated(dl[c(id, within)])) stop("同一编号在同一时点有重复记录，请核查编号和时点。")
    if (!is.null(between)) {
      changed <- vapply(split(dl[[between]], dl[[id]]), function(v) length(unique(v[!is.na(v)])) > 1L, logical(1))
      if (any(changed)) stop("同一编号对应的组别发生变化，请核对编号 ", paste(names(changed)[changed], collapse = "、"))
    }
    dl[[id]] <- factor(dl[[id]])
    t_lvls <- if (!is.null(time_levels)) time_levels else if (is.factor(dl[[within]])) levels(dl[[within]]) else unique(as.character(dl[[within]]))
    t_lvls <- as.character(t_lvls)
    if (length(t_lvls) < 2 || anyDuplicated(t_lvls) || !setequal(t_lvls, as.character(dl[[within]]))) {
      stop("需至少两个时点，时点顺序应完整且不重复。")
    }
    dl[[within]] <- factor(dl[[within]], levels = t_lvls)
    if (!is.null(between)) dl[[between]] <- prepare_factor(dl[[between]], ref = ref_between)

    ## Pivot to wide & retain complete subjects across all time points
    if (!is.null(between)) {
      dw <- tidyr::pivot_wider(dl[, c(id, between, within, dv)], names_from = tidyselect::all_of(within), values_from = tidyselect::all_of(dv))
    } else {
      dw <- tidyr::pivot_wider(dl[, c(id, within, dv)], names_from = tidyselect::all_of(within), values_from = tidyselect::all_of(dv))
    }
    dw <- as.data.frame(dw)
    dw <- droplevels(dw[stats::complete.cases(dw), , drop = FALSE])
    Y <- as.matrix(dw[, t_lvls, drop = FALSE])
    grp_vec <- if (!is.null(between)) dw[[between]] else NULL
    df_long <- dl[dl[[id]] %in% dw[[id]], , drop = FALSE]
    df_long <- droplevels(df_long)
    dv_nm <- dv; within_nm <- within
  }

  N_subj <- nrow(Y)
  k_time <- ncol(Y)
  if (k_time < 2L || N_subj < 2L || any(!is.finite(Y))) stop("完整记录或时点不足，或存在非有限测量值。")
  if (length(grp_vec) && (nlevels(grp_vec) < 2L || min(table(grp_vec)) < 2L)) {
    stop("混合设计至少需要两个组，每组至少有两个对象完成全部测量。单组分析请清空组别列。")
  }
  if (N_subj - max(1L, nlevels(grp_vec)) < k_time - 1L) stop("有完整测量记录的对象过少，无法估计各时点差值的协方差。")
  excluded_ids <- setdiff(as.character(data[[id]]), as.character(dw[[id]]))

  ## 1. Descriptive stats
  if (is.null(between)) {
    desc_df <- data.frame(
      Time = t_lvls, N = N_subj,
      Mean = round(colMeans(Y), 4),
      SD = round(apply(Y, 2, stats::sd), 4),
      SE = round(apply(Y, 2, stats::sd) / sqrt(N_subj), 4),
      stringsAsFactors = FALSE, row.names = NULL
    )
  } else {
    g_lvls <- levels(grp_vec)
    desc_rows <- list()
    for (g in g_lvls) {
      Yg <- Y[grp_vec == g, , drop = FALSE]
      for (j in seq_len(k_time)) {
        desc_rows[[length(desc_rows) + 1L]] <- data.frame(
          Group = g, Time = t_lvls[j], N = nrow(Yg),
          Mean = round(mean(Yg[, j]), 4),
          SD = round(stats::sd(Yg[, j]), 4),
          SE = round(stats::sd(Yg[, j]) / sqrt(nrow(Yg)), 4),
          stringsAsFactors = FALSE
        )
      }
    }
    desc_df <- do.call(rbind, desc_rows)
  }

  ## 2. Fit aov() + Sphericity (Mauchly + GG + HF)
  if (is.null(between)) {
    fml_rm <- stats::as.formula(paste(bt(dv_nm), "~", bt(within_nm), "+ Error(", bt(id), "/", bt(within_nm), ")"))
    mod_rm <- stats::aov(fml_rm, data = df_long)
    fit_mlm <- stats::lm(Y ~ 1)
    g_count <- 1L
  } else {
    fml_rm <- stats::as.formula(paste(bt(dv_nm), "~", bt(between), "*", bt(within_nm), "+ Error(", bt(id), "/", bt(within_nm), ")"))
    mod_rm <- stats::aov(fml_rm, data = df_long)
    fit_mlm <- stats::lm(Y ~ grp_vec)
    g_count <- nlevels(grp_vec)
  }
  s_rm <- summary(mod_rm)

  p_mauchly <- NA_real_; W_mauchly <- NA_real_
  eps_gg <- 1.0; eps_hf <- 1.0
  if (k_time >= 3L) {
    mt <- tryCatch(stats::mauchly.test(fit_mlm, X = ~ 1), error = function(e) NULL)
    if (is.null(mt) || !is.finite(mt$p.value)) stop("球形检验无法估计，请检查重复列、零变异时间差或完整样本量。")
    W_mauchly <- as.numeric(mt$statistic)
    p_mauchly <- mt$p.value
    H <- t(stats::contr.helmert(k_time))
    C_orth <- sweep(H, 1, sqrt(rowSums(H^2)), "/")
    Sigma_e <- crossprod(stats::residuals(fit_mlm)) / fit_mlm$df.residual
    S_c <- C_orth %*% Sigma_e %*% t(C_orth)
    ev <- eigen(S_c, symmetric = TRUE, only.values = TRUE)$values
    p_c <- k_time - 1L
    eps_gg <- sum(ev)^2 / (p_c * sum(ev^2))
    ## Huynh-Feldt epsilon with Lecoutre (1991) correction (N - g + 1), as in car/afex.
    ## Identical to the original 1976 formula for a single group; the original is biased when g > 1.
    eps_hf_raw <- ((N_subj - g_count + 1) * p_c * eps_gg - 2) / (p_c * ((N_subj - g_count) - p_c * eps_gg))
    eps_hf <- max(eps_gg, min(1.0, eps_hf_raw))
  }

  sphericity_df <- data.frame(
    Within_Factor = within_nm,
    Time_Levels = k_time,
    Mauchly_W = if (is.na(W_mauchly)) NA_real_ else round(W_mauchly, 4),
    Mauchly_P = if (k_time == 2L) "无需检验" else fmt_p(p_mauchly),
    GG_epsilon = round(eps_gg, 4),
    HF_epsilon = round(eps_hf, 4),
    Decision = if (k_time < 3L) "仅 2 个时点（天然满足球形假定）" else if (p_mauchly < 0.05) "违背球形假定（P < 0.05，改用 GG 校正）" else "满足球形假定（采用未校正结果）",
    stringsAsFactors = FALSE
  )

  ## Build unified ANOVA table with GG & HF P-values for within-subject terms
  s_rm_nms <- sub("^Error:\\s*", "", names(s_rm))
  err_w_idx <- which(grepl(":", s_rm_nms))[1]
  err_id_idx <- which(!grepl(":", s_rm_nms))[1]
  tab_w <- s_rm[[err_w_idx]][[1]]
  rownames(tab_w) <- trimws(rownames(tab_w))
  ss_err_w <- tab_w["Residuals", "Sum Sq"]
  df_err_w <- tab_w["Residuals", "Df"]
  ms_err_w <- tab_w["Residuals", "Mean Sq"]

  aov_rows <- list()
  if (!is.null(between)) {
    tab_b <- s_rm[[err_id_idx]][[1]]
    rownames(tab_b) <- trimws(rownames(tab_b))
    ss_err_b <- tab_b["Residuals", "Sum Sq"]
    df_err_b <- tab_b["Residuals", "Df"]
    ms_err_b <- tab_b["Residuals", "Mean Sq"]
    for (rn in trimws(rownames(tab_b))) {
      idx <- which(trimws(rownames(tab_b)) == rn)
      is_res <- rn == "Residuals"
      aov_rows[[length(aov_rows) + 1L]] <- data.frame(
        Stratum = "受试者间 (Between)",
        Effect = ifelse(is_res, "误差 (Subjects within Group)", rn),
        Df = tab_b[idx, "Df"],
        Sum_Sq = round(tab_b[idx, "Sum Sq"], 4),
        Mean_Sq = round(tab_b[idx, "Mean Sq"], 4),
        F_value = if (is_res) NA_real_ else round(tab_b[idx, "F value"], 4),
        P_uncorr = if (is_res) NA_character_ else fmt_p(tab_b[idx, "Pr(>F)"]),
        P_GG = if (is_res) NA_character_ else fmt_p(tab_b[idx, "Pr(>F)"]),
        P_HF = if (is_res) NA_character_ else fmt_p(tab_b[idx, "Pr(>F)"]),
        Partial_Eta2 = if (is_res) NA_real_ else round(tab_b[idx, "Sum Sq"] / (tab_b[idx, "Sum Sq"] + ss_err_b), 4),
        stringsAsFactors = FALSE
      )
    }
  } else {
    ms_err_b <- NA_real_; df_err_b <- NA_integer_
  }

  for (rn in trimws(rownames(tab_w))) {
    idx <- which(trimws(rownames(tab_w)) == rn)
    is_res <- rn == "Residuals"
    f_v <- if (is_res) NA_real_ else tab_w[idx, "F value"]
    df1 <- tab_w[idx, "Df"]
    p_u <- if (is_res) NA_real_ else tab_w[idx, "Pr(>F)"]
    p_g <- if (is_res) NA_real_ else stats::pf(f_v, df1 * eps_gg, df_err_w * eps_gg, lower.tail = FALSE)
    p_h <- if (is_res) NA_real_ else stats::pf(f_v, df1 * eps_hf, df_err_w * eps_hf, lower.tail = FALSE)
    aov_rows[[length(aov_rows) + 1L]] <- data.frame(
      Stratum = "受试者内 (Within)",
      Effect = ifelse(is_res, "组内误差 (Residuals)", rn),
      Df = df1,
      Sum_Sq = round(tab_w[idx, "Sum Sq"], 4),
      Mean_Sq = round(tab_w[idx, "Mean Sq"], 4),
      F_value = round(f_v, 4),
      P_uncorr = fmt_p(p_u),
      P_GG = fmt_p(p_g),
      P_HF = fmt_p(p_h),
      Partial_Eta2 = if (is_res) NA_real_ else round(tab_w[idx, "Sum Sq"] / (tab_w[idx, "Sum Sq"] + ss_err_w), 4),
      stringsAsFactors = FALSE
    )
  }
  rm_aov_df <- do.call(rbind, aov_rows)

  sph_needed <- k_time >= 3L && p_mauchly < .05
  p_col <- if (sph_needed) "P_GG" else "P_uncorr"
  if (!is.finite(ms_err_w) || ms_err_w <= 0) stop("组内误差没有变异，请检查时点列。")

  ## 3. Pairwise / Simple Effects Comparisons
  n_pairs_t <- choose(k_time, 2)
  simple_time_df <- NULL
  simple_group_df <- NULL

  if (is.null(between)) {
    se_pool <- sqrt(2 * ms_err_w / N_subj)
    rows_t <- list()
    for (i in seq_len(k_time - 1L)) {
      for (j in (i + 1L):k_time) {
        d_vec <- Y[, j] - Y[, i]
        tt <- stats::t.test(d_vec)
        diff_m <- mean(d_vec)
        t_pl <- diff_m / se_pool
        p_pl <- 2 * stats::pt(-abs(t_pl), df_err_w)
        rows_t[[length(rows_t) + 1L]] <- data.frame(
          Contrast = paste0(t_lvls[j], " - ", t_lvls[i]),
          Mean_Diff = round(diff_m, 4),
          Paired_SE = round(stats::sd(d_vec) / sqrt(N_subj), 4),
          Paired_t = round(as.numeric(tt$statistic), 3),
          Paired_P_Bonf = fmt_p(min(1, n_pairs_t * tt$p.value)),
          Pooled_RM_SE = round(se_pool, 4),
          Pooled_t = round(t_pl, 3),
          Pooled_P_Bonf = fmt_p(min(1, n_pairs_t * p_pl)),
          stringsAsFactors = FALSE
        )
      }
    }
    simple_time_df <- do.call(rbind, rows_t)
  } else {
    g_lvls <- levels(grp_vec)
    ## (a) Time | Group
    rows_tg <- list()
    for (g in g_lvls) {
      Yg <- Y[grp_vec == g, , drop = FALSE]
      ng <- nrow(Yg)
      se_w_g <- sqrt(2 * ms_err_w / ng)
      for (i in seq_len(k_time - 1L)) {
        for (j in (i + 1L):k_time) {
          change <- Yg[, j] - Yg[, i]
          dm_v <- mean(change)
          paired_se <- stats::sd(change) / sqrt(ng)
          paired_p <- if (paired_se > 0) 2 * stats::pt(-abs(dm_v / paired_se), ng - 1L) else NA_real_
          tv <- dm_v / se_w_g
          pv <- 2 * stats::pt(-abs(tv), df_err_w)
          rows_tg[[length(rows_tg) + 1L]] <- data.frame(
            Group = g,
            Time_Contrast = paste0(t_lvls[j], " - ", t_lvls[i]),
            Mean_Diff = round(dm_v, 4),
            Paired_SE = paired_se,
            Paired_P_Bonf = fmt_p(min(1, n_pairs_t * paired_p)),
            Pooled_SE = round(se_w_g, 4),
            t_value = round(tv, 3),
            df = df_err_w,
            Raw_P = fmt_p(pv),
            Bonferroni_P = fmt_p(min(1, n_pairs_t * pv)),
            stringsAsFactors = FALSE
          )
        }
      }
    }
    simple_time_df <- do.call(rbind, rows_tg)

    ## (b) Group | Time
    rows_gt <- list()
    var_cell_pool <- (ms_err_b + (k_time - 1) * ms_err_w) / k_time
    df_sat <- (ms_err_b + (k_time - 1) * ms_err_w)^2 /
      ((ms_err_b^2 / df_err_b) + (((k_time - 1) * ms_err_w)^2 / df_err_w))
    for (j in seq_len(k_time)) {
      if (length(g_lvls) == 2L) {
        y1 <- Y[grp_vec == g_lvls[1], j]; y2 <- Y[grp_vec == g_lvls[2], j]
        se_sat <- sqrt(var_cell_pool * (1 / length(y1) + 1 / length(y2)))
        diff_g <- mean(y1) - mean(y2)
        tv_sat <- diff_g / se_sat
        p_sat  <- 2 * stats::pt(-abs(tv_sat), df_sat)
        ci_sat <- diff_g + stats::qt(c(0.025, 0.975), df_sat) * se_sat
        tt_j   <- stats::t.test(y1, y2, var.equal = TRUE)
        rows_gt[[length(rows_gt) + 1L]] <- data.frame(
          Time = t_lvls[j],
          Comparison = paste0(g_lvls[1], " - ", g_lvls[2]),
          Mean_Diff = round(diff_g, 4),
          Satterthwaite_SE = round(se_sat, 4),
          df_Sat = round(df_sat, 2),
          CI_95_Sat = sprintf("[%.3f, %.3f]", ci_sat[1], ci_sat[2]),
          Pooled_P = fmt_p(p_sat),
          CrossSectional_t = round(as.numeric(tt_j$statistic), 3),
          CrossSectional_P = fmt_p(tt_j$p.value),
          Bonferroni_P = fmt_p(min(1, k_time * tt_j$p.value)),
          stringsAsFactors = FALSE
        )
      } else {
        av_j <- stats::anova(stats::lm(Y[, j] ~ grp_vec))
        rows_gt[[length(rows_gt) + 1L]] <- data.frame(
          Time = t_lvls[j],
          Comparison = paste0("总体 ", between, " 检验"),
          Mean_Diff = NA_real_,
          Satterthwaite_SE = NA_real_,
          df_Sat = av_j[1, "Df"],
          CI_95_Sat = sprintf("F=%.3f", av_j[1, "F value"]),
          Pooled_P = NA_character_,
          CrossSectional_t = round(av_j[1, "F value"], 3),
          CrossSectional_P = fmt_p(av_j[1, "Pr(>F)"]),
          Bonferroni_P = fmt_p(min(1, k_time * av_j[1, "Pr(>F)"])),
          stringsAsFactors = FALSE
        )
      }
    }
    simple_group_df <- do.call(rbind, rows_gt)
  }

  ## 4. Plots
  plots <- list()
  plots$hw4_rm <- exam_plot(function() {
    if (is.null(between)) {
      graphics::par(mfrow = c(1, 2), mar = c(4.3, 4.4, 2.5, 1.1), las = 1,
                    tcl = -0.3, mgp = c(2.4, 0.65, 0), cex = 0.88, bg = .toolkit_palette$bg)
      graphics::plot(NA, xlim = c(0.8, k_time + 0.2), ylim = range(Y), xaxt = "n",
                     xlab = "测量时点", ylab = dv_nm, main = sprintf("(a) 单组个体轨迹与均值±SD (N=%d)", N_subj))
      graphics::axis(1, at = seq_len(k_time), labels = t_lvls)
      for (r in seq_len(N_subj)) {
        graphics::lines(seq_len(k_time), Y[r, ], col = grDevices::rgb(0.42, 0.42, 0.42, 0.36), lwd = 1.0, type = "b", pch = 19, cex = 0.45)
      }
      mt <- colMeans(Y); sdt <- apply(Y, 2, stats::sd)
      graphics::lines(seq_len(k_time), mt, col = .toolkit_palette$blue, lwd = 2.8)
      graphics::arrows(seq_len(k_time), mt - sdt, seq_len(k_time), mt + sdt, angle = 90, code = 3, length = 0.06, col = .toolkit_palette$blue, lwd = 1.6)
      graphics::points(seq_len(k_time), mt, pch = 19, col = .toolkit_palette$blue, cex = 1.3)

      ## Difference boxplots (first 3 pairs max)
      pairs_list <- list(); pair_nms <- character(0)
      for (i in seq_len(k_time - 1L)) for (j in (i + 1L):k_time) {
        pairs_list[[length(pairs_list) + 1L]] <- Y[, i] - Y[, j]
        pair_nms <- c(pair_nms, paste0(t_lvls[i], "-", t_lvls[j]))
      }
      show_idx <- seq_len(min(length(pairs_list), 6L))
      d_mat <- do.call(cbind, pairs_list[show_idx])
      colnames(d_mat) <- pair_nms[show_idx]
      graphics::boxplot(d_mat, col = "#D8E6F2", border = .toolkit_palette$blue,
                        ylab = "同一对象在两个时点的测量差值",
                        main = if (k_time == 2) "两时点的配对差值" else sprintf("(b) 差值方差对比 (Mauchly %s)", p_phrase(p_mauchly)))
      graphics::abline(h = 0, lty = 3, col = "grey50")
    } else {
      graphics::par(mar = c(4.3, 4.4, 2.6, 1.2), las = 1, tcl = -0.3,
                    mgp = c(2.4, 0.65, 0), cex = 0.92, bg = .toolkit_palette$bg)
      g_lvls <- levels(grp_vec)
      pal <- c(.toolkit_palette$blue, .toolkit_palette$amber, .toolkit_palette$teal,
               .toolkit_palette$red, "#6B5B95")[seq_along(g_lvls)]
      yr <- range(c(desc_df$Mean - desc_df$SE, desc_df$Mean + desc_df$SE))
      yr <- yr + c(-0.12, 0.16) * max(1e-4, diff(yr))
      int_row <- rm_aov_df[grepl(":", rm_aov_df$Effect), , drop = FALSE]
      int_p_str <- if (nrow(int_row) == 1L) p_phrase(int_row[[p_col]]) else "不可估计"
      graphics::plot(NA, xlim = c(0.8, k_time + 0.2), ylim = yr, xaxt = "n",
                     xlab = "测量时点", ylab = paste0(dv_nm, " (均值 ± SE)"),
                     main = sprintf("多组重复测量轨迹图 (交互项 %s %s)", if (sph_needed) "GG" else "", int_p_str))
      graphics::axis(1, at = seq_len(k_time), labels = t_lvls)
      for (gi in seq_along(g_lvls)) {
        sub <- desc_df[desc_df$Group == g_lvls[gi], , drop = FALSE]
        xs <- seq_len(k_time) + (gi - (length(g_lvls) + 1) / 2) * 0.04
        graphics::lines(xs, sub$Mean, col = pal[gi], lwd = 2.5)
        graphics::arrows(xs, sub$Mean - sub$SE, xs, sub$Mean + sub$SE, angle = 90, code = 3, length = 0.05, col = pal[gi], lwd = 1.6)
        graphics::points(xs, sub$Mean, pch = 18 + (gi %% 2), col = pal[gi], cex = 1.25)
      }
      graphics::legend("topleft", legend = paste0(g_lvls, " (n=", table(grp_vec)[g_lvls], ")"),
                       col = pal, lwd = 2.5, pch = 19, bty = "n", cex = 0.84)
    }
  }, width = if (is.null(between)) 10.2 else 7.6, height = 4.4)

  # 长表中同一对象可占多行，样本量按不同编号计算。
  subject <- exam_subject(data)
  count_subjects <- function(n) {
    if (subject == "记录") return(sprintf("%d 个观测对象", n))
    exam_count(n, subject)
  }
  included <- count_subjects(N_subj)
  time_list <- paste(t_lvls, collapse = "、")
  notes <- if (length(excluded_ids)) {
    removed <- if (subject %in% c("患者", "学生", "受访者", "受试者")) {
      paste(length(excluded_ids), "人")
    } else count_subjects(length(excluded_ids))
    sprintf("原有 %s，因部分时点记录缺失排除 %s，最终纳入分析的 %s 均具有全部 %d 个时点（%s）的完整测量值。",
            count_subjects(n_original), removed, included, k_time, time_list)
  } else {
    sprintf("共纳入 %s，均具有全部 %d 个时点（%s）的完整测量值。", included, k_time, time_list)
  }
  sph <- if (k_time == 2L) {
    "由于仅有 2 个测量时点，只存在 1 组配对差值，天然满足球形假定，无需球形检验或自由度校正。"
  } else {
    sprintf("Mauchly 球形检验结果为 W = %.4f，%s，%s。", W_mauchly, p_phrase(p_mauchly),
      if (sph_needed) {
        sprintf("违背球形假定，因此对时间主效应及组别与时间交互项采用 Greenhouse-Geisser（GG）自由度校正（校正系数 ε = %.4f），该校正不作用于受试者间组别主效应", eps_gg)
      } else {
        "未见明显违背球形假定，各受试者内效应采用未校正自由度结果"
      })
  }
  effects <- .unbt(rm_aov_df$Effect)
  within_f_text <- function(index) {
    row <- rm_aov_df[index, ]
    f_str <- if (sph_needed) {
      sprintf("F(%.2f, %.2f) = %.3f", row$Df * eps_gg, df_err_w * eps_gg, row$F_value)
    } else {
      sprintf("F(%d, %d) = %.3f", as.integer(row$Df), as.integer(df_err_w), row$F_value)
    }
    list(f = f_str, p_txt = p_phrase(row[[p_col]]), p = .p_val(row[[p_col]]), eta2 = row$Partial_Eta2)
  }
  notes <- c(notes, sph)
  time_info <- within_f_text(effects == within_nm)
  paired <- simple_time_df
  paired_label <- ifelse(paired$Paired_P_Bonf == "NA", "差值无变异，无法检验", p_phrase(paired$Paired_P_Bonf))
  contrast_col <- if (is.null(between)) paired$Contrast else paired$Time_Contrast
  changes <- vapply(seq_len(nrow(paired)), function(idx) {
    tp <- .split_pair(contrast_col[idx], t_lvls)
    if (is.null(between)) {
      sprintf("与 %s 相比，%s 平均变化 %+.3f（%s）", tp[2], tp[1], paired$Mean_Diff[idx], paired_label[idx])
    } else {
      sprintf("在%s内，%s 与 %s 相比平均变化 %+.3f（%s）",
              .space_before_label(.grp_label(paired$Group[idx])), tp[1], tp[2], paired$Mean_Diff[idx], paired_label[idx])
    }
  }, character(1))
  change_note <- paste0(if (is.null(between)) "各时点两两比较采用配对 t 检验，并按比较次数作 Bonferroni 多重校正。" else "各组内两两时点采用配对 t 检验，并按比较次数作 Bonferroni 多重校正。",
                        paste(changes, collapse = "。"), "。")
  if (is.null(between)) {
    notes <- c(notes,
      sprintf("时间主效应检验结果为 %s，%s，偏 η²（效应量）= %.4f，%s。",
              time_info$f, time_info$p_txt, time_info$eta2,
              if (time_info$p < .05) "不同时点的总体均值存在统计学差异" else "不同时点的总体均值差异无统计学意义"),
      change_note)
  } else {
    group_row <- rm_aov_df[effects == between, ]
    int_info <- within_f_text(grepl(":", effects))
    significant <- int_info$p < .05
    p_grp <- .p_val(group_row$P_uncorr)
    notes <- c(notes,
      sprintf("组别与时间的交互作用检验结果为 %s，%s，偏 η²（效应量）= %.4f，%s。",
              int_info$f, int_info$p_txt, int_info$eta2,
              if (significant) "交互作用有统计学意义，说明各组随时间的变化趋势不同，主效应不宜孤立解读，应分层检验各组内的时间变化和各时点的组间差异" else "交互作用无统计学意义，说明各组随时间的变化趋势基本平行，可直接解释时间主效应与组别主效应"),
      sprintf("就主效应而言，时间主效应为 %s，%s，偏 η² = %.4f，%s。组别主效应为 F(%d, %d) = %.3f，%s，偏 η² = %.4f，%s。",
              time_info$f, time_info$p_txt, time_info$eta2,
              if (time_info$p < .05) "总体均值随时间变化有统计学意义" else "时间主效应无统计学意义",
              group_row$Df, df_err_b, group_row$F_value, p_phrase(group_row$P_uncorr), group_row$Partial_Eta2,
              if (p_grp < .05) "跨时点合并后的整体均值在各组间存在统计学差异" else "跨时点合并后的整体均值在各组间差异无统计学意义"))
    if (significant) {
      a <- simple_group_df
      g_lvls <- levels(grp_vec)
      details <- if (g_count == 2L) {
        vapply(seq_len(nrow(a)), function(idx) {
          sprintf("在 %s 时点，%s，均值差（%s）为 %+.3f（校正后 %s），%s",
                  a$Time[idx], .cmp_phrase(g_lvls[1], g_lvls[2], a$Mean_Diff[idx]),
                  a$Comparison[idx], a$Mean_Diff[idx], p_phrase(a$Bonferroni_P[idx]),
                  if (.p_val(a$Bonferroni_P[idx]) < .05) "差异有统计学意义" else "差异无统计学意义")
        }, character(1))
      } else {
        vapply(seq_len(nrow(a)), function(idx) {
          sprintf("在 %s 时点，多组间横断面比较 F = %.3f（校正后 %s），%s",
                  a$Time[idx], a$CrossSectional_t[idx], p_phrase(a$Bonferroni_P[idx]),
                  if (.p_val(a$Bonferroni_P[idx]) < .05) "组间差异有统计学意义" else "组间差异无统计学意义")
        }, character(1))
      }
      notes <- c(notes, change_note,
        paste0("各时点分别作横断面组间比较，并按时点数作 Bonferroni 多重校正。", paste(details, collapse = "。"), "。"))
    }
  }
  report_text <- paste(notes, collapse = "\n\n")

  new_exam_res(
    module = "hw4_rm_anova",
    title = sprintf("重复测量方差分析（%s，%d 个时点）", ifelse(is.null(between), "单组设计", paste0("按 ", between, " 分组的混合设计")), k_time),
    call_code = .build_rm_code(data_name, id, dv, within, between, wide_cols),
    tables = list(
      descriptive_stats = desc_df,
      不完整受试者 = if (length(excluded_ids)) data.frame(编号 = excluded_ids),
      sphericity_test = sphericity_df,
      rm_anova_table = rm_aov_df,
      simple_effects_time_by_group = simple_time_df,
      simple_effects_group_by_time = simple_group_df
    ),
    plots = plots,
    report_text = report_text,
    meta = list(use_gg = sph_needed, epsilon_gg = eps_gg, n = N_subj, included = included, excluded = excluded_ids),
    models = list(aov = mod_rm, mlm = fit_mlm)
  )
}
