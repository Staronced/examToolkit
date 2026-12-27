## ======================================================================
## 02_hw2_diag.R — Lecture 2: Regression Diagnostics, Influence & Remedies
## ======================================================================

.build_hw2_code <- function(data_name, fml_str, exclude_rows, robust_type, ridge_vars = NULL) {
  lines <- c(
    if (length(exclude_rows) > 0) {
      sprintf("dat_use <- %s[-c(%s), ]", data_name, paste(exclude_rows, collapse = ", "))
    } else {
      sprintf("dat_use <- %s", data_name)
    },
    sprintf("fit <- lm(%s, data = dat_use)", fml_str),
    "dat_use <- model.frame(fit)",
    "par(mfrow = c(2, 2)); plot(fit, which = c(1, 2, 3, 5), id.n = 3)",
    "diag_tbl <- data.frame(resid = resid(fit), rstd = rstandard(fit), rstu = rstudent(fit), hat = hatvalues(fit), cook = cooks.distance(fit))",
    "shapiro.test(resid(fit)); car::ncvTest(fit); lmtest::bptest(fit)",
    "lmtest::dwtest(fit, alternative = 'two.sided'); lmtest::resettest(fit, power = 2:3); car::outlierTest(fit)",
    "if (length(attr(terms(fit), 'term.labels')) > 1L) car::vif(fit)",
    sprintf("lmtest::coeftest(fit, vcov = sandwich::vcovHC(fit, type = '%s'))", robust_type),
    if (length(ridge_vars) >= 3L) c(
      "## 岭回归：先标准化，再在 λ = 0, 0.5, ..., 100 上找 GCV 最小值（同课件第二讲）",
      sprintf("ds <- as.data.frame(scale(dat_use[, c(%s)]))", paste0("\"", ridge_vars, "\"", collapse = ", ")),
      sprintf("rg <- MASS::lm.ridge(%s ~ . - 1, data = ds, lambda = seq(0, 100, by = 0.5))", bt(ridge_vars[1])),
      "rg$lambda[which.min(rg$GCV)]   # GCV 最优 λ",
      "rg$kHKB; rg$kLW                # HKB / L-W 估计（参考）",
      "coef(rg)[which.min(rg$GCV), ]  # 最优 λ 下的标准化系数",
      "matplot(rg$lambda, coef(rg), type = 'l', lty = 1, xlab = 'lambda', ylab = '标准化系数'); abline(v = rg$lambda[which.min(rg$GCV)], lty = 2)"
    )
  )
  paste(lines, collapse = "\n")
}

.extract_vif_df <- function(fit) {
  terms_lbl <- attr(stats::terms(fit), "term.labels")
  if (length(terms_lbl) < 2L) return(NULL)
  v <- tryCatch(car::vif(fit), error = function(e) NULL)
  if (is.null(v)) return(NULL)
  if (is.matrix(v)) {
    df_out <- data.frame(
      Variable = rownames(v),
      Df = v[, "Df"],
      VIF_or_GVIF = round(v[, "GVIF"], 4),
      Adj_GVIF_Sq = round(v[, "GVIF^(1/(2*Df))"]^2, 4),
      Tolerance = round(1 / (v[, "GVIF^(1/(2*Df))"]^2), 4),
      stringsAsFactors = FALSE,
      row.names = NULL
    )
    eff_vif <- df_out$Adj_GVIF_Sq
  } else {
    df_out <- data.frame(
      Variable = names(v),
      Df = 1L,
      VIF_or_GVIF = round(as.numeric(v), 4),
      Adj_GVIF_Sq = round(as.numeric(v), 4),
      Tolerance = round(1 / as.numeric(v), 4),
      stringsAsFactors = FALSE
    )
    eff_vif <- df_out$VIF_or_GVIF
  }
  df_out$Status <- ifelse(eff_vif >= 10, "严重共线性 (>=10)",
                          ifelse(eff_vif >= 5, "中度共线性 (5~10)", "可接受 (<5)"))
  df_out
}

#' Run Lecture 2 Regression Diagnostics & Influence Toolkit
#'
#' @param data data.frame (optional if \code{model} is supplied)
#' @param y character outcome column (used when \code{model} is NULL)
#' @param x character vector predictors (used when \code{model} is NULL)
#' @param model optional fitted \code{lm} object
#' @param id_col optional ID column name in \code{data}
#' @param exclude_rows optional integer vector of row indices to exclude before fitting
#' @param top_k integer number of top Cook's D observations to highlight
#' @param robust_type character type passed to \code{sandwich::vcovHC} (default "HC3")
#' @param data_name label used in reproducible R code output
#' @return object of class \code{exam_res}
run_hw2 <- function(data = NULL, y = NULL, x = NULL, model = NULL,
                    id_col = NULL, exclude_rows = NULL, top_k = 10L,
                    robust_type = "HC3",
                    data_name = "df") {
  if (!requireNamespace("car", quietly = TRUE) ||
      !requireNamespace("lmtest", quietly = TRUE) ||
      !requireNamespace("sandwich", quietly = TRUE) ||
      !requireNamespace("MASS", quietly = TRUE)) {
    stop("运行回归诊断需要安装 car、lmtest、sandwich 和 MASS 包。")
  }

  if (is.null(model)) {
    if (is.null(data) || is.null(y) || is.null(x)) {
      stop("请提供已拟合的线性回归模型，或同时指定数据框、因变量和自变量。")
    }
    vars <- unique(c(y, x))
    if (!all(vars %in% names(data))) stop("请检查因变量和自变量列名，所选列须在数据中。")
    if (length(exclude_rows) && !all(exclude_rows %in% seq_len(nrow(data)))) stop("排除行号不在数据范围内。")
    df_all <- data
    df_all$.__orig_row__ <- seq_len(nrow(df_all))
    if (!is.null(exclude_rows) && length(exclude_rows) > 0) {
      keep <- setdiff(seq_len(nrow(df_all)), as.integer(exclude_rows))
      df_all <- df_all[keep, , drop = FALSE]
    }
    cc <- stats::complete.cases(df_all[, vars, drop = FALSE])
    df_use <- df_all[cc, , drop = FALSE]
    df_use <- .regression_frame(df_use, y, x)
    fml <- make_formula(y, bt(x))
    fit <- stats::lm(fml, data = df_use)
    orig_rows <- df_use$.__orig_row__
    obs_ids <- if (!is.null(id_col) && id_col %in% names(df_use)) as.character(df_use[[id_col]]) else as.character(orig_rows)
  } else {
    fit <- model
    if (!inherits(fit, "lm") || !length(attr(stats::terms(fit), "term.labels"))) {
      stop("请提供至少含一个自变量的线性回归模型。")
    }
    ## na.exclude 会向拟合值和残差补回缺失行，诊断只使用实际入模行。
    omitted <- fit$na.action
    if (inherits(omitted, "exclude")) class(fit$na.action) <- "omit"
    mf <- stats::model.frame(fit)
    orig_rows <- setdiff(seq_len(nrow(mf) + length(omitted)), as.integer(omitted))
    df_use <- mf
    if (!is.null(data) && nrow(data) == nrow(mf) + length(omitted)) df_use <- data[orig_rows, , drop = FALSE]
    if (!is.null(data) && nrow(data) == nrow(mf)) df_use <- data
    y <- names(mf)[1]
    x <- attr(stats::terms(fit), "term.labels")
    obs_ids <- if (!is.null(id_col) && id_col %in% names(df_use)) as.character(df_use[[id_col]]) else rownames(mf)
  }

  .regression_check(fit, 3L)
  if (length(top_k) != 1 || !is.finite(top_k) || top_k < 1 || top_k != as.integer(top_k)) stop("top_k 应为正整数。")
  sm <- summary(fit)
  n <- stats::nobs(fit)
  p_param <- length(stats::coef(fit))
  df_res <- stats::df.residual(fit)


  ## 1. Observation-level diagnostics
  res_raw <- as.numeric(stats::resid(fit))
  fit_val <- as.numeric(stats::fitted(fit))
  r_std   <- suppressWarnings(as.numeric(stats::rstandard(fit)))
  r_stu   <- suppressWarnings(as.numeric(stats::rstudent(fit)))
  hat_v   <- as.numeric(stats::hatvalues(fit))
  cook_v  <- suppressWarnings(as.numeric(stats::cooks.distance(fit)))
  dff_v   <- suppressWarnings(as.numeric(stats::dffits(fit)))

  lev_cut2 <- 2 * p_param / n
  lev_cut3 <- 3 * p_param / n
  cook_cut <- 4 / df_res
  dff_cut  <- 2 * sqrt(p_param / n)

  unit_hat <- hat_v >= 1 - 1e-10
  r_stu[unit_hat] <- r_std[unit_hat] <- cook_v[unit_hat] <- dff_v[unit_hat] <- NA_real_
  flag_dff <- !is.na(dff_v) & abs(dff_v) > dff_cut
  flag_out  <- !is.na(r_stu) & abs(r_stu) > 2
  flag_out3 <- !is.na(r_stu) & abs(r_stu) > 3
  flag_lev  <- !is.na(hat_v) & hat_v > lev_cut2
  flag_cook <- !is.na(cook_v) & cook_v > cook_cut

  make_flag_lbl <- function(o2, o3, lv, ck, dff, unit) {
    tags <- character(0)
    if (o3) tags <- c(tags, "|t|>3(强异常)") else if (o2) tags <- c(tags, "|t|>2(异常)")
    if (lv) tags <- c(tags, "高杠杆")
    if (ck) tags <- c(tags, "Cook 距离超线")
    if (dff) tags <- c(tags, "DFFITS 超线")
    if (unit) tags <- c(tags, "杠杆值为 1，删点诊断不可估")
    if (length(tags) == 0) "正常" else paste(tags, collapse = "+")
  }
  flag_lbl <- vapply(seq_len(n), function(i) make_flag_lbl(flag_out[i], flag_out3[i], flag_lev[i], flag_cook[i], flag_dff[i], unit_hat[i]), character(1))

  obs_diag <- data.frame(
    Row_Idx   = orig_rows,
    Obs_ID    = obs_ids,
    Y_obs     = round(stats::model.response(stats::model.frame(fit)), 4),
    Fitted    = round(fit_val, 4),
    Residual  = round(res_raw, 4),
    Std_Resid = round(r_std, 4),
    Rstudent  = round(r_stu, 4),
    Leverage  = round(hat_v, 5),
    Cooks_D   = round(cook_v, 5),
    DFFITS    = round(dff_v, 4),
    Flag_Rstudent = flag_out,
    Flag_Leverage = flag_lev,
    Flag_Cook     = flag_cook,
    Flag_DFFITS   = flag_dff,
    Diagnosis     = flag_lbl,
    stringsAsFactors = FALSE
  )

  thresholds_df <- data.frame(
    Metric = c("外学生化残差 |rstudent|", "外学生化残差(严格)", "杠杆值 h_ii (2(p+1)/n)", "杠杆值 h_ii (3(p+1)/n)", "Cook距离 D_i (4/(n-p-1))", "|DFFITS|"),
    Formula_Ref = c("|t_i| > 2", "|t_i| > 3", "2*(p+1)/n", "3*(p+1)/n", "4 / (n - p - 1)", "2*sqrt((p+1)/n)"),
    Cutoff = round(c(2, 3, lev_cut2, lev_cut3, cook_cut, dff_cut), 5),
    Exceed_Count = c(
      sum(flag_out, na.rm = TRUE),
      sum(flag_out3, na.rm = TRUE),
      sum(flag_lev, na.rm = TRUE),
      sum(hat_v > lev_cut3, na.rm = TRUE),
      sum(flag_cook, na.rm = TRUE),
      sum(abs(dff_v) > dff_cut, na.rm = TRUE)
    ),
    stringsAsFactors = FALSE
  )

  flagged_points <- obs_diag[obs_diag$Diagnosis != "正常", , drop = FALSE]
  flagged_points <- flagged_points[order(-flagged_points$Cooks_D), , drop = FALSE]
  top_influential <- utils::head(obs_diag[order(-obs_diag$Cooks_D), , drop = FALSE], top_k)

  ## 2. Assumption tests
  sw_res <- if (n <= 5000) tryCatch(stats::shapiro.test(res_raw), error = function(e) NULL) else NULL
  ncv_res <- tryCatch(car::ncvTest(fit), error = function(e) NULL)
  bp_res  <- tryCatch(lmtest::bptest(fit), error = function(e) NULL)
  ## lmtest::dwtest gives a deterministic (exact/Pan) P value; car::durbinWatsonTest
  ## uses a bootstrap P that changes between runs and can flip the verdict near 0.05.
  dw_res  <- tryCatch({
    dwt <- lmtest::dwtest(fit, alternative = "two.sided")
    r1 <- stats::acf(stats::residuals(fit), lag.max = 1, plot = FALSE)$acf[2]
    list(dw = as.numeric(dwt$statistic), r = r1, p = dwt$p.value)
  }, error = function(e) NULL)
  ## 纯单因子模型的拟合值幂次落在原设计空间，RESET 没有新增自由度。
  design <- stats::model.matrix(fit)
  new_rank <- qr(cbind(design, fit_val^2, fit_val^3))$rank
  rst_res <- if (new_rank == fit$rank + 2L && stats::sd(fit_val) > 1e-10 * stats::sd(res_raw)) {
    tryCatch(lmtest::resettest(fit, power = 2:3, type = "fitted"), error = function(e) NULL)
  }
  ot_res  <- tryCatch(car::outlierTest(fit), error = function(e) NULL)

  test_rows <- list()
  add_test <- function(item, method, stat, pval) {
    pval <- if (length(pval)) min(1, as.numeric(pval)) else NA_real_
    verdict <- if (!is.finite(pval)) "无法计算" else if (pval < .05) "有偏离提示" else "未发现充分的偏离证据"
    test_rows[[length(test_rows) + 1L]] <<- data.frame(
      Assumption = item,
      Test = method,
      Statistic = stat,
      P_value = pval,
      P_fmt = fmt_p(pval),
      Verdict = verdict,
      stringsAsFactors = FALSE
    )
  }

  if (!is.null(rst_res)) {
    add_test("线性假定 (Linearity)", "Ramsey RESET (power=2:3)",
             sprintf("F = %.3f", as.numeric(rst_res$statistic)), rst_res$p.value)
  }
  if (!is.null(sw_res)) {
    add_test("正态性 (Normality)", "Shapiro-Wilk 检验",
             sprintf("W = %.4f", as.numeric(sw_res$statistic)), sw_res$p.value)
  }
  if (!is.null(ncv_res)) {
    add_test("方差齐性 (Homoscedasticity)", "NCV 检验 (car::ncvTest)",
             sprintf("Chi2 = %.3f", ncv_res$ChiSquare), ncv_res$p)
  }
  if (!is.null(bp_res)) {
    add_test("方差齐性 (备选检验)", "Breusch-Pagan (lmtest::bptest)",
             sprintf("BP = %.3f", as.numeric(bp_res$statistic)), bp_res$p.value)
  }
  if (!is.null(dw_res)) {
    add_test("独立性 (Independence)", "Durbin-Watson 检验",
             sprintf("DW = %.4f (一阶相关系数为 %.3f)", dw_res$dw, dw_res$r), dw_res$p)
  }
  if (!is.null(ot_res)) {
    max_nm <- names(ot_res$rstudent)[1]
    add_test("极值异常点 (Bonferroni)", "car::outlierTest 最大|t|",
             sprintf("第 %s 行 t = %.3f", max_nm, ot_res$rstudent[1]),
             ot_res$bonf.p[1])
  }
  tests_df <- do.call(rbind, test_rows)
  rownames(tests_df) <- NULL

  ## 3. Collinearity (VIF + Condition number)
  vif_df <- .extract_vif_df(fit)
  mm_num <- stats::model.frame(fit)[, -1, drop = FALSE]
  num_preds <- names(mm_num)[vapply(mm_num, is.numeric, logical(1))]
  cond_num <- NA_real_
  if (length(num_preds) >= 2L) {
    ev <- eigen(stats::cor(mm_num[, num_preds, drop = FALSE]), symmetric = TRUE, only.values = TRUE)$values
    if (min(ev) > 1e-12) cond_num <- sqrt(max(ev) / min(ev))
  }

  ## 4. Sensitivity analysis (excluding top influential Cook points)
  ord_cook <- order(-cook_v)
  cand_pos <- which(cook_v > cook_cut)
  cand_pos <- cand_pos[order(-cook_v[cand_pos])]
  if (!length(cand_pos)) cand_pos <- utils::head(ord_cook[is.finite(cook_v[ord_cook])], 1L)
  cand_pos <- utils::head(cand_pos, 3L)

  base_cf <- stats::coef(fit)
  base_p  <- summary(fit)$coefficients[, "Pr(>|t|)"]
  sens_rows <- list(data.frame(
    Scenario = "完整样本 (Full)",
    N_used = n,
    R2 = round(sm$r.squared, 4),
    Residual_SD = round(sm$sigma, 4),
    Max_Beta_Pct_Change = 0,
    Sig_Flip_Vars = "基准模型",
    stringsAsFactors = FALSE
  ))

  sensitivity_details <- list()
  skipped <- character()
  eval_drop <- function(drop_pos, label) {
    fit_d <- tryCatch(stats::lm(stats::formula(fit), data = df_use[-drop_pos, , drop = FALSE]), error = function(e) NULL)
    if (is.null(fit_d) || anyNA(stats::coef(fit_d)) || stats::df.residual(fit_d) < 1L ||
        !identical(names(stats::coef(fit_d)), names(base_cf))) {
      skipped <<- c(skipped, label)
      return(NULL)
    }
    sm_d <- summary(fit_d)
    cf_d <- stats::coef(fit_d)
    p_d  <- sm_d$coefficients[, "Pr(>|t|)"]
    non_int <- setdiff(intersect(names(base_cf), names(cf_d)), "(Intercept)")
    pcts <- if (length(non_int) > 0) {
      abs((cf_d[non_int] - base_cf[non_int]) / ifelse(abs(base_cf[non_int]) < 1e-12, NA, base_cf[non_int])) * 100
    } else 0
    flips <- non_int[which((base_p[non_int] < 0.05) != (p_d[non_int] < 0.05))]
    interval <- stats::confint(fit_d)
    sensitivity_details[[label]] <<- data.frame(
      情景 = label, 变量 = non_int, 原系数 = base_cf[non_int], 删后系数 = cf_d[non_int],
      删后下限 = interval[non_int, 1], 删后上限 = interval[non_int, 2],
      原P = base_p[non_int], 删后P = p_d[non_int],
      方向改变 = base_cf[non_int] * cf_d[non_int] < 0 &
        abs(base_cf[non_int]) > 1e-12 & abs(cf_d[non_int]) > 1e-12,
      row.names = NULL)

    data.frame(
      Scenario = label,
      N_used = stats::nobs(fit_d),
      R2 = round(sm_d$r.squared, 4),
      Residual_SD = round(sm_d$sigma, 4),
      Max_Beta_Pct_Change = if (any(is.finite(pcts))) round(max(pcts, na.rm = TRUE), 2) else NA_real_,
      Sig_Flip_Vars = if (length(flips) > 0) paste(flips, collapse = ", ") else "无(显著性未反转)",
      stringsAsFactors = FALSE
    )
  }

  for (pos in cand_pos) {
    lbl <- sprintf("剔除第 %s 行（编号 %s，Cook 距离 %.4f）", orig_rows[pos], obs_ids[pos], cook_v[pos])
    sens_rows[[length(sens_rows) + 1L]] <- eval_drop(pos, lbl)
  }
  all_cook_pos <- which(flag_cook)
  if (length(all_cook_pos) >= 2L && length(all_cook_pos) <= 10L) {
    lbl_all <- sprintf("同时剔除全部 %d 个 Cook 距离超线点", length(all_cook_pos))
    sens_rows[[length(sens_rows) + 1L]] <- eval_drop(all_cook_pos, lbl_all)
  }
  sens_df <- do.call(rbind, sens_rows)
  detail <- do.call(rbind, sensitivity_details)
  if (!is.null(detail)) rownames(detail) <- NULL

  ## 5. Remedies: Robust HC3 vs OLS + WLS + Ridge
  vc_hc <- tryCatch(sandwich::vcovHC(fit, type = robust_type), error = function(e) NULL)
  ols_tbl <- tidy_lm_coefs(fit)
  hc_tbl <- if (!is.null(vc_hc) && all(is.finite(vc_hc)) && !any(unit_hat)) tidy_lm_coefs(fit, vcov_mat = vc_hc)
  robust_comp_df <- if (!is.null(hc_tbl)) {
    data.frame(
      Term = ols_tbl$Term,
      Estimate = ols_tbl$Estimate,
      OLS_SE = ols_tbl$SE,
      OLS_P = ols_tbl$P_fmt,
      HC_SE = hc_tbl$SE,
      HC_P = hc_tbl$P_fmt,
      SE_Ratio_HC_OLS = round(sqrt(diag(vc_hc)) / sm$coefficients[, 2], 3),
      HC_CI_low = hc_tbl$CI_low, HC_CI_high = hc_tbl$CI_high,
      stringsAsFactors = FALSE
    )
  } else ols_tbl

  ## WLS via |resid| ~ fitted
  wls_tbl <- tryCatch({
    sd_hat <- stats::fitted(stats::lm(abs(res_raw) ~ fit_val))
    if (all(is.finite(sd_hat) & sd_hat > 1e-6)) {
      fit_w <- stats::lm(stats::formula(fit), data = df_use, weights = 1 / (sd_hat^2))
      tidy_lm_coefs(fit_w)
    } else NULL
  }, error = function(e) NULL)

  ## Ridge regression when >= 2 numeric predictors
  ridge_df <- NULL
  ridge_obj <- NULL
  if (length(num_preds) >= 2L && length(num_preds) == length(x) && all(vapply(mm_num, is.numeric, logical(1)))) {
    ridge_obj <- tryCatch({
      ds <- as.data.frame(scale(df_use[, c(y, num_preds), drop = FALSE]))
      rfml <- make_formula(y, c("-1", bt(num_preds)))
      ## 与课件第二讲 / 作业 2 一致：步长 0.5（datasetB 上 GCV 最优 λ = 7.5，对应课件第 14 页）
      lam_seq <- seq(0, 100, by = 0.5)
      rg <- MASS::lm.ridge(rfml, data = ds, lambda = lam_seq)
      best_idx <- which.min(rg$GCV)
      best_lam <- rg$lambda[best_idx]
      ## coef(rg) returns coefficients on the original (here: standardized) scale;
      ## rg$coef is on lm.ridge's internal rescaling and does not equal the OLS beta at lambda = 0.
      b_mat <- as.matrix(stats::coef(rg))
      b_mat <- b_mat[, colnames(b_mat) != "", drop = FALSE]
      df_rg <- data.frame(
        Variable = colnames(b_mat),
        OLS_Std_Coef = round(as.numeric(b_mat[1, ]), 4),
        Ridge_Best_Std_Coef = round(as.numeric(b_mat[best_idx, ]), 4),
        Best_Lambda_GCV = best_lam,
        HKB_Lambda = round(rg$kHKB, 4),
        LW_Lambda = round(rg$kLW, 4),
        Pct_Shrink = round((b_mat[best_idx, ] - b_mat[1, ]) / ifelse(abs(b_mat[1, ]) < 1e-12, NA, b_mat[1, ]) * 100, 2),
        stringsAsFactors = FALSE
      )
      list(rg = rg, best_lam = best_lam, b_mat = b_mat, table = df_rg,
           at_upper = best_idx == length(lam_seq), at_zero = best_idx == 1L,
           grid = range(lam_seq), step = lam_seq[2] - lam_seq[1])
    }, error = function(e) NULL)
    if (!is.null(ridge_obj)) ridge_df <- ridge_obj$table
  }

  ## 6. Plots
  plots <- list()
  plots$diag_4panel <- exam_plot(function() {
    graphics::par(mfrow = c(2, 2), mar = c(4.2, 4.2, 2.3, 1.2),
                  las = 1, tcl = -0.3, mgp = c(2.2, 0.6, 0), cex = 0.88, bg = .toolkit_palette$bg)
    for (w in c(1L, 2L, 3L, 5L)) {
      plot(fit, which = w, id.n = 3, col = .toolkit_palette$blue, pch = 19, cex = 0.6)
    }
  }, width = 8.4, height = 7.0)

  plots$diag_influence <- exam_plot(function() {
    graphics::par(mar = c(4.3, 4.4, 2.5, 1.2), las = 1, tcl = -0.3,
                  mgp = c(2.3, 0.6, 0), cex = 0.92, bg = .toolkit_palette$bg)
    max_c <- max(cook_v, na.rm = TRUE)
    cex_d <- if (is.finite(max_c) && max_c > 0) 0.45 + 2.2 * sqrt(pmax(cook_v, 0) / max_c) else rep(0.8, n)
    col_d <- ifelse(flag_cook, .toolkit_palette$red, grDevices::rgb(0.35, 0.35, 0.35, 0.52))
    xlim_u <- max(hat_v, lev_cut3, na.rm = TRUE) * 1.15
    ylim_r <- range(c(r_stu, -3.5, 3.5), finite = TRUE)
    ylim_r <- ylim_r + c(-0.6, 0.8)
    graphics::plot(hat_v, r_stu, pch = 19, cex = cex_d, col = col_d,
                   xlim = c(0, xlim_u), ylim = ylim_r,
                   xlab = expression("杠杆值 " * h[ii]),
                   ylab = "外学生化残差 (rstudent)",
                   main = sprintf("强影响点诊断气泡图（红点为 Cook 距离 > %.4f）", cook_cut))
    graphics::abline(h = c(-3, -2, 0, 2, 3), lty = c(3, 2, 1, 2, 3),
                     col = c("grey55", "grey55", "grey75", "grey55", "grey55"))
    graphics::abline(v = c(lev_cut2, lev_cut3), lty = c(2, 3), col = "grey55")
    lbl_idx <- utils::head(order(-cook_v), max(3L, sum(flag_cook, na.rm = TRUE)))
    lbl_idx <- lbl_idx[seq_len(min(length(lbl_idx), 8L))]
    if (length(lbl_idx) > 0) {
      graphics::text(hat_v[lbl_idx], r_stu[lbl_idx], labels = obs_ids[lbl_idx],
                     pos = 3, cex = 0.82, col = .toolkit_palette$red, font = 2)
    }
    graphics::legend("topright",
                     legend = c(sprintf("Cook's D > %.4f (%d 个点)", cook_cut, sum(flag_cook, na.rm = TRUE)),
                                "其他观测"),
                     pt.cex = c(1.5, 0.8), pch = 19,
                     col = c(.toolkit_palette$red, grDevices::rgb(0.35, 0.35, 0.35, 0.55)),
                     bty = "n", cex = 0.82)
  }, width = 7.4, height = 5.2)

  if (!is.null(ridge_obj)) {
    plots$diag_ridge <- exam_plot(function() {
      graphics::par(mfrow = c(1, 2), mar = c(4.2, 4.3, 2.3, 1.0), las = 1,
                    tcl = -0.3, mgp = c(2.2, 0.6, 0), cex = 0.9, bg = .toolkit_palette$bg)
      rg <- ridge_obj$rg
      b_m <- ridge_obj$b_mat
      cols_p <- rep(c(.toolkit_palette$blue, .toolkit_palette$red, .toolkit_palette$teal,
                  .toolkit_palette$amber, "#6B5B95", "#88B04B"), length.out = ncol(b_m))
      graphics::matplot(rg$lambda, b_m, type = "l", lty = 1, lwd = 2, col = cols_p,
                        xlab = expression(lambda), ylab = "标准化岭回归系数",
                        main = "(a) 岭迹图 (Ridge Trace)")
      graphics::abline(h = 0, lty = 3, col = "grey50")
      graphics::abline(v = ridge_obj$best_lam, lty = 2, col = "grey30")
      graphics::legend("topright", colnames(b_m), col = cols_p, lty = 1, lwd = 2, bty = "n", cex = 0.78)
      rel_gcv <- 100 * (rg$GCV / min(rg$GCV) - 1)
      graphics::plot(rg$lambda, rel_gcv, type = "l", lwd = 2.2, col = .toolkit_palette$blue,
                     xlab = expression(lambda), ylab = "相对最小 GCV 增幅 (%)",
                     main = sprintf("(b) GCV 曲线 (最优 lambda = %g)", ridge_obj$best_lam))
      graphics::abline(v = ridge_obj$best_lam, lty = 2, col = "grey30")
      graphics::abline(h = 0, lty = 3, col = "grey50")
    }, width = 9.8, height = 4.0)
  }

  ## 7. Narrative Chinese diagnostic interpretation
  get_p <- function(pat) {
    idx <- grep(pat, tests_df$Test, fixed = TRUE)
    if (length(idx) > 0) tests_df$P_value[idx[1]] else NA_real_
  }
  p_rst <- get_p("RESET")
  p_sw  <- get_p("Shapiro")
  p_ncv <- get_p("NCV")
  p_dw  <- get_p("Durbin")

  p_bp <- get_p("Breusch")
  p_out <- get_p("outlierTest")
  rst_note <- if (!is.finite(p_rst)) {
    if (new_rank < fit$rank + 2L) {
      "在回归假定检验方面，模型设定检验（Ramsey RESET）因拟合值的二次与三次项未能提供两个独立方向而未作检验。"
    } else {
      "在回归假定检验方面，模型设定检验（Ramsey RESET）未能计算。"
    }
  } else {
    sprintf("在回归假定检验方面，模型设定检验（Ramsey RESET，F = %.3f，%s）%s。",
            as.numeric(rst_res$statistic), p_phrase(p_rst),
            if (p_rst < .05) "提示模型可能遗漏非线性项或交互项" else "未见明显的非线性或模型设定偏差")
  }
  sw_note <- if (!is.finite(p_sw)) {
    if (n > 5000L) {
      "残差正态性检验（Shapiro-Wilk）因样本量超过 5000 而省略，请结合正态 Q-Q 图判断。"
    } else {
      "残差正态性检验（Shapiro-Wilk）未能计算。"
    }
  } else {
    sprintf("残差正态性检验（Shapiro-Wilk，W = %.4f，%s）%s。",
            as.numeric(sw_res$statistic), p_phrase(p_sw),
            if (p_sw < .05) "提示残差偏离正态分布" else "未见残差明显偏离正态分布")
  }
  variance <- if (!is.finite(p_ncv) && !is.finite(p_bp)) {
    "残差方差齐性检验未能计算。"
  } else {
    tests <- c(
      if (is.finite(p_ncv)) sprintf("方差非恒定检验（NCV，卡方 = %.3f，%s）", ncv_res$ChiSquare, p_phrase(p_ncv)),
      if (is.finite(p_bp)) sprintf("Breusch-Pagan 检验（BP = %.3f，%s）", as.numeric(bp_res$statistic), p_phrase(p_bp))
    )
    signal <- c(p_ncv, p_bp) < .05
    decision <- if (isTRUE(xor(signal[1], signal[2]))) {
      "两项异方差检验的结论不一致，需结合残差图综合判断。"
    } else if (any(signal, na.rm = TRUE)) {
      "提示残差存在异方差。"
    } else {
      "未发现明显异方差。"
    }
    paste0(paste(tests, collapse = "和 "), "，", decision)
  }
  dw_note <- if (!is.finite(p_dw)) {
    "残差独立性检验（Durbin-Watson）未能计算。"
  } else {
    sprintf("残差独立性检验（Durbin-Watson，DW = %.4f，一阶自相关系数 r = %.3f，%s）%s，需注意该检验仅在观测按时间或采集顺序排列时具有实际意义。",
            dw_res$dw, dw_res$r, p_phrase(p_dw),
            if (p_dw < .05) "提示相邻残差可能存在自相关" else "未见明显的一阶自相关")
  }
  assump_str <- paste0(rst_note, sw_note, variance, dw_note)

  n_cook <- sum(flag_cook)
  top <- top_influential[1, ]
  top_note <- if (is.finite(top$Cooks_D)) {
    id_note <- if (!is.null(id_col)) sprintf("（编号 %s）", top$Obs_ID) else ""
    sprintf("其中第 %s 行%s的 Cook 距离最大，为 %.5f，%s。", top$Row_Idx, id_note, top$Cooks_D,
            if (n_cook) "已超过筛查线，属于重点核查对象" else "未超线，未见明显强影响点")
  } else "本次没有可计算 Cook 距离的观测点。"
  flags <- sprintf("在异常值与强影响点诊断中，共纳入 %d 个观测点。用于识别因变量离群点的外学生化残差中，绝对值超过 2 的有 %d 个，超过 3 的强异常点有 %d 个。反映自变量取值极端程度的杠杆值高于提示线 %.4f（即 2(p+1)/n）的有 %d 个，综合衡量删点对系数影响的 Cook 距离高于筛查线 %.4f（即 4/(n-p-1)）的有 %d 个，衡量对拟合值影响的 DFFITS 绝对值高于 %.4f 的有 %d 个。",
                   n, sum(flag_out), sum(flag_out3), lev_cut2, sum(flag_lev), cook_cut, n_cook, dff_cut, sum(flag_dff))
  out_note <- if (!is.finite(p_out)) {
    "经 Bonferroni 多重校正的极值异常点检验未能计算。"
  } else {
    sprintf("经 Bonferroni 多重校正的极值异常点检验（最大 |t| = %.3f，%s）%s。",
            abs(ot_res$rstudent[1]), p_phrase(p_out),
            if (p_out < .05) "仍提示存在显著离群点" else "未检出明确的极值异常点")
  }
  infl_str <- paste0(flags, top_note,
    if (any(unit_hat)) "此外，数据中存在杠杆值为 1 的观测点，该点对应的删点诊断统计量无法估计。",
    out_note)

  sensitivity <- if (!is.null(detail)) {
    reversed <- unique(detail$变量[which(detail$方向改变)])
    changed <- unique(detail$变量[which((detail$原P < .05) != (detail$删后P < .05))])
    contrast <- abs(detail$删后系数 - detail$原系数)
    i <- which.max(contrast / sm$coefficients[detail$变量, 2])
    row <- detail[i, ]
    paste0("分别逐一和同时删去强影响点，重新拟合模型。以原模型的标准误为单位，系数变化最大的是", row$情景, "，变量 ", row$变量,
           sprintf(" 的系数由 %s 变为 %s（删后 95%% 置信区间为 [%s, %s]）。",
                   .fmt_num(row$原系数), .fmt_num(row$删后系数), .fmt_num(row$删后下限), .fmt_num(row$删后上限)),
           if (length(reversed)) paste0("删点复算后，", paste(reversed, collapse = "、"), " 的回归系数方向改变（正负号反转）。") else "删点复算后，各自变量斜率方向均未反号。",
           if (length(changed)) paste0("变量 ", paste(changed, collapse = "、"), " 的 P 值跨过 0.05 界值，显著性判断发生改变。") else "删点前后各自变量的显著性判断保持一致。",
           "是否保留这些观测，还要核对原始记录。")
  }
  if (length(skipped)) {
    sensitivity <- paste0(sensitivity, "以下情景在删点后因分类水平缺失或设计矩阵秩不足，无法按原系数结构复算，分别为 ",
                          paste(skipped, collapse = "、"), "。")
  }

  vif_str <- if (is.null(vif_df)) {
    if (length(x) == 1L) "模型仅含 1 个自变量，不存在多重共线性问题，无需计算方差膨胀因子（VIF）。" else "方差膨胀因子（VIF）无法计算，请核查设计矩阵是否存在完全共线。"
  } else {
    i <- which.max(vif_df$Adj_GVIF_Sq)
    mx <- vif_df$Adj_GVIF_Sq[i]
    label <- if (any(vif_df$Df > 1L)) "按自由度折算的等效方差膨胀因子（等效 VIF）" else "方差膨胀因子（VIF）"
    status <- if (mx >= 10) "已达到或超过 10 的严重共线性警戒线，个别偏回归系数可能难以稳定估计。" else if (mx >= 5) "已达到 5，提示存在中度多重共线性。" else "低于 5，未见明显多重共线性。"
    paste0("多重共线性诊断显示，", label, sprintf("最大的是 %s（%.3f），", vif_df$Variable[i], mx), status,
           if (is.finite(cond_num)) sprintf("标准化数值自变量相关矩阵的条件数为 %.2f。", cond_num))
  }
  if (!is.null(ridge_obj)) {
    ridge <- sprintf("为缓解共线性，对变量标准化后在 %g 至 %g 范围内按步长 %g 搜索岭回归惩罚参数 λ，广义交叉验证准则（GCV）最小时 λ = %g，作为参考的 HKB 与 L-W 经验估计值分别为 %.3f 和 %.3f。",
                     ridge_obj$grid[1], ridge_obj$grid[2], ridge_obj$step, ridge_obj$best_lam, ridge_obj$rg$kHKB, ridge_obj$rg$kLW)
    if (ridge_obj$at_upper) ridge <- paste0(ridge, "由于最小值落在当前网格上界，需扩大搜索范围后再最终确定 λ。")
    if (ridge_obj$at_zero) ridge <- paste0(ridge, "当前网格中加入正惩罚并未降低 GCV。")
    vif_str <- paste0(vif_str, ridge)
  } else if (length(num_preds) >= 2L && length(num_preds) < length(x)) {
    vif_str <- paste0(vif_str, "由于模型包含分类因素，本次省略纯数值自变量的岭回归。")
  }

  remedy_str <- if (is.null(hc_tbl)) {
    sprintf("受高杠杆点或数值条件限制，异方差稳健标准误（%s）无法可靠计算，结果表中仅列普通最小二乘（OLS）结果。", robust_type)
  } else {
    slopes <- which(hc_tbl$Term != "(Intercept)")
    ratios <- sqrt(diag(vc_hc))[slopes] / sm$coefficients[slopes, 2]
    j <- slopes[which.max(abs(log(ratios)))]
    hc_p <- 2 * stats::pt(-abs(stats::coef(fit) / sqrt(diag(vc_hc))), df_res)
    flips <- slopes[which((hc_p[slopes] < .05) != (sm$coefficients[slopes, 4] < .05))]
    paste0(sprintf("针对可能存在的异方差，采用 %s 异方差稳健标准误进行修正。该方法保持原回归系数点估计不变，仅重新估计标准误与置信区间，其中 %s 的标准误变化最明显，由普通最小二乘的 %s 变为 %s（修正后 95%% 置信区间为 [%.4f, %.4f]，%s）。",
                   robust_type, hc_tbl$Term[j], .fmt_num(sm$coefficients[j, 2]), .fmt_num(sqrt(vc_hc[j, j])),
                   hc_tbl$CI_low[j], hc_tbl$CI_high[j], p_phrase(hc_p[j])),
           if (length(flips)) paste0("稳健修正后，", paste(hc_tbl$Term[flips], collapse = "、"), " 的 P 值跨过 0.05，显著性判断发生改变。") else "稳健修正后，各斜率的 P 值均未跨过 0.05 界值。",
           if (!is.null(wls_tbl)) "表中另附按拟合绝对残差平方倒数赋权的加权最小二乘（WLS）结果，供对比参考。")
  }
  report_text <- paste(c(assump_str, infl_str, sensitivity, vif_str, remedy_str), collapse = "\n\n")

  new_exam_res(
    module = "hw2",
    title = sprintf("回归诊断与强影响点敏感性分析 (%s)", paste(deparse(stats::formula(fit)), collapse = " ")),
    call_code = .build_hw2_code(data_name, paste(deparse(stats::formula(fit)), collapse = " "), exclude_rows, robust_type,
                                ridge_vars = if (!is.null(ridge_obj)) c(y, num_preds) else NULL),
    tables = list(
      assumption_tests = tests_df,
      thresholds_summary = thresholds_df,
      flagged_points = flagged_points,
      top_influential = top_influential,
      sensitivity_deletion = sens_df,
      删点系数与区间 = detail,
      collinearity_vif = vif_df,
      robust_HC3_vs_OLS = robust_comp_df,
      wls_coefficients = wls_tbl,
      ridge_comparison = ridge_df,
      all_obs_diagnostics = obs_diag
    ),
    plots = plots,
    report_text = report_text,
    meta = list(y = y, x = x, cutoffs = thresholds_df, exclude_rows = exclude_rows),
    models = list(ols = fit)
  )
}
