## ======================================================================
## 03_hw3_glm.R — Lecture 3: General Linear Model (Dummy, Block, Factorial, Tukey)
## ======================================================================

.build_hw3_code <- function(data_name, y, factors, block, covar, covar_cut = NULL) {
  if (!is.null(covar) && nzchar(covar)) {
    g <- factors[1]
    return(paste(c(
      sprintf("%s$%s <- factor(%s$%s)", data_name, bt(g), data_name, bt(g)),
      sprintf("anova(lm(%s ~ %s, data = %s))             # 协变量组间是否均衡", bt(covar), bt(g), data_name),
      sprintf("m0    <- lm(%s ~ %s, data = %s)          # 未调整", bt(y), bt(g), data_name),
      sprintf("m_add <- lm(%s ~ %s + %s, data = %s)     # 共同斜率（协方差分析）", bt(y), bt(g), bt(covar), data_name),
      sprintf("m_int <- lm(%s ~ %s * %s, data = %s)     # 各组斜率", bt(y), bt(g), bt(covar), data_name),
      "anova(m_add, m_int)                           # 平行性检验",
      "summary(m0); summary(m_add); car::Anova(m_add, type = 'III')",
      sprintf("nd <- data.frame(%s = levels(%s$%s), %s = mean(%s$%s))", bt(g), data_name, bt(g), bt(covar), data_name, bt(covar)),
      "predict(m_add, nd, interval = 'confidence')    # 调整后均值",
      sprintf("emm <- emmeans::emmeans(m_add, ~ %s); emm   # 调整后均值（勿用 TukeyHSD(aov())，会忽略协变量）", bt(g)),
      "pairs(emm, adjust = 'tukey'); pairs(emm, adjust = 'bonferroni'); pairs(emm, adjust = 'sidak'); pairs(emm, adjust = 'scheffe')",
      "emmeans::contrast(emm, method = 'trt.vs.ctrl', adjust = 'dunnett')   # 各组 vs 参考组",
      "## 共同斜率手算",
      sprintf("s <- split(%s, %s$%s)", data_name, data_name, bt(g)),
      sprintf("Lxx <- sapply(s, function(d) sum((d$%s - mean(d$%s))^2))", bt(covar), bt(covar)),
      sprintf("Lxy <- sapply(s, function(d) sum((d$%s - mean(d$%s)) * (d$%s - mean(d$%s))))", bt(covar), bt(covar), bt(y), bt(y)),
      "b <- sum(Lxy) / sum(Lxx); b",
      sprintf("a <- sapply(s, function(d) mean(d$%s)) - b * sapply(s, function(d) mean(d$%s)); a", bt(y), bt(covar)),
      if (!is.null(covar_cut)) c(
        "## 协变量切组后重做（对比连续形式）",
        if (length(covar_cut) == 0L) sprintf("brk <- quantile(%s$%s, c(1, 2) / 3)", data_name, bt(covar))
        else sprintf("brk <- c(%s)", paste(covar_cut, collapse = ", ")),
        sprintf("%s$covar_grp <- cut(%s$%s, c(-Inf, brk, Inf))", data_name, data_name, bt(covar)),
        sprintf("m_cut <- lm(%s ~ %s + covar_grp, data = %s); summary(m_cut); AIC(m_add, m_cut)", bt(y), bt(g), data_name))
    ), collapse = "\n"))
  }
  if (length(factors) == 2L) {
    f1 <- factors[1]; f2 <- factors[2]
    return(paste(c(
      sprintf("table(%s$%s, %s$%s) # 检查格子样本量是否平衡", data_name, bt(f1), data_name, bt(f2)),
      sprintf("m_fac <- lm(%s ~ %s * %s, data = %s, contrasts = list(%s = 'contr.sum', %s = 'contr.sum'))",
              bt(y), bt(f1), bt(f2), data_name, bt(f1), bt(f2)),
      "anova(m_fac) # Type I 顺序平方和",
      "car::Anova(m_fac, type = 'III') # Type III 偏平方和 (需配 contr.sum)"
    ), collapse = "\n"))
  }
  g <- factors[1]
  ## Block enters first so the sequential (Type I) F for treatment is block-adjusted,
  ## which equals the Type II test and stays correct when blocks are unbalanced.
  rhs <- if (!is.null(block) && nzchar(block)) paste(bt(block), "+", bt(g)) else bt(g)
  paste(c(
    sprintf("%s$%s <- factor(%s$%s)", data_name, bt(g), data_name, bt(g)),
    sprintf("fit <- lm(%s ~ %s, data = %s)", bt(y), rhs, data_name),
    "model.matrix(fit)[1:5, ]",
    "summary(fit); anova(fit) # 区组在前：处理项 F 为调整区组后的检验",
    if (is.null(block) || !nzchar(block)) c(
      sprintf("## 若 %s 只有 2 组：t 检验与 GLM 等价", bt(g)),
      sprintf("var.test(%s ~ %s, data = %s)", bt(y), bt(g), data_name),
      sprintf("t.test(%s ~ %s, data = %s, var.equal = TRUE) # 方差不齐改 var.equal = FALSE", bt(y), bt(g), data_name)
    )
  ), collapse = "\n")
}

.adjusted_pairwise_tukey <- function(fit_add, df, group_col, covar_col) {
  ## 调整后均值多重比较：Bonferroni / Tukey HSD / Šidák / Scheffé / Dunnett(vs 参考组) / Tamhane T2(近似)
  lvls <- levels(df[[group_col]]); k <- length(lvls)
  nd <- data.frame(g = factor(lvls, levels = lvls), c = mean(df[[covar_col]]))
  names(nd) <- c(group_col, covar_col)
  L <- stats::model.matrix(stats::delete.response(stats::terms(fit_add)), data = nd)
  b <- stats::coef(fit_add); V <- stats::vcov(fit_add); dfr <- stats::df.residual(fit_add)
  m <- choose(k, 2)
  ## Dunnett：k-1 个 vs 参考组对比的联合 t 分布
  D <- t(sapply(2:k, function(j) L[j, ] - L[1, ])); if (k == 2) D <- matrix(D, nrow = 1)
  Cd <- D %*% V %*% t(D); Rd <- stats::cov2cor(Cd); td <- as.numeric(D %*% b) / sqrt(diag(Cd))
  p_dun <- if (requireNamespace("mvtnorm", quietly = TRUE)) {
    old <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv()) else NULL
    set.seed(20261123)
    pp <- vapply(td, function(tv) if (k == 2) 2 * stats::pt(-abs(tv), dfr) else
      1 - as.numeric(mvtnorm::pmvt(lower = rep(-abs(tv), k - 1), upper = rep(abs(tv), k - 1), df = dfr, corr = Rd)), 0)
    if (!is.null(old)) assign(".Random.seed", old, globalenv())
    pp
  } else rep(NA_real_, k - 1)
  ## Tamhane T2：用各组 ANCOVA 残差方差（不假定方差齐）
  res <- stats::resid(fit_add); gg <- df[[group_col]]
  s2 <- tapply(res, gg, function(r) sum(r^2) / (length(r) - 1)); ng <- tapply(res, gg, length)
  rows <- list()
  for (i in seq_len(k - 1L)) for (j in (i + 1L):k) {
    dv <- L[j, ] - L[i, ]; est <- sum(dv * b); se <- sqrt(as.numeric(t(dv) %*% V %*% dv))
    tv <- est / se; pr <- 2 * stats::pt(-abs(tv), dfr)
    vi <- s2[i] / ng[i]; vj <- s2[j] / ng[j]
    tw <- est / sqrt(vi + vj); dfw <- (vi + vj)^2 / (vi^2 / (ng[i] - 1) + vj^2 / (ng[j] - 1))
    p_tam <- 1 - (1 - 2 * stats::pt(-abs(tw), dfw))^m
    rows[[length(rows) + 1L]] <- data.frame(
      Contrast = paste0(lvls[j], " - ", lvls[i]),
      Adj_Diff = round(est, 4), SE = round(se, 4), t_value = round(tv, 3),
      Raw_P = fmt_p(pr),
      Bonferroni_P = fmt_p(min(1, m * pr)),
      Tukey_HSD_P = fmt_p(stats::ptukey(sqrt(2) * abs(tv), k, dfr, lower.tail = FALSE)),
      Sidak_P = fmt_p(1 - (1 - pr)^m),
      Scheffe_P = fmt_p(stats::pf(tv^2 / (k - 1), k - 1, dfr, lower.tail = FALSE)),
      Dunnett_P = if (i == 1L) fmt_p(p_dun[j - 1L]) else "—",
      Tamhane_T2_P = fmt_p(min(1, p_tam)),
      stringsAsFactors = FALSE)
  }
  do.call(rbind, rows)
}

#' Run Lecture 3 General Linear Model (Dummy / Block / Factorial / GLM-ANCOVA+Tukey)
#'
#' @param data data.frame
#' @param y character outcome column
#' @param factors character vector of 1 or 2 categorical predictors
#' @param block optional character block factor column (for 1 factor + block)
#' @param covar optional character numeric covariate column (triggers GLM-ANCOVA + Tukey)
#' @param covar_cut 协变量切组对比：NULL = 不做；numeric(0) = 三分位数切 3 组；数值向量 = 自定义切点
#' @param ref_levels optional named character vector of reference levels e.g. \code{c(bmi3="normal")}
#' @param data_name label used in reproducible R code output
#' @return object of class \code{exam_res}
run_hw3 <- function(data, y, factors, block = NULL, covar = NULL,
                    ref_levels = NULL,
                    data_name = "df", covar_cut = NULL) {
  stopifnot(is.data.frame(data), length(y) == 1L, length(factors) >= 1L)
  if (!is.null(block) && !nzchar(block)) block <- NULL
  if (!is.null(covar) && !nzchar(covar)) covar <- NULL
  if (length(factors) > 2L || length(c(factors, block, covar)) > 2L) {
    stop("请选择单因素、两因素析因、单因素加区组或单因素加协变量中的一种设计。")
  }
  if (anyDuplicated(c(y, factors, block, covar))) stop("结局、因素、区组及协变量不能重复。")

  keep_cols <- unique(c(y, factors, block, covar))
  miss <- setdiff(keep_cols, names(data))
  if (length(miss) > 0) stop("数据中缺少以下变量列，请核对列名，缺少项为 ", paste(miss, collapse = "、"), "。")

  df <- data[, keep_cols, drop = FALSE]
  df <- df[stats::complete.cases(df), , drop = FALSE]
  if (!is.numeric(df[[y]]) || any(!is.finite(df[[y]]))) stop("结局需要是有限数值。")
  for (fc in c(factors, block)) {
    ref_v <- if (!is.null(ref_levels) && fc %in% names(ref_levels)) ref_levels[[fc]] else NULL
    df[[fc]] <- prepare_factor(df[[fc]], ref = ref_v)
    if (nlevels(df[[fc]]) < 2L) stop(fc, " 至少需两个有效水平。")
    if (length(ref_v) && nzchar(ref_v) && !ref_v %in% levels(df[[fc]])) stop(fc, " 参考水平不在完整数据中。")
  }

  plots <- list()
  code_str <- .build_hw3_code(data_name, y, factors, block, covar, covar_cut)

  ## ---- Mode C: 协方差分析（课件第三讲 p20–25：平行性 → 共同斜率 → 调整前后 → 调整均值 → 两两比较 → 协变量切组对比）----
  if (!is.null(covar)) {
    g <- factors[1]
    lvls <- levels(df[[g]])
    k <- length(lvls)
    .check_ancova(df, y, g, covar)
    x_bar <- mean(df[[covar]])
    m_crude <- stats::lm(make_formula(y, bt(g)), data = df)
    pa <- ancova_parallel(df, y, g, covar)
    m_add <- pa$m_add; m_int <- pa$m_int; p_par <- pa$p
    par_ok <- !is.na(p_par) && p_par >= 0.05

    ## 0. 各组描述 + 协变量组间均衡性
    bal <- stats::anova(stats::lm(make_formula(covar, bt(g)), data = df))
    grp_desc <- do.call(rbind, lapply(lvls, function(lv) {
      sub <- df[df[[g]] == lv, , drop = FALSE]
      data.frame(Group = lv, N = nrow(sub),
                 Raw_Mean_Y = round(mean(sub[[y]]), 4), Raw_SD_Y = round(stats::sd(sub[[y]]), 4),
                 Mean_Covar = round(mean(sub[[covar]]), 4), stringsAsFactors = FALSE)
    }))

    ## 1–2. 协方差分析表、调整前后对比（含协变量切组）
    a3 <- car::Anova(m_add, type = "III")
    a3 <- a3[rownames(a3) != "(Intercept)", , drop = FALSE]
    rownames(a3) <- .unbt(rownames(a3))
    type3_df <- data.frame(Term = rownames(a3), Sum_Sq = round(a3$`Sum Sq`, 4), Df = a3$Df,
                           F_value = round(a3$`F value`, 4), P_fmt = fmt_p(a3$`Pr(>F)`),
                           stringsAsFactors = FALSE, row.names = NULL)
    ec <- ancova_effect_compare(df, y, g, covar, m_crude, m_add, cut_breaks = covar_cut)

    ## 3. 调整均值（协变量固定于总均值）
    nd_adj <- data.frame(g = factor(lvls, levels = lvls), c = x_bar, stringsAsFactors = FALSE)
    names(nd_adj) <- c(g, covar)
    pr_adj <- stats::predict(m_add, newdata = nd_adj, interval = "confidence", se.fit = TRUE)
    adj_means <- data.frame(
      Group = lvls, Covar_At = round(x_bar, 3), Raw_Mean_Y = grp_desc$Raw_Mean_Y,
      Adj_Mean = round(pr_adj$fit[, "fit"], 4),
      Adj_Shift = round(pr_adj$fit[, "fit"] - grp_desc$Raw_Mean_Y, 4),
      SE = round(pr_adj$se.fit, 4),
      CI_low = round(pr_adj$fit[, "lwr"], 4), CI_high = round(pr_adj$fit[, "upr"], 4),
      stringsAsFactors = FALSE)
    tukey_adj <- .adjusted_pairwise_tukey(m_add, df, g, covar)

    ## 图：① 平行性（各组斜率 vs 共同斜率）② 调整前后均值
    plots$hw3_parallel <- plot_ancova_parallel(df, y, g, covar, pa)
    if (par_ok) plots$hw3_adj_means <- exam_plot(function() {
      graphics::par(mar = c(4.6, 4.4, 2.5, 1.2), las = 1, tcl = -0.3,
                    mgp = c(2.4, 0.65, 0), cex = 0.9, bg = .toolkit_palette$bg)
      xs_raw <- seq_len(k) - 0.14
      xs_adj <- seq_len(k) + 0.14
      se_raw <- grp_desc$Raw_SD_Y / sqrt(grp_desc$N)
      lo_raw <- grp_desc$Raw_Mean_Y - stats::qt(0.975, grp_desc$N - 1) * se_raw
      hi_raw <- grp_desc$Raw_Mean_Y + stats::qt(0.975, grp_desc$N - 1) * se_raw
      yr <- range(c(lo_raw, hi_raw, adj_means$CI_low, adj_means$CI_high))
      yr <- yr + c(-0.08, 0.14) * diff(yr)
      graphics::plot(NA, xlim = c(0.5, k + 0.5), ylim = yr, xaxt = "n", xlab = g, ylab = y,
                     main = sprintf("调整前后的各组均值与 95%% CI（%s 固定于 %.2f）", covar, x_bar),
                     cex.main = 0.95)
      graphics::axis(1, at = seq_len(k), labels = lvls)
      graphics::arrows(xs_raw, lo_raw, xs_raw, hi_raw, angle = 90, code = 3, length = 0.05,
                       col = .toolkit_palette$amber, lwd = 1.6)
      graphics::points(xs_raw, grp_desc$Raw_Mean_Y, pch = 21, bg = "white",
                       col = .toolkit_palette$amber, cex = 1.3, lwd = 2)
      graphics::arrows(xs_adj, adj_means$CI_low, xs_adj, adj_means$CI_high, angle = 90, code = 3,
                       length = 0.05, col = .toolkit_palette$blue, lwd = 1.6)
      graphics::points(xs_adj, adj_means$Adj_Mean, pch = 19, col = .toolkit_palette$blue, cex = 1.35)
      graphics::legend("topleft", c("粗均值", sprintf("调整后均值（%s = %.2f）", covar, x_bar)),
                       pch = c(21, 19), pt.bg = c("white", NA),
                       col = c(.toolkit_palette$amber, .toolkit_palette$blue), bty = "n", cex = 0.85)
    }, width = 7.6, height = 4.6)

    ## 报告：按课件步骤
    sl <- pa$slopes
    p_grp_adj <- a3[g, "Pr(>F)"]
    ef <- ec$effects; ft <- ec$fit
    conditional <- if (!par_ok) ancova_conditional(df, g, covar, pa)
    items <- sprintf("%s首先检验协变量 %s 在各组间是否均衡。各组 %s 的均值依次为 %s，组间单因素方差分析 F(%d, %d) = %.3f，%s，%s。",
      .regression_sample(nrow(df), nrow(data)), covar, covar,
      paste(sprintf("%s %.3f", .grp_label(lvls), grp_desc$Mean_Covar), collapse = "、"),
      bal$Df[1], bal$Df[2], bal$`F value`[1], p_phrase(bal$`Pr(>F)`[1]),
      if (bal$`Pr(>F)`[1] < .05) "协变量在各组间分布不均衡，直接比较原始均值易受其影响" else "协变量在各组间分布较为均衡")
    if (!par_ok) {
      items <- c(items, conditional$note)
    } else {
      effects <- sprintf("%s相对%s的均值差（%s）由未调整的 %+.3f 调整为 %+.3f，标准误由 %.3f 变为 %.3f",
                         .grp_label(lvls[-1]), .space_before_label(.grp_label(lvls[1])), ef$Contrast,
                         ef$Crude_Diff, ef$Adj_Diff, ef$Crude_SE, ef$Adj_SE)
      shifts <- if (any(ef$Crude_Diff * ef$Adj_Diff < 0)) {
        "控制协变量后，部分组间均值差的方向发生改变。"
      } else if (any(ef$Adj_SE > ef$Crude_SE)) {
        "控制协变量后，部分组间均值差的标准误有所增大。"
      } else "控制协变量后，各组间均值差的标准误均未增大，估计精度得以保持或提高。"
      means <- sprintf("%s %.3f（95%% 置信区间 [%.3f, %.3f]）", .grp_label(lvls), adj_means$Adj_Mean, adj_means$CI_low, adj_means$CI_high)
      differences <- vapply(seq_len(nrow(tukey_adj)), function(idx) {
        pair <- .split_pair(tukey_adj$Contrast[idx], lvls)
        d_val <- tukey_adj$Adj_Diff[idx]
        p_txt <- tukey_adj$Tukey_HSD_P[idx]
        sprintf("%s，调整均值差（%s）为 %+.3f（%s%s），%s",
                .cmp_phrase(pair[1], pair[2], d_val), tukey_adj$Contrast[idx], d_val,
                if (k > 2) "Tukey 校正后 " else "", p_phrase(p_txt),
                if (.p_val(p_txt) < .05) "差异有统计学意义" else "差异无统计学意义")
      }, character(1))
      slope_dir <- if (pa$b > 0) "增加" else if (pa$b < 0) "减少" else "基本不变"
      slope_effect <- if (pa$b == 0) sprintf("%s 的均值预计基本不变", y) else sprintf("%s 的均值预计%s %.4f 个单位", y, slope_dir, abs(pa$b))
      items <- c(items,
        sprintf("各组单独拟合的斜率依次为 %s。斜率平行性检验（组别与协变量交互项）结果为 F(%d, %d) = %.3f，%s，各组斜率差异不显著，可采用共同斜率模型。",
          paste(sprintf("%s %.4f", .grp_label(lvls), sl$Group_Slope[seq_len(k)]), collapse = "、"),
          pa$test$Df[2], pa$test$Res_Df[2], pa$F, p_phrase(p_par)),
        sprintf("共同斜率由各组内协变量与因变量的离差乘积和总计除以各组内协变量离差平方和总计求得，即 %.4f / %.4f = %.4f。在同一组内，%s 每增加 1 个单位，%s（共同斜率 b = %+.4f，标准误 %.4f，%s）。",
          sl$Lxy[k + 1L], sl$Lxx[k + 1L], pa$b, covar, slope_effect, pa$b, pa$se_b, p_phrase(pa$p_b)),
        sprintf("在控制 %s 的影响后，分组变量 %s 的 III 型偏检验结果为 F(%d, %d) = %.3f，%s，%s。对照调整前后可见，%s。%s", covar, g,
          a3[g, "Df"], stats::df.residual(m_add), a3[g, "F value"], p_phrase(p_grp_adj),
          if (p_grp_adj < .05) "各组调整后均值存在统计学差异" else "各组调整后均值差异无统计学意义",
          paste(effects, collapse = "，"), shifts),
        sprintf("将协变量 %s 固定在总体均值 %.3f 时，各组 %s 的调整均值（校正均值）依次为%s。", covar, x_bar, y, paste(.space_before_label(means), collapse = "，")),
        .ancova_overlap(df, g, covar),
        paste0(if (k > 2) "进一步对调整后均值作两两比较（采用 Tukey HSD 法校正多重检验）。" else "两组调整后均值比较如下。",
               paste(differences, collapse = "。"), "。"))
      if (!is.null(ec$cut)) {
        items <- c(items, sprintf("作为敏感性对照，将连续协变量 %s 切分为 %d 组后重新建模，分组模型与连续协变量模型的赤池信息准则（AIC，越小越优）分别为 %.2f 和 %.2f，残差标准误分别为 %.4f 和 %.4f。%s",
          covar, ec$cut$k, ft$AIC[3], ft$AIC[2], ft$Residual_SD[3], ft$Residual_SD[2],
          if (abs(ft$AIC[3] - ft$AIC[2]) < 2) "两者 AIC 差值小于 2，拟合表现相近，建议优先保留连续协变量信息。" else
            if (ft$AIC[3] > ft$AIC[2]) "连续协变量模型的 AIC 更低，拟合更优，将连续协变量切组会损失组内变异信息。"
            else "分组模型的 AIC 更低，提示协变量与因变量之间可能存在非线性关系。"))
      }
    }
    report_text <- paste(items, collapse = "\n\n")

    return(new_exam_res(
      module = "hw3_glm_ancova",
      title = sprintf("协方差分析 (%s ~ %s + %s)", y, g, covar),
      call_code = code_str,
      tables = list(
        group_summary = grp_desc,
        parallelism_test = pa$test,
        group_slopes = sl,
        协变量分层组间差 = conditional$table,
        交互模型系数 = if (!par_ok) tidy_lm_coefs(m_int),
        type3_anova = type3_df,
        ancova_effect_compare = ef,
        adjusted_means = adj_means,
        adjusted_tukey_pairwise = tukey_adj,
        ancova_model_fit = ft,
        model_coefficients = tidy_lm_coefs(m_add)
      ),
      plots = plots,
      report_text = report_text,
      meta = list(nonparallel = !par_ok, n = nrow(df), par_p = p_par, common_b = pa$b, balance_p = bal$`Pr(>F)`[1], cut = ec$cut[c("breaks", "auto", "k")]),
      models = list(crude = m_crude, adjusted = m_add, interaction = m_int,
                    cut = if (!is.null(ec$cut)) ec$cut$model)
    ))
  }

  ## ---- Mode B: Two-way Factorial GLM (Balanced vs Unbalanced Type I vs Type III + Simple Effects) ----
  if (length(factors) == 2L) {
    f1 <- factors[1]; f2 <- factors[2]
    cell_tab <- table(df[[f1]], df[[f2]])
    if (any(cell_tab == 0)) stop("存在空组合，完整析因交互项不可估计。请核查各因素编码及组合。")
    if (all(cell_tab == 1)) stop("每个水平组合只有一条记录，交互模型无误差自由度。")
    is_balanced <- length(unique(as.vector(cell_tab))) == 1L

    fml_fac <- stats::as.formula(paste(bt(y), "~", bt(f1), "*", bt(f2)))
    m_treat <- stats::lm(fml_fac, data = df)
    c_list <- stats::setNames(list("contr.sum", "contr.sum"), c(f1, f2))
    m_sum   <- stats::lm(fml_fac, data = df, contrasts = c_list)

    a1 <- stats::anova(m_treat)
    a3 <- car::Anova(m_sum, type = "III")
    rownames(a1) <- .unbt(rownames(a1))
    rownames(a3) <- .unbt(rownames(a3))
    common_terms <- c(f1, f2, paste0(f1, ":", f2), "Residuals")
    ss_compare <- data.frame(
      Term = common_terms,
      Df = a1[common_terms, "Df"],
      Type_I_SS = round(a1[common_terms, "Sum Sq"], 4),
      Type_I_F = round(a1[common_terms, "F value"], 4),
      Type_I_P = fmt_p(a1[common_terms, "Pr(>F)"]),
      Type_III_SS = round(a3[common_terms, "Sum Sq"], 4),
      Type_III_F = round(a3[common_terms, "F value"], 4),
      Type_III_P = fmt_p(a3[common_terms, "Pr(>F)"]),
      stringsAsFactors = FALSE
    )

    cell_df <- stats::aggregate(stats::as.formula(paste(bt(y), "~", bt(f1), "+", bt(f2))), data = df,
                                FUN = function(z) c(n = length(z), mean = round(mean(z), 4), sd = round(stats::sd(z), 4)))
    cell_means <- data.frame(cell_df[, 1:2, drop = FALSE], as.data.frame(cell_df[[3]]), stringsAsFactors = FALSE)

    int_term <- paste0(f1, ":", f2)
    p_int <- a3[int_term, "Pr(>F)"]

    # 保留原有分层检验，另用完整析因模型的合并误差检验各层简单效应。
    # 某层各水平组合均只有一条记录时，仍可利用其他层的组内变异。
    simple_at <- function(target, by, value) {
      part <- df[df[[by]] == value, , drop = FALSE]
      means <- tapply(part[[y]], part[[target]], mean)
      n <- table(part[[target]])
      df1 <- length(means) - 1
      df2 <- nrow(part) - length(means)
      ss <- sum(n * (means - mean(part[[y]]))^2)
      error <- sum((part[[y]] - means[part[[target]]])^2)
      f_local <- if (df2 > 0 && error > 0) ss / df1 / (error / df2) else NA_real_
      f_pool <- ss / df1 / summary(m_treat)$sigma^2
      pooled_df <- stats::df.residual(m_treat)
      data.frame(Direction = paste0(target, " | ", by, "=", value),
        Df1 = df1, Df2 = df2, F_value = round(f_local, 4),
        P_fmt = if (is.finite(f_local)) fmt_p(stats::pf(f_local, df1, df2, lower.tail = FALSE)) else "不可估计",
        水平均值 = paste(sprintf("%s %.3f", names(means), means), collapse = "、"),
        合并误差F = f_pool, 合并误差自由度 = pooled_df,
        合并误差P = stats::pf(f_pool, df1, pooled_df, lower.tail = FALSE))
    }
    rows <- c(lapply(levels(df[[f2]]), function(v) simple_at(f1, f2, v)),
              lapply(levels(df[[f1]]), function(v) simple_at(f2, f1, v)))
    simple_effects_df <- do.call(rbind, rows)
    simple_effects_df$Holm_P <- stats::p.adjust(simple_effects_df$合并误差P, "holm")

    plots$hw3_interaction <- exam_plot(function() {
      graphics::par(mar = c(4.4, 4.4, 2.5, 1.2), las = 1, tcl = -0.3,
                    mgp = c(2.4, 0.65, 0), cex = 0.92, bg = .toolkit_palette$bg)
      l1 <- levels(df[[f1]]); l2 <- levels(df[[f2]])
      pal <- c(.toolkit_palette$blue, .toolkit_palette$red, .toolkit_palette$teal,
               .toolkit_palette$amber, "#6B5B95")[seq_along(l2)]
      yr <- range(cell_means$mean)
      yr <- yr + c(-0.12, 0.15) * max(1e-4, diff(yr))
      graphics::plot(NA, xlim = c(0.7, length(l1) + 0.3), ylim = yr, xaxt = "n",
                     xlab = f1, ylab = paste(y, "格子均值"),
                     main = sprintf("%s × %s 交互作用轮廓图 (Type III 交互 %s)", f1, f2, p_phrase(p_int)))
      graphics::axis(1, at = seq_along(l1), labels = l1)
      for (j in seq_along(l2)) {
        sub_m <- vapply(l1, function(v1) cell_means$mean[cell_means[[f1]] == v1 & cell_means[[f2]] == l2[j]][1], numeric(1))
        graphics::lines(seq_along(l1), sub_m, type = "b", pch = 18 + (j %% 2), lwd = 2.3, cex = 1.2, col = pal[j])
      }
      graphics::legend("topleft", legend = paste0(f2, " = ", l2), col = pal, lwd = 2.3, pch = 19, bty = "n", cex = 0.85)
    }, width = 7.4, height = 4.6)

    cell_size <- if (is_balanced) sprintf("均为 %d", min(cell_tab)) else sprintf("介于 %d 至 %d 之间", min(cell_tab), max(cell_tab))
    notes <- c(sprintf("对因变量 %s 进行 %s × %s 双因素析因方差分析（%d × %d 设计），各水平组合的样本量%s。%s",
      y, f1, f2, nlevels(df[[f1]]), nlevels(df[[f2]]), cell_size,
      if (is_balanced) "设计均衡，I 型顺序平方和与 III 型偏平方和的结果完全相同。" else "设计不均衡，I 型顺序平方和受变量入模顺序影响，以下采用和为零对比编码下的 III 型偏平方和进行检验。"),
      sprintf("%s 与 %s 的交互作用检验结果为 F(%d, %d) = %.3f，%s，%s。", f1, f2, a3[int_term, "Df"], a3["Residuals", "Df"],
              a3[int_term, "F value"], p_phrase(p_int),
              if (p_int < .05) "交互作用有统计学意义，说明一个因素的效应随另一因素的水平而变化，需分层分析简单效应" else "交互作用无统计学意义，两因素效应相对独立，可直接解释各自的主效应"))
    if (p_int < .05) {
      st <- simple_effects_df
      effects <- vapply(seq_len(nrow(st)), function(idx) {
        parts <- strsplit(st$Direction[idx], " | ", fixed = TRUE)[[1]]
        cond <- strsplit(parts[2], "=", fixed = TRUE)[[1]]
        sprintf("当 %s 取“%s”水平时，%s 各水平的 %s 均值分别为 %s，简单效应 F(%d, %d) = %.3f，Holm 校正后 %s，%s。",
                cond[1], cond[2], parts[1], y, st$水平均值[idx], st$Df1[idx], st$合并误差自由度[idx],
                st$合并误差F[idx], p_phrase(st$Holm_P[idx]),
                if (st$Holm_P[idx] < .05) "该层内差异有统计学意义" else "该层内差异无统计学意义")
      }, character(1))
      notes <- c(notes, "以下利用完整析因模型的合并残差均方检验各层简单效应，并对全部简单效应检验的 P 值进行 Holm 多重校正。",
                 effects)
    } else {
      main <- function(name) sprintf("%s 的主效应检验 F(%d, %d) = %.3f，%s，%s。",
        name, a3[name, "Df"], a3["Residuals", "Df"], a3[name, "F value"], p_phrase(a3[name, "Pr(>F)"]),
        if (a3[name, "Pr(>F)"] < .05) "各水平在另一因素等权平均后的边际均值存在统计学差异" else "各水平的边际均值差异无统计学意义")
      notes <- c(notes, paste0(main(f1), main(f2)))
    }
    report_text <- paste(notes, collapse = "\n\n")

    return(new_exam_res(
      module = "hw3_factorial",
      title = sprintf("双因素析因设计一般线性模型 (%s ~ %s * %s)", y, f1, f2),
      call_code = code_str,
      tables = list(
        typeI_vs_typeIII = ss_compare,
        cell_means = cell_means,
        simple_effects = simple_effects_df,
        sum_contrast_coefs = tidy_lm_coefs(m_sum),
        treatment_contrast_coefs = tidy_lm_coefs(m_treat)
      ),
      plots = plots,
      report_text = report_text,
      models = list(treatment = m_treat, sum_contrast = m_sum)
    ))
  }

  ## ---- Mode A: One-way GLM / Dummy Coding / Randomized Block Design ----
  g <- factors[1]
  ## Block first: anova()'s treatment row is then adjusted for block (Type II),
  ## correct for unbalanced/missing cells; identical to the old order when balanced.
  rhs_terms <- if (!is.null(block)) c(bt(block), bt(g)) else bt(g)
  fit_g <- stats::lm(make_formula(y, rhs_terms), data = df)
  fit_noblock <- stats::lm(make_formula(y, bt(g)), data = df)
  aov_g <- stats::anova(fit_g)

  rownames(aov_g) <- .unbt(rownames(aov_g))
  if (anyNA(stats::coef(fit_g)) || stats::df.residual(fit_g) < 1) stop("组别与区组混淆或模型无误差自由度，请检查设计。")
  grp_df <- stats::aggregate(make_formula(y, bt(g)), data = df,
                             FUN = function(z) c(N = length(z), Mean = round(mean(z), 4), SD = round(stats::sd(z), 4)))
  grp_summary <- data.frame(Group = grp_df[[1]], as.data.frame(grp_df[[2]]), stringsAsFactors = FALSE)

  aov_df <- data.frame(
    Term = rownames(aov_g),
    Df = aov_g$Df,
    Sum_Sq = round(aov_g$`Sum Sq`, 4),
    Mean_Sq = round(aov_g$`Mean Sq`, 4),
    F_value = round(aov_g$`F value`, 4),
    P_fmt = fmt_p(aov_g$`Pr(>F)`),
    stringsAsFactors = FALSE
  )

  mm_preview <- as.data.frame(utils::head(stats::model.matrix(fit_g), 8))
  mm_preview <- cbind(Group_Obs = as.character(df[[g]][seq_len(nrow(mm_preview))]), mm_preview, stringsAsFactors = FALSE)

  tukey_df <- tryCatch({
    tk <- stats::TukeyHSD(stats::aov(fit_g), which = g)[[g]]
    data.frame(Contrast = rownames(tk), round(tk, 4), P_fmt = fmt_p(tk[, "p adj"]), stringsAsFactors = FALSE, row.names = NULL)
  }, error = function(e) NULL)

  block_comp <- if (!is.null(block)) {
    data.frame(
      Model = c(paste0("忽略区组 (", y, " ~ ", g, ")"), paste0("随机区组 (", y, " ~ ", g, " + ", block, ")")),
      Residual_SD = round(c(summary(fit_noblock)$sigma, summary(fit_g)$sigma), 4),
      R2 = round(c(summary(fit_noblock)$r.squared, summary(fit_g)$r.squared), 4),
      Treatment_F = round(c(stats::anova(fit_noblock)[g, "F value"], aov_g[g, "F value"]), 4),
      Treatment_P = c(fmt_p(stats::anova(fit_noblock)[g, "Pr(>F)"]), fmt_p(aov_g[g, "Pr(>F)"])),
      stringsAsFactors = FALSE
    )
  } else NULL

  plots$hw3_group <- exam_plot(function() {
    graphics::par(mar = c(4.3, 4.4, 2.5, 1.2), las = 1, tcl = -0.3,
                  mgp = c(2.4, 0.65, 0), cex = 0.92, bg = .toolkit_palette$bg)
    if (!is.null(block)) {
      lv_g <- levels(df[[g]])
      graphics::plot(NA, xlim = c(0.7, length(lv_g) + 0.3), ylim = range(df[[y]]), xaxt = "n",
                     xlab = g, ylab = y, main = sprintf("各区组观测值与处理组均值 (%s + %s)", g, block))
      graphics::axis(1, at = seq_along(lv_g), labels = lv_g)
      for (b_lv in levels(df[[block]])) {
        sub_b <- df[df[[block]] == b_lv, , drop = FALSE]
        ord <- order(match(as.character(sub_b[[g]]), lv_g))
        graphics::lines(match(as.character(sub_b[[g]][ord]), lv_g), sub_b[[y]][ord],
                        col = grDevices::rgb(0.35, 0.35, 0.35, 0.42), lwd = 1.1, type = "b", pch = 19, cex = 0.5)
      }
      m_g <- grp_summary$Mean[match(lv_g, grp_summary$Group)]
      graphics::lines(seq_along(lv_g), m_g, col = .toolkit_palette$red, lwd = 3, type = "b", pch = 17, cex = 1.15)
      graphics::legend("topright", c("各区组观测值", "处理组均值"), col = c("grey45", .toolkit_palette$red),
                       lwd = c(1.1, 3), pch = c(19, 17), bty = "n", cex = 0.82)
    } else {
      graphics::boxplot(make_formula(y, bt(g)), data = df, col = "#D8E6F2",
                        border = .toolkit_palette$blue, ylab = y, xlab = g,
                        main = sprintf("各组 %s 分布与均数 (F = %.3f, P %s)", y, aov_g[g, "F value"],
                                       ifelse(grepl("^<", fmt_p(aov_g[g, "Pr(>F)"])), fmt_p(aov_g[g, "Pr(>F)"]), paste("=", fmt_p(aov_g[g, "Pr(>F)"])))))
      m_g <- tapply(df[[y]], df[[g]], mean)
      graphics::points(seq_along(m_g), m_g, pch = 18, col = .toolkit_palette$red, cex = 1.4)
    }
  }, width = 7.4, height = 4.5)

  p_g <- aov_g[g, "Pr(>F)"]
  eq <- if (is.null(block) && nlevels(df[[g]]) == 2L) ttest_glm_equivalence(df, y, g)
  means <- paste(sprintf("%s %.4g", .grp_label(grp_summary$Group), grp_summary$Mean), collapse = "、")
  notes <- sprintf("有效样本量为 %d。各组 %s 的原始均值依次为%s。一般线性模型中以%s作为参考组，其余各组的哑变量回归系数表示该组相对参考组的均值差。",
                   nrow(df), y, .space_before_label(means), .space_before_label(.grp_label(levels(df[[g]])[1])))
  if (!is.null(eq)) {
    unequal <- eq$P_value[1] < .05
    j <- if (unequal) 3L else 2L
    lv1 <- levels(df[[g]])[1]
    lv2 <- levels(df[[g]])[2]
    d_est <- eq$Diff_or_Effect[j]
    ci_txt <- sub(" ~ ", ", ", eq$CI_95[j], fixed = TRUE)
    notes <- c(notes,
      sprintf("两组比较先做方差齐性检验，结果为 %s，%s，%s，因此采用%s。结果显示，%s，均值差（%s − %s）为 %+.4f（95%% 置信区间 [%s]，%s，%s），%s。",
        eq$Stat[1], p_phrase(eq$P_value[1]), if (unequal) "两组方差不齐" else "两组方差差异不显著",
        if (unequal) "不假定方差齐的 Welch t 检验" else "等方差成组 t 检验",
        .cmp_phrase(lv2, lv1, d_est), lv2, lv1, d_est, ci_txt, eq$Stat[j], p_phrase(eq$P_value[j]),
        if (eq$P_value[j] < .05) "两组均值差异有统计学意义" else "两组均值差异无统计学意义"),
      sprintf("在等方差一般线性模型（%s ~ %s）中，组间检验 F(%d, %d) = %.3f，%s，模型残差标准误为 %.4f，决定系数 R² = %.4f。%s",
        y, g, aov_g[g, "Df"], aov_g["Residuals", "Df"], aov_g[g, "F value"],
        p_phrase(p_g), summary(fit_g)$sigma, summary(fit_g)$r.squared,
        if (!unequal) "方差齐时，等方差成组 t 检验与哑变量回归的均值差、95% 置信区间和 P 值完全一致，方差分析的 F 值等于 t 值的平方。" else "由于方差不齐，正式推断以 Welch t 检验结果为准，等方差一般线性模型结果仅作对照。"))
  } else if (!is.null(block)) {
    notes <- c(notes,
      sprintf("在随机区组设计一般线性模型中，控制区组因素 %s 后，处理因素 %s 的组间检验 F(%d, %d) = %.3f，%s，%s。模型残差标准误为 %.4f，决定系数 R² = %.4f。",
        block, g, aov_g[g, "Df"], aov_g["Residuals", "Df"], aov_g[g, "F value"], p_phrase(p_g),
        if (p_g < .05) "不同处理组间的均值存在统计学差异" else "不同处理组间的均值差异无统计学意义",
        summary(fit_g)$sigma, summary(fit_g)$r.squared),
      sprintf("区组因素 %s 先于处理因素入模，顺序检验 F(%d, %d) = %.3f，%s，%s。纳入区组后，残差标准误由忽略区组时的 %.4f 变为 %.4f，决定系数 R² 由 %.4f 变为 %.4f。",
        block, aov_g[block, "Df"], aov_g["Residuals", "Df"], aov_g[block, "F value"],
        p_phrase(aov_g[block, "Pr(>F)"]),
        if (aov_g[block, "Pr(>F)"] < .05) "区组间存在统计学差异，引入区组有助于分离区组变异" else "区组间差异无统计学意义",
        block_comp$Residual_SD[1], block_comp$Residual_SD[2], block_comp$R2[1], block_comp$R2[2]))
  } else {
    notes <- c(notes,
      sprintf("等方差单因素一般线性模型（等价于单因素方差分析）显示，%s 的组间检验 F(%d, %d) = %.3f，%s，%s。模型残差标准误为 %.4f，决定系数 R² = %.4f。",
        g, aov_g[g, "Df"], aov_g["Residuals", "Df"], aov_g[g, "F value"], p_phrase(p_g),
        if (p_g < .05) "各组均值存在统计学差异" else "各组均值差异无统计学意义",
        summary(fit_g)$sigma, summary(fit_g)$r.squared))
    if (!is.null(tukey_df)) {
      differences <- vapply(seq_len(nrow(tukey_df)), function(idx) {
        pair <- .split_pair(tukey_df$Contrast[idx], levels(df[[g]]))
        d_val <- tukey_df$diff[idx]
        p_txt <- tukey_df$P_fmt[idx]
        sprintf("%s，均值差（%s）为 %+.4g（95%% 置信区间 [%.4g, %.4g]，%s），%s",
                .cmp_phrase(pair[1], pair[2], d_val), tukey_df$Contrast[idx], d_val,
                tukey_df$lwr[idx], tukey_df$upr[idx], p_phrase(p_txt),
                if (.p_val(p_txt) < .05) "差异有统计学意义" else "差异无统计学意义")
      }, character(1))
      notes <- c(notes, paste0("采用 Tukey HSD 法进行两两多重比较。", paste(differences, collapse = "。"), "。"))
    }
  }
  report_text <- paste(notes, collapse = "\n\n")
  new_exam_res(
    module = "hw3_group",
    title = sprintf("%s（%s ~ %s）", ifelse(is.null(block), "分类变量与单因素一般线性模型", "随机区组设计一般线性模型"), y, paste(rhs_terms, collapse = " + ")),
    call_code = code_str,
    tables = list(
      group_summary = grp_summary,
      anova_table = aov_df,
      dummy_coefficients = tidy_lm_coefs(fit_g),
      block_vs_noblock = block_comp,
      tukey_hsd = tukey_df,
      design_matrix_head = mm_preview,
      ttest_glm_equivalence = eq
    ),
    plots = plots,
    report_text = report_text,
    models = list(glm = fit_g, no_block = fit_noblock)
  )
}
