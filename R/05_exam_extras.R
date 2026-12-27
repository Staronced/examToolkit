## ======================================================================
## 05_exam_extras.R — 课堂补充方法（不依赖额外 R 包，全部用 base R 手写实现）
##   1. 变量筛选：P 值向前 / 向后 / 逐步法，AIC 向前 / 向后 / 双向，最优子集
##   2. 偏相关系数矩阵（等价于 ppcor::pcor）
##   3. 两组比较：方差齐性 F 检验 + 成组 t 检验 与 GLM 的等价性
##   4. 协方差分析共同斜率手算：b = ΣLxy / ΣLxx，a_i = ȳ_i − b·x̄_i
##   5. 连续变量切分为组 vs 连续形式的 AIC 比较
## ======================================================================

# 样本量按模型实际采用的完整记录计算。
.regression_sample <- function(n, total) {
  if (n == total) return(sprintf("有效样本量为 %d。", n))
  sprintf("剔除 %d 条含缺失值的记录后，有效样本量为 %d。", total - n, n)
}

# 组名自然衔接辅助函数，避免“A药组 组”“方案A 组”等重复称呼。
.grp_label <- function(g) {
  g <- as.character(g)
  ifelse(grepl("(组|班|型|类)$|^方案", g), g, paste0(g, " 组"))
}

.fmt_num <- function(v) {
  vapply(v, function(x) {
    if (!is.finite(x)) return("NA")
    if (x == 0 || abs(x) >= 0.001) sprintf("%.4f", x) else sprintf("%.4g", x)
  }, character(1))
}

.split_pair <- function(contrast, levels = NULL) {
  if (grepl(" - ", contrast, fixed = TRUE)) {
    parts <- strsplit(contrast, " - ", fixed = TRUE)[[1]]
    if (length(parts) == 2L) return(parts)
  }
  if (length(levels)) {
    for (g1 in levels) {
      prefix <- paste0(g1, "-")
      if (startsWith(contrast, prefix)) {
        g2 <- substring(contrast, nchar(prefix) + 1L)
        if (g2 %in% levels) return(c(g1, g2))
      }
    }
  }
  parts <- strsplit(contrast, "-", fixed = TRUE)[[1]]
  if (length(parts) == 2L) trimws(parts) else c(contrast, "")
}

.cmp_phrase <- function(g1, g2, diff) {
  a <- .grp_label(g1)
  b <- .grp_label(g2)
  sp_b <- if (grepl("^[A-Za-z0-9]", b)) " " else ""
  if (!is.finite(diff) || abs(diff) < 1e-12) {
    return(sprintf("%s与%s%s几乎相等", a, sp_b, b))
  }
  word <- if (diff > 0) "高于" else "低于"
  sprintf("%s%s%s%s", a, word, sp_b, b)
}

.unbt <- function(v) gsub("`", "", v)

.fit_terms <- function(y, terms, data) {
  rhs <- if (length(terms) == 0L) "1" else paste(terms, collapse = " + ")
  stats::lm(stats::as.formula(paste(bt(y), "~", rhs)), data = data)
}

.model_row <- function(method, criterion, terms, fit) {
  sm <- summary(fit)
  data.frame(
    Method = method,
    Criterion = criterion,
    Selected = if (length(terms) == 0L) "(仅截距)" else paste(.unbt(terms), collapse = " + "),
    N_Vars = length(terms),
    R2 = round(sm$r.squared, 4),
    Adj_R2 = round(sm$adj.r.squared, 4),
    AIC = round(stats::AIC(fit), 3),
    BIC = round(stats::BIC(fit), 3),
    stringsAsFactors = FALSE
  )
}

## ---- 1a. P 值法（偏 F 检验；单自由度变量时与 t 检验 P 值相同，结果与 olsrr::ols_step_*_p 一致）----
.select_p <- function(data, y, x, direction = c("forward", "backward", "both"),
                      alpha_in = 0.05, alpha_out = 0.10, max_iter = 60L) {
  direction <- match.arg(direction)
  cand <- bt(x)
  cur <- if (direction == "backward") cand else character(0)
  steps <- list()
  log_step <- function(action, term, f, p) {
    fit_now <- .fit_terms(y, cur, data)
    steps[[length(steps) + 1L]] <<- data.frame(
      Step = length(steps) + 1L, Action = action, Variable = .unbt(term),
      F_value = round(f, 4), P_value = signif(p, 4), P_fmt = fmt_p(p),
      Model_After = if (length(cur) == 0L) "(仅截距)" else paste(.unbt(cur), collapse = " + "),
      Adj_R2 = round(summary(fit_now)$adj.r.squared, 4),
      AIC = round(stats::AIC(fit_now), 3),
      stringsAsFactors = FALSE
    )
  }
  try_add <- function() {
    pool <- setdiff(cand, cur)
    if (length(pool) == 0L) return(FALSE)
    a1 <- stats::add1(.fit_terms(y, cur, data), scope = pool, test = "F")
    a1 <- a1[rownames(a1) != "<none>", , drop = FALSE]
    pv <- a1[, "Pr(>F)"]
    if (all(is.na(pv))) return(FALSE)
    i <- which.min(pv)
    if (pv[i] >= alpha_in) return(FALSE)
    term <- pool[match(rownames(a1)[i], pool, nomatch = i)]
    cur <<- c(cur, term)
    log_step("引入 (enter)", term, a1[i, "F value"], pv[i])
    TRUE
  }
  try_drop <- function(min_keep = 0L) {
    if (length(cur) <= min_keep) return(FALSE)
    d1 <- stats::drop1(.fit_terms(y, cur, data), test = "F")
    d1 <- d1[rownames(d1) != "<none>", , drop = FALSE]
    pv <- d1[, "Pr(>F)"]
    if (all(is.na(pv))) return(FALSE)
    i <- which.max(pv)
    if (pv[i] <= alpha_out) return(FALSE)
    term <- cur[match(rownames(d1)[i], cur, nomatch = i)]
    cur <<- setdiff(cur, term)
    log_step("剔除 (remove)", term, d1[i, "F value"], pv[i])
    TRUE
  }
  it <- 0L
  repeat {
    it <- it + 1L
    if (it > max_iter) break
    changed <- switch(direction,
      forward  = try_add(),
      backward = try_drop(),
      both     = { a <- try_add(); d <- if (length(cur) > 1L) try_drop() else FALSE; a || d }
    )
    if (!changed) break
  }
  list(terms = cur, fit = .fit_terms(y, cur, data),
       steps = if (length(steps)) do.call(rbind, steps) else NULL)
}

## ---- 1b. AIC 法（stats::step）----
.select_aic <- function(data, y, x, direction = c("forward", "backward", "both")) {
  direction <- match.arg(direction)
  full <- .fit_terms(y, bt(x), data)
  scope_f <- stats::as.formula(paste("~", paste(bt(x), collapse = " + ")))
  fit <- if (direction == "forward") {
    stats::step(.fit_terms(y, character(0), data), scope = scope_f, direction = "forward", trace = 0)
  } else {
    stats::step(full, direction = direction, trace = 0)
  }
  list(terms = attr(stats::terms(fit), "term.labels"), fit = fit)
}

## ---- 1c. 最优子集（穷举全部 2^p − 1 个子集，指标与 leaps::regsubsets 一致）----
.best_subsets <- function(data, y, x, max_p = 12L) {
  p <- length(x)
  if (p < 2L || p > max_p) return(NULL)
  terms_all <- bt(x)
  full <- .fit_terms(y, terms_all, data)
  mse_full <- summary(full)$sigma^2
  n <- stats::nobs(full)
  rows <- list()
  for (k in seq_len(p)) {
    for (cmb in utils::combn(p, k, simplify = FALSE)) {
      tm <- terms_all[cmb]
      fit <- .fit_terms(y, tm, data)
      sm <- summary(fit)
      n_par <- length(stats::coef(fit))
      rows[[length(rows) + 1L]] <- data.frame(
        Size = k, Variables = paste(.unbt(tm), collapse = " + "),
        R2 = round(sm$r.squared, 4), Adj_R2 = round(sm$adj.r.squared, 4),
        Cp = round(stats::deviance(fit) / mse_full - (n - 2 * n_par), 3),
        Cp_Target = n_par,
        AIC = round(stats::AIC(fit), 3), BIC = round(stats::BIC(fit), 3),
        stringsAsFactors = FALSE
      )
    }
  }
  out <- do.call(rbind, rows)
  out <- out[order(out$Size, -out$Adj_R2), , drop = FALSE]
  best_tag <- function(col, fun) {
    v <- out[[col]]; i <- if (fun == "max") which.max(v) else which.min(v)
    tag <- rep("", nrow(out)); tag[i] <- col; tag
  }
  tags <- cbind(best_tag("Adj_R2", "max"), best_tag("Cp", "min"), best_tag("AIC", "min"), best_tag("BIC", "min"))
  out$Best_By <- apply(tags, 1, function(r) paste(r[nzchar(r)], collapse = ", "))
  rownames(out) <- NULL
  out
}

#' 变量筛选全家桶：返回汇总对比表、P 值法逐步记录、最优子集表
run_variable_selection <- function(data, y, x, alpha_in = 0.05, alpha_out = 0.10) {
  data <- data[stats::complete.cases(data[, c(y, x), drop = FALSE]), , drop = FALSE]
  full <- .fit_terms(y, bt(x), data)
  fw <- .select_p(data, y, x, "forward", alpha_in, alpha_out)
  bw <- .select_p(data, y, x, "backward", alpha_in, alpha_out)
  sw <- .select_p(data, y, x, "both", alpha_in, alpha_out)
  af <- .select_aic(data, y, x, "forward")
  ab <- .select_aic(data, y, x, "backward")
  as <- .select_aic(data, y, x, "both")
  bs <- .best_subsets(data, y, x)
  ord <- function(z) { z$terms <- z$terms[order(match(.unbt(z$terms), x))]; z }
  fw <- ord(fw); bw <- ord(bw); sw <- ord(sw); af <- ord(af); ab <- ord(ab); as <- ord(as)

  summ <- rbind(
    .model_row("全模型", "—", bt(x), full),
    .model_row("向前法 (P 值)", sprintf("α入 = %s", format(alpha_in)), fw$terms, fw$fit),
    .model_row("向后法 (P 值)", sprintf("α出 = %s", format(alpha_out)), bw$terms, bw$fit),
    .model_row("逐步法 (P 值)", sprintf("α入 = %s, α出 = %s", format(alpha_in), format(alpha_out)), sw$terms, sw$fit),
    .model_row("向前法 (AIC)", "step(direction='forward')", af$terms, af$fit),
    .model_row("向后法 (AIC)", "step(direction='backward')", ab$terms, ab$fit),
    .model_row("逐步法 (AIC)", "step() 默认 both", as$terms, as$fit)
  )
  if (!is.null(bs)) {
    for (crit in c("Adj_R2", "Cp", "BIC")) {
      i <- if (crit == "Adj_R2") which.max(bs[[crit]]) else which.min(bs[[crit]])
      tm <- bt(strsplit(bs$Variables[i], " + ", fixed = TRUE)[[1]])
      lab <- c(Adj_R2 = "调整 R² 最大", Cp = "Cp 最小", BIC = "BIC 最小")[[crit]]
      summ <- rbind(summ, .model_row("最优子集", lab, tm, .fit_terms(y, tm, data)))
    }
  }
  rownames(summ) <- NULL

  steps_p <- do.call(rbind, lapply(list(`向前法` = fw, `向后法` = bw, `逐步法` = sw), function(z) z$steps))
  if (!is.null(steps_p)) {
    steps_p <- cbind(Method = sub("\\.[0-9]+$", "", rownames(steps_p)), steps_p, stringsAsFactors = FALSE)
    rownames(steps_p) <- NULL
  }
  list(summary = summ, steps = steps_p, best_subsets = bs,
       fits = list(forward = fw$fit, backward = bw$fit, stepwise = sw$fit))
}

.selection_narrative <- function(sel, alpha_in, alpha_out) {
  s <- sel$summary[-1, , drop = FALSE]
  sets <- unique(s$Selected)
  agree <- if (length(sets) == 1L) {
    sprintf("全部筛选方法一致选出 %s。", sets)
  } else {
    tab <- vapply(sets, function(v) {
      k <- s$Selected == v
      paste0(s$Method[k], ifelse(grepl("最优子集", s$Method[k]), paste0("（", s$Criterion[k], "）"), ""), collapse = "、")
    }, character(1))
    paste0("各方法结果不完全一致，分别为", paste(sprintf("%s选出 %s", tab, names(tab)), collapse = "，"), "。")
  }
  cp_txt <- if (!is.null(sel$best_subsets)) {
    b <- sel$best_subsets[which.min(sel$best_subsets$Cp), ]
    sprintf("最优子集中 Mallows Cp 最小的模型为 %s（Cp = %.3f，越接近参数个数 p + 1 = %d 通常说明模型偏差越小）。", b$Variables, b$Cp, b$Cp_Target)
  } else ""
  paste0(
    sprintf("在变量筛选对比中（引入阈值 α入 = %s，剔除阈值 α出 = %s），", format(alpha_in), format(alpha_out)), agree, cp_txt,
    "P 值法的结果依赖所设阈值（需保持 α入 ≤ α出，防止变量反复进出）。赤池信息准则（AIC）对参数个数的惩罚较轻、倾向保留较多变量，贝叶斯信息准则（BIC）惩罚更重、倾向选择更简约的模型。",
    "若各方法选出的变量不同，可结合调整 R²、Mallows Cp、AIC 和变量的实际含义选择模型。"
  )
}

## ---- 2. 偏相关系数矩阵（控制其余全部变量；与 ppcor::pcor 相同）----
partial_cor_matrix <- function(data, vars) {
  vars <- vars[vapply(data[, vars, drop = FALSE], is.numeric, logical(1))]
  if (length(vars) < 3L) return(NULL)
  d <- data[stats::complete.cases(data[, vars, drop = FALSE]), vars, drop = FALSE]
  n <- nrow(d); gp <- length(vars) - 2L
  P <- solve(stats::cor(d))
  r <- -P / sqrt(outer(diag(P), diag(P)))
  diag(r) <- 1
  tval <- r * sqrt((n - 2 - gp) / (1 - r^2))
  pval <- 2 * stats::pt(-abs(tval), df = n - 2 - gp)
  diag(pval) <- 0
  to_df <- function(m, digits) cbind(Variable = vars, as.data.frame(round(m, digits), row.names = NULL), stringsAsFactors = FALSE)
  list(r = to_df(r, 4), p = to_df(pval, 4), n = n, gp = gp)
}

## ---- 3. 两组：方差齐性 F 检验 + t 检验 与 GLM 等价 ----
ttest_glm_equivalence <- function(data, y, g) {
  f <- data[[g]]
  if (nlevels(f) != 2L) return(NULL)
  fml <- make_formula(y, bt(g))
  vt <- stats::var.test(fml, data = data)
  tt <- stats::t.test(fml, data = data, var.equal = TRUE)
  tw <- stats::t.test(fml, data = data, var.equal = FALSE)
  fit <- stats::lm(fml, data = data)
  cf <- summary(fit)$coefficients[2, ]
  av <- stats::anova(fit)
  lv <- levels(f)
  diff_lab <- sprintf("%s − %s", lv[2], lv[1])
  data.frame(
    Method = c("方差齐性 F 检验 var.test", "成组 t 检验 (方差齐, var.equal=TRUE)",
               "Welch t 检验 (方差不齐)", sprintf("GLM 哑变量系数 lm(%s ~ %s)", y, g), "GLM 方差分析 F = t²"),
    Stat = c(sprintf("F(%d, %d) = %.4f", vt$parameter[1], vt$parameter[2], vt$statistic),
             sprintf("t(%g) = %.4f", tt$parameter, -tt$statistic),
             sprintf("t(%.2f) = %.4f", tw$parameter, -tw$statistic),
             sprintf("t(%d) = %.4f", stats::df.residual(fit), cf["t value"]),
             sprintf("F(1, %d) = %.4f", av["Residuals", "Df"], av[1, "F value"])),
    Diff_or_Effect = round(c(unname(vt$estimate), unname(diff(tt$estimate)), unname(diff(tw$estimate)),
                             cf["Estimate"], cf["Estimate"]), 4),
    CI_95 = c(sprintf("方差比 %.4f ~ %.4f", vt$conf.int[1], vt$conf.int[2]),
              sprintf("%.4f ~ %.4f", -tt$conf.int[2], -tt$conf.int[1]),
              sprintf("%.4f ~ %.4f", -tw$conf.int[2], -tw$conf.int[1]),
              paste(sprintf("%.4f", stats::confint(fit)[2, ]), collapse = " ~ "),
              "—"),
    P_value = signif(c(vt$p.value, tt$p.value, tw$p.value, cf["Pr(>|t|)"], av[1, "Pr(>F)"]), 4),
    P_fmt = fmt_p(c(vt$p.value, tt$p.value, tw$p.value, cf["Pr(>|t|)"], av[1, "Pr(>F)"])),
    Note = c(sprintf("%s / %s 两组方差之比", lv[1], lv[2]), rep(sprintf("均值差（%s）", diff_lab), 2L),
             paste("系数 =", diff_lab, "，截距 = 参考组均值"), "与成组 t 检验 P 值完全相同"),
    stringsAsFactors = FALSE
  )
}

## ---- 4. 共同斜率手算过程 ----
common_slope_table <- function(data, y, x, g) {
  lv <- levels(data[[g]])
  rows <- lapply(lv, function(v) {
    s <- data[data[[g]] == v, , drop = FALSE]
    xm <- mean(s[[x]]); ym <- mean(s[[y]])
    lxx <- sum((s[[x]] - xm)^2); lxy <- sum((s[[x]] - xm) * (s[[y]] - ym))
    data.frame(Group = v, N = nrow(s), X_Mean = xm, Y_Mean = ym, Lxx = lxx, Lxy = lxy,
               Group_Slope = lxy / lxx, stringsAsFactors = FALSE)
  })
  tb <- do.call(rbind, rows)
  b <- sum(tb$Lxy) / sum(tb$Lxx)
  tb$Common_Slope <- b
  tb$Common_Intercept <- tb$Y_Mean - b * tb$X_Mean
  tot <- data.frame(Group = "合计 Σ", N = sum(tb$N), X_Mean = mean(data[[x]]), Y_Mean = mean(data[[y]]),
                    Lxx = sum(tb$Lxx), Lxy = sum(tb$Lxy), Group_Slope = NA_real_,
                    Common_Slope = b, Common_Intercept = NA_real_, stringsAsFactors = FALSE)
  out <- rbind(tb, tot)
  num <- vapply(out, is.numeric, logical(1)) & names(out) != "N"
  out[num] <- lapply(out[num], function(z) round(z, 6))
  attr(out, "b") <- b
  out
}

## ---- 5. 连续变量切分为组 vs 连续形式 ----
.parse_break_sets <- function(txt) {
  if (is.null(txt) || !nzchar(trimws(txt))) return(list())
  sets <- strsplit(gsub("；", ";", gsub("，", ",", txt)), ";", fixed = TRUE)[[1]]
  out <- lapply(sets, function(s) sort(suppressWarnings(as.numeric(strsplit(trimws(s), "[, ]+")[[1]]))))
  out <- lapply(out, function(v) v[!is.na(v)])
  out[lengths(out) > 0]
}

run_hw3_cut <- function(data, y, x, break_sets, ref_level = NULL, right = TRUE,
                        data_name = "df") {
  df <- data[stats::complete.cases(data[, c(y, x), drop = FALSE]), c(y, x), drop = FALSE]
  if (x == y || !is.numeric(df[[x]]) || !is.numeric(df[[y]]) ||
      any(!is.finite(c(df[[x]], df[[y]]))) || length(unique(df[[x]])) < 2L) {
    stop("结局与切组变量应为不同的数值列，且切组变量应有变异。")
  }
  auto_breaks <- length(break_sets) == 0L
  if (auto_breaks) {
    ## 未指定切点：按样本中位数（2 组）与三分位数（3 组）自动切分
    q <- function(pr) unname(signif(stats::quantile(df[[x]], pr, type = 7), 4))
    break_sets <- unique(list(q(0.5), q(c(1, 2) / 3)))
  }
  fit_c <- stats::lm(make_formula(y, bt(x)), data = df)
  rows <- list(.model_row(sprintf("连续形式 %s", x), "1 个斜率参数", bt(x), fit_c))
  fits <- list(continuous = fit_c); grp_tabs <- list(); coef_tabs <- list(); aov_tabs <- list(); code <- character(0)
  code <- c(code, sprintf("AIC(lm(%s ~ %s, data = %s))", bt(y), bt(x), data_name))
  for (i in seq_along(break_sets)) {
    if (!length(break_sets[[i]]) || any(!is.finite(break_sets[[i]])) || anyDuplicated(break_sets[[i]])) {
      stop("第 ", i, " 套切点为空、重复或含非有限值，请指定有效切点。")
    }
    br <- c(-Inf, break_sets[[i]], Inf)
    col <- sprintf(".__cut%d__", i)
    df[[col]] <- cut(df[[x]], breaks = br, right = right)
    df[[col]] <- prepare_factor(df[[col]], ref = ref_level)
    df[[col]] <- droplevels(df[[col]])
    if (nlevels(df[[col]]) < 2L || nlevels(df[[col]]) >= nrow(df)) stop("第 ", i, " 套切点未形成可检验的分组。")
    fit_g <- stats::lm(stats::as.formula(paste(bt(y), "~", col)), data = df)
    lab <- sprintf("切点 %s (%d 组)", paste(break_sets[[i]], collapse = ","), nlevels(df[[col]]))
    r <- .model_row(sprintf("分组形式 %d", i), lab, col, fit_g)
    r$Selected <- sprintf("cut(%s, c(-Inf, %s, Inf))", x, paste(break_sets[[i]], collapse = ", "))
    r$N_Vars <- nlevels(df[[col]]) - 1L
    rows[[length(rows) + 1L]] <- r
    fits[[paste0("cut", i)]] <- fit_g
    av <- stats::anova(fit_g)
    aov_tabs[[i]] <- data.frame(Scheme = lab, Source = c(paste0(x, " 分组（组间）"), "残差（组内）"),
                                Df = av$Df, Sum_Sq = round(av$`Sum Sq`, 4), Mean_Sq = round(av$`Mean Sq`, 4),
                                F_value = c(round(av$`F value`[1], 4), NA), P_value = c(av$`Pr(>F)`[1], NA),
                                P_fmt = c(fmt_p(av$`Pr(>F)`[1]), ""), stringsAsFactors = FALSE)
    gs <- stats::aggregate(df[[y]], by = list(df[[col]]), FUN = function(z) c(N = length(z), Mean = mean(z), SD = stats::sd(z)))
    grp_tabs[[i]] <- data.frame(Scheme = lab, Group = as.character(gs[[1]]), round(as.data.frame(gs[[2]]), 4), stringsAsFactors = FALSE)
    ct <- tidy_lm_coefs(fit_g); ct$Term <- sub(col, paste0(x, "组"), ct$Term, fixed = TRUE)
    coef_tabs[[i]] <- cbind(Scheme = lab, ct, stringsAsFactors = FALSE)
    code <- c(code, sprintf("%s$grp%d <- cut(%s$%s, breaks = c(-Inf, %s, Inf), right = %s)", data_name, i, data_name, bt(x),
                            paste(break_sets[[i]], collapse = ", "), right),
              sprintf("fit%d <- lm(%s ~ grp%d, data = %s); summary(fit%d); anova(fit%d); AIC(fit%d)", i, bt(y), i, data_name, i, i, i))
  }
  comp <- do.call(rbind, rows)
  names(comp)[names(comp) == "N_Vars"] <- "N_Params_Slope"
  comp$Df_Model <- comp$N_Params_Slope
  comp$N_Params_Slope <- NULL
  rownames(comp) <- NULL
  best <- comp$Method[which.min(comp$AIC)]

  plots <- list()
  plots$hw3_cut <- exam_plot(function() {
    graphics::par(mar = c(4.4, 4.4, 2.5, 1.2), las = 1, tcl = -0.3, mgp = c(2.4, 0.65, 0), cex = 0.9,
                  bg = .toolkit_palette$bg)
    graphics::plot(df[[x]], df[[y]], pch = 19, col = grDevices::adjustcolor(.toolkit_palette$grey, 0.45),
                   xlab = x, ylab = y, main = sprintf("%s 连续与分组拟合对比（AIC 最小为 %s）", x, best))
    xs <- seq(min(df[[x]]), max(df[[x]]), length.out = 200)
    nd <- stats::setNames(data.frame(xs), x)
    graphics::lines(xs, stats::predict(fit_c, nd), lwd = 2.4, col = .toolkit_palette$blue)
    pal <- c(.toolkit_palette$amber, .toolkit_palette$teal, .toolkit_palette$red, "#6B5B95")
    for (i in seq_along(break_sets)) {
      br <- c(-Inf, break_sets[[i]], Inf)
      nd2 <- stats::setNames(data.frame(cut(xs, br, right = right)), sprintf(".__cut%d__", i))
      nd2[[1]] <- factor(nd2[[1]], levels = levels(df[[sprintf(".__cut%d__", i)]]))
      graphics::lines(xs, stats::predict(fits[[paste0("cut", i)]], nd2), lwd = 2.2, type = "s", col = pal[(i - 1) %% 4 + 1])
    }
    graphics::legend("topleft", c("连续形式", vapply(break_sets, function(b) paste0("切点 ", paste(b, collapse = ",")), "")),
                     col = c(.toolkit_palette$blue, pal[(seq_along(break_sets) - 1) %% 4 + 1]), lwd = 2.3, bty = "n", cex = 0.85)
  }, width = 7.6, height = 4.6)

  slope <- tidy_lm_coefs(fit_c)[2, ]
  gap <- diff(sort(comp$AIC)[1:2])
  slope_dir <- if (slope$Estimate > 0) "增加" else if (slope$Estimate < 0) "减少" else "基本不变"
  slope_effect <- if (slope$Estimate == 0) {
    sprintf("%s 的均值预计基本不变", y)
  } else {
    sprintf("%s 的均值预计%s %.4g 个单位", y, slope_dir, abs(slope$Estimate))
  }
  schemes <- vapply(seq_along(aov_tabs), function(i) {
    a <- aov_tabs[[i]]
    means <- grp_tabs[[i]]
    sprintf("按%s划分时，各组 %s 均值依次为 %s，组间方差分析 F(%d, %d) = %.3f，%s，%s，AIC = %.3f。",
            a$Scheme[1], y, paste(sprintf("%s 组 %.4g", means$Group, means$Mean), collapse = "、"),
            a$Df[1], a$Df[2], a$F_value[1], p_phrase(a$P_value[1]),
            if (a$P_value[1] < .05) "各组均值存在统计学差异" else "各组均值差异无统计学意义",
            comp$AIC[i + 1L])
  }, character(1))
  report_text <- paste(c(
    sprintf("在连续自变量线性模型中，%s 每增加 1 个单位，%s（斜率 b = %+.4g，95%% 置信区间 [%.4g, %.4g]，t = %.3f，%s，差异%s），赤池信息准则（AIC，数值越小通常拟合与简洁度平衡越好）为 %.3f。",
      x, slope_effect, slope$Estimate, slope$CI_low, slope$CI_high, slope$t_value, p_phrase(slope$P_value),
      if (slope$P_value < .05) "有统计学意义" else "无统计学意义", comp$AIC[1]),
    paste0(if (auto_breaks) "分组方案按样本分位数自动划定，" else "分组方案按指定切点划定，",
      if (right) "切点边界值归入较低组。" else "切点边界值归入较高组。",
      "各分组模型均以第一组为参考组，截距对应参考组均值，其余哑变量系数表示对应组相对参考组的均值差。"),
    schemes,
    sprintf("综合比较各模型的 AIC，%s 的 AIC 最小，比次优模型低 %.3f。%s", best, gap,
      if (gap < 2) "两者 AIC 差值小于 2，拟合表现相近，建议优先保留连续变量形式以避免丢失组内信息。" else
        if (grepl("连续", best)) "连续形式拟合明显更优，说明将连续变量强行切组会损失组内变异信息。" else
          "分组形式拟合更优，提示自变量与因变量之间可能存在非线性关系。")
  ), collapse = "\n\n")

  new_exam_res(
    module = "hw3_cut",
    title = sprintf("连续变量分组 vs 连续形式比较 (%s ~ %s)", y, x),
    call_code = paste(code, collapse = "\n"),
    tables = list(
      cut_vs_continuous = comp,
      cut_group_summary = do.call(rbind, grp_tabs),
      cut_oneway_anova = do.call(rbind, aov_tabs),
      cut_dummy_coefficients = do.call(rbind, coef_tabs),
      continuous_coefficients = tidy_lm_coefs(fit_c)
    ),
    plots = plots,
    report_text = report_text,
    models = fits
  )
}

## ======================================================================
## 6. 协方差分析共用：平行性检验 / 各组斜率 / 调整前后对比（课件第三讲 p20–25）
## ======================================================================
.peq <- function(p) { f <- fmt_p(p); ifelse(grepl("^<", f), f, paste("=", f)) }

#' 平行性检验（嵌套模型 F 检验，同课件 anova(m_add, m_int)）+ 各组斜率与共同斜率
ancova_parallel <- function(df, y, g, x) {
  m_add <- stats::lm(stats::as.formula(paste(bt(y), "~", bt(g), "+", bt(x))), data = df)
  m_int <- stats::lm(stats::as.formula(paste(bt(y), "~", bt(g), "*", bt(x))), data = df)
  av <- stats::anova(m_add, m_int)
  if (!is.finite(av$`Pr(>F)`[2])) stop("平行性检验不可估计，请检查组内变异和残差自由度。")
  test <- data.frame(
    Model = c(sprintf("① 共同斜率  %s ~ %s + %s", y, g, x), sprintf("② 各组斜率  %s ~ %s * %s", y, g, x)),
    Res_Df = av$Res.Df, RSS = round(av$RSS, 4),
    Df = c(NA, av$Df[2]), Sum_Sq = c(NA, round(av$`Sum of Sq`[2], 4)),
    F_value = c(NA, round(av$F[2], 4)), P_fmt = c("", fmt_p(av$`Pr(>F)`[2])),
    stringsAsFactors = FALSE
  )
  lv <- levels(df[[g]])
  tb <- do.call(rbind, lapply(lv, function(v) {
    s <- df[df[[g]] == v, , drop = FALSE]
    xm <- mean(s[[x]]); ym <- mean(s[[y]])
    lxx <- sum((s[[x]] - xm)^2); lxy <- sum((s[[x]] - xm) * (s[[y]] - ym))
    bi <- lxy / lxx
    se <- if (nrow(s) > 2) sqrt(sum((s[[y]] - ym - bi * (s[[x]] - xm))^2) / (nrow(s) - 2) / lxx) else NA_real_
    data.frame(Group = v, N = nrow(s), X_Mean = xm, Y_Mean = ym, Lxx = lxx, Lxy = lxy,
               Group_Slope = bi, Slope_SE = se, stringsAsFactors = FALSE)
  }))
  tb$协变量最小值 <- as.numeric(tapply(df[[x]], df[[g]], min))
  tb$协变量最大值 <- as.numeric(tapply(df[[x]], df[[g]], max))
  b <- sum(tb$Lxy) / sum(tb$Lxx)
  cf <- summary(m_add)$coefficients
  se_b <- cf[nrow(cf), 2]; p_b <- cf[nrow(cf), 4]
  tb$Common_Intercept <- tb$Y_Mean - b * tb$X_Mean
  tot <- data.frame(Group = "合计 → 共同斜率 b = ΣLxy / ΣLxx", N = sum(tb$N), X_Mean = mean(df[[x]]),
                    Y_Mean = mean(df[[y]]), Lxx = sum(tb$Lxx), Lxy = sum(tb$Lxy),
                    Group_Slope = b, Slope_SE = se_b, Common_Intercept = NA_real_, stringsAsFactors = FALSE)
  tot$协变量最小值 <- min(df[[x]])
  tot$协变量最大值 <- max(df[[x]])
  slopes <- rbind(tb, tot)
  for (cc in c("X_Mean", "Y_Mean", "Lxx", "Lxy", "Common_Intercept")) slopes[[cc]] <- round(slopes[[cc]], 4)
  for (cc in c("Group_Slope", "Slope_SE")) slopes[[cc]] <- round(slopes[[cc]], 6)
  list(test = test, slopes = slopes, b = b, se_b = se_b, p_b = p_b,
       F = av$F[2], p = av$`Pr(>F)`[2], m_add = m_add, m_int = m_int)
}

#' 调整前后对比：粗差（y ~ g）、连续协变量调整（y ~ g + x）、可选协变量切组调整（y ~ g + cut(x)）
#' cut_breaks: NULL = 不做切组；numeric(0) = 按三分位数切 3 组；数值向量 = 自定义切点
ancova_effect_compare <- function(df, y, g, x, m_crude, m_add, cut_breaks = NULL, right = TRUE) {
  lv <- levels(df[[g]]); k <- length(lv)
  pick <- function(m) summary(m)$coefficients[2:k, 1:2, drop = FALSE]
  cr <- pick(m_crude); ad <- pick(m_add)
  eff <- data.frame(Contrast = paste(lv[-1], "-", lv[1]),
                    Crude_Diff = cr[, 1], Crude_SE = cr[, 2],
                    Adj_Diff = ad[, 1], Adj_SE = ad[, 2],
                    Diff_Change_Pct = ifelse(abs(cr[, 1]) < 1e-10, NA_real_, 100 * (ad[, 1] - cr[, 1]) / cr[, 1]),
                    SE_Change_Pct = 100 * (ad[, 2] / cr[, 2] - 1),
                    stringsAsFactors = FALSE, row.names = NULL)
  fits <- list(m_crude, m_add)
  labs <- c(sprintf("未调整  %s ~ %s", y, g), sprintf("协变量连续  %s ~ %s + %s", y, g, x))
  cut_info <- NULL
  if (!is.null(cut_breaks)) {
    auto <- length(cut_breaks) == 0L
    brks <- if (auto) unname(signif(stats::quantile(df[[x]], c(1, 2) / 3), 4)) else sort(cut_breaks)
    if (anyDuplicated(brks) || !all(is.finite(brks))) stop("协变量切点重复或无效，请指定不同的切点。")
    xc <- droplevels(cut(df[[x]], c(-Inf, brks, Inf), right = right))
    if (nlevels(xc) < 2L) stop("协变量切点未形成两个有效组，请调整切点。")
    df$.__xcut__ <- xc
    m_cut <- stats::lm(stats::as.formula(paste(bt(y), "~", bt(g), "+ .__xcut__")), data = df)
    if (anyNA(stats::coef(m_cut))) stop("切组与原组别共线，请更换切点或按连续协变量调整。")
    ct <- pick(m_cut)
    eff$Cut_Diff <- ct[, 1]; eff$Cut_SE <- ct[, 2]; eff$Cut_minus_Cont <- ct[, 1] - ad[, 1]
    fits[[3]] <- m_cut
    labs[3] <- sprintf("协变量切 %d 组  %s ~ %s + %s分组", nlevels(xc), y, g, x)
    cut_info <- list(breaks = brks, auto = auto, n = table(xc), k = nlevels(xc), model = m_cut)
  }
  num <- setdiff(names(eff), "Contrast")
  eff[num] <- lapply(eff[num], function(z) round(z, 4))
  eff$Diff_Change_Pct <- round(eff$Diff_Change_Pct, 1); eff$SE_Change_Pct <- round(eff$SE_Change_Pct, 1)
  fit <- data.frame(Model = labs,
                    Res_Df = vapply(fits, stats::df.residual, numeric(1)),
                    R2 = round(vapply(fits, function(m) summary(m)$r.squared, numeric(1)), 4),
                    Residual_SD = round(vapply(fits, function(m) summary(m)$sigma, numeric(1)), 4),
                    AIC = round(vapply(fits, stats::AIC, numeric(1)), 3),
                    stringsAsFactors = FALSE)
  list(effects = eff, fit = fit, cut = cut_info)
}

#' 平行性图：虚线 = 各组单独斜率，实线 = 共同斜率（课件 p21「图上看一眼，更可靠」）
plot_ancova_parallel <- function(df, y, g, x, pa) {
  exam_plot(function() {
    graphics::par(mar = c(4.4, 4.4, 2.6, 1.2), las = 1, tcl = -0.3, mgp = c(2.4, 0.65, 0),
                  cex = 0.9, bg = .toolkit_palette$bg)
    lv <- levels(df[[g]]); k <- length(lv)
    pal <- rep_len(c(.toolkit_palette$blue, .toolkit_palette$amber, .toolkit_palette$teal,
                     .toolkit_palette$red, "#6B5B95"), k)
    graphics::plot(df[[x]], df[[y]], type = "n", xlab = x, ylab = y,
                   main = sprintf("平行性检验 %s（实线 = 共同斜率，虚线 = 各组单独斜率）", p_phrase(pa$p)),
                   cex.main = 0.95)
    sl <- pa$slopes
    for (i in seq_len(k)) {
      s <- df[df[[g]] == lv[i], , drop = FALSE]
      graphics::points(s[[x]], s[[y]], pch = 16, cex = 0.6, col = grDevices::adjustcolor(pal[i], alpha.f = 0.4))
      xs <- range(s[[x]])
      graphics::lines(xs, sl$Y_Mean[i] + sl$Group_Slope[i] * (xs - sl$X_Mean[i]), col = pal[i], lwd = 1.6, lty = 2)
      graphics::lines(xs, sl$Common_Intercept[i] + pa$b * xs, col = pal[i], lwd = 2.4)
    }
    graphics::legend("topleft", sprintf("%s斜率 b_i = %.4f", .grp_label(lv), sl$Group_Slope[seq_len(k)]),
                     col = pal, lwd = 2.4, bty = "n", cex = 0.8,
                     title = sprintf("共同斜率 b = %.4f", pa$b), title.adj = 0)
  }, width = 7.6, height = 4.8)
}

.p_val <- function(p) suppressWarnings(as.numeric(gsub("^< *", "", as.character(p))))

# 交互模型下的组间差必须指定协变量值。仅在各组实测区间的交集中取值，
# 全部探查点及全部组对作为一个比较族进行 Holm 校正。
ancova_conditional <- function(df, g, x, pa) {
  groups <- levels(df[[g]])
  lower <- max(tapply(df[[x]], df[[g]], min))
  upper <- min(tapply(df[[x]], df[[g]], max))
  note <- sprintf("分组与协变量 %s 的交互项检验结果为 F(%d, %d) = %.3f，%s，交互作用有统计学意义，各组斜率不平行（各组斜率依次为 %s）。此时组间均值差随 %s 取值不同而变化，应采用含交互项的模型在特定协变量水平下分别报告组间差。",
    x, pa$test$Df[2], pa$test$Res_Df[2], pa$F, p_phrase(pa$p),
    paste(sprintf("%s %.4f", .grp_label(groups), pa$slopes$Group_Slope[seq_along(groups)]), collapse = "、"), x)
  if (lower > upper) {
    return(list(note = c(note, sprintf("各组协变量 %s 的实测取值范围没有共同交集，无法在观测范围内于同一协变量水平下直接比较各组均值，若强行比较将涉及外推。", x))))
  }
  at <- unique(c(lower, (lower + upper)/2, upper))
  fit <- pa$m_int
  df_res <- stats::df.residual(fit)
  pairs <- utils::combn(seq_along(groups), 2L)
  compare_at <- function(value) {
    nd <- data.frame(grp = factor(groups, levels = groups), cov = value)
    names(nd) <- c(g, x)
    mm <- stats::model.matrix(stats::delete.response(stats::terms(fit)), nd, contrasts.arg = fit$contrasts)
    means <- drop(mm %*% stats::coef(fit))
    first <- pairs[1, ]
    last <- pairs[2, ]
    contrast <- mm[last, , drop = FALSE] - mm[first, , drop = FALSE]
    se <- sqrt(rowSums((contrast %*% stats::vcov(fit)) * contrast))
    estimate <- means[last] - means[first]
    margin <- stats::qt(.975, df_res) * se
    data.frame(协变量值 = value, Contrast = paste(groups[last], "-", groups[first]),
               前组均值 = means[last], 后组均值 = means[first], Adj_Diff = estimate, SE = se,
               CI_low = estimate - margin, CI_high = estimate + margin,
               P_value = 2 * stats::pt(-abs(estimate / se), df_res), row.names = NULL)
  }
  results <- do.call(rbind, lapply(at, compare_at))
  results$Holm_P <- stats::p.adjust(results$P_value, "holm")
  details <- vapply(seq_len(nrow(results)), function(idx) {
    pr <- .split_pair(results$Contrast[idx], groups)
    sprintf("当 %s = %.3f 时，%s，组间差（%s）为 %+.3f（逐项 95%% 置信区间 [%.3f, %.3f]，Holm 校正后 %s），%s",
            x, results$协变量值[idx], .cmp_phrase(pr[1], pr[2], results$Adj_Diff[idx]),
            results$Contrast[idx], results$Adj_Diff[idx], results$CI_low[idx], results$CI_high[idx],
            p_phrase(results$Holm_P[idx]),
            if (results$Holm_P[idx] < .05) "差异有统计学意义" else "差异无统计学意义")
  }, character(1))
  if (length(details) > 9L) details <- details[order(results$Holm_P)[1:6]]
  label <- if (nrow(results) > 9L) "以下列出校正 P 值最小的六项，完整结果见表。" else ""
  note <- c(note, sprintf("各组协变量 %s 的共同观测范围为 %.3f 至 %.3f，在该范围的两端及中点分别比较各组均值，并对全部比较的 P 值作 Holm 多重校正。%s%s。",
                          x, lower, upper, label, paste(details, collapse = "。")))
  list(table = results, note = note)
}

.check_ancova <- function(df, y, g, x) {
  if (!is.numeric(df[[y]]) || !is.numeric(df[[x]]) || any(!is.finite(c(df[[y]], df[[x]])))) {
    stop("因变量与协变量须为有限数值。")
  }
  if (nlevels(df[[g]]) < 2L) stop("完整样本须有至少两个组。")
  by_group <- split(df[[x]], df[[g]])
  constant <- names(by_group)[vapply(by_group, function(z) length(unique(z)) < 2, logical(1))]
  if (length(constant)) stop("以下组内的协变量没有变异，无法估计斜率，请检查 ", paste(constant, collapse = "、"), "。")
  if (nrow(df) <= 2 * nlevels(df[[g]])) stop("交互模型没有剩余自由度，请检查样本量和分组。")
}

.ancova_overlap <- function(df, g, x) {
  if (any(tapply(df[[x]], df[[g]], min) > mean(df[[x]])) ||
      any(tapply(df[[x]], df[[g]], max) < mean(df[[x]]))) {
    return(sprintf("需注意，协变量 %s 的总体均值超出部分组的实测范围，对应组的调整均值涉及外推，解读时应谨慎。", x))
  }
  NULL
}
