## 《因子分析》12–31 页。始终按标准化指标建模，区分模式矩阵、结构矩阵和得分系数。
fa_method_names <- c(pc = "主成分法", pa = "主因子法", ml = "极大似然法", minres = "最小残差法")
fa_rotation_names <- c(none = "不旋转", varimax = "方差最大正交旋转", promax = "Promax 斜交旋转")

# 用复相关系数平方（SMC）初始化，按课程脚本逐次检查共同度最大绝对改变量。
fa_pa_fit <- function(R, smc, k, tol, max_iter) {
  reduced <- R
  h2 <- smc
  change <- numeric(max_iter)
  largest <- numeric(max_iter)
  for (i in seq_len(max_iter)) {
    diag(reduced) <- h2
    eig <- eigen(reduced, symmetric = TRUE)
    if (eig$values[k] <= 0) {
      stop(sprintf("第 %d 次迭代时，第 %d 个约化特征值为 %.4g，无法提取实数载荷。请减少因子数或改用其他提取法。",
                   i, k, eig$values[k]))
    }
    L <- sweep(eig$vectors[, seq_len(k), drop = FALSE], 2, sqrt(eig$values[seq_len(k)]), "*")
    updated <- rowSums(L^2)
    change[i] <- max(abs(updated - h2))
    largest[i] <- max(updated)
    h2 <- updated
    if (change[i] < tol) break
  }
  diag(reduced) <- h2
  trace <- data.frame(迭代 = seq_len(i), 共同度最大变化 = change[seq_len(i)], 最大共同度 = largest[seq_len(i)])
  list(L = L, reduced = reduced, trace = trace, converged = change[i] < tol)
}

fa_ml_fit <- function(d, k, lower) {
  p <- ncol(d$R)
  dof <- ((p - k)^2 - p - k) / 2
  if (p < 3 || dof < 0) stop(sprintf("%d 项指标无法用极大似然法估计 %d 个因子。请减少因子个数。", p, k))
  fit <- stats::factanal(covmat = d$R, n.obs = d$n, factors = k, rotation = "none", control = list(lower = lower))
  testable <- dof > 0 && isTRUE(d$n - 1 > (2 * p + 5 + 4 * k) / 6)
  test <- data.frame(因子数 = k, 自由度 = dof, 卡方 = if (testable) unname(fit$STATISTIC) else NA_real_,
                     P值 = if (testable) unname(fit$PVAL) else NA_real_,
                     特殊方差触及下界 = any(fit$uniquenesses <= lower + 1e-7))
  list(L = unclass(fit$loadings), test = test, converged = fit$converged)
}

# 提取方法间只对照同一批样本和因子数。备选解失败时标出原因，主分析仍按用户指定执行。
fa_extract <- function(method, d, smc, k, axes, tol, max_iter, lower) {
  R <- d$R
  if (method == "pc") return(list(L = axes$C[, seq_len(k), drop = FALSE], converged = TRUE))
  if (is.null(smc)) stop("相关阵不可逆，请先检查重复指标或减少变量。")
  if (method == "pa") return(fa_pa_fit(R, smc, k, tol, max_iter))
  if (method == "ml") return(fa_ml_fit(d, k, lower))
  if (method == "minres") {
    fit <- psych::fa(R, nfactors = k, n.obs = d$n, rotate = "none", fm = "minres", scores = "none")
    return(list(L = unclass(fit$loadings), converged = TRUE))
  }
  stop("提取方法应选 pc、pa、ml 或 minres。")
}

fa_fit_row <- function(fit, R, method) {
  label <- fa_method_names[[method]]
  if (inherits(fit, "error")) {
    return(data.frame(提取法 = label, 累计百分比 = NA_real_, 最大绝对残差 = NA_real_,
                      非对角残差均方根 = NA_real_, 状态 = conditionMessage(fit)))
  }
  residual <- (R - tcrossprod(fit$L))[upper.tri(R)]
  status <- if (!fit$converged) "未收敛" else if (any(rowSums(fit$L^2) >= 1)) "共同度达到或超过 1" else "完成"
  data.frame(提取法 = label, 累计百分比 = 100 * sum(fit$L^2) / ncol(R),
             最大绝对残差 = max(abs(residual)), 非对角残差均方根 = sqrt(mean(residual^2)), 状态 = status)
}

fa_comparisons <- function(fits, d, k, axes, smc, lower, alpha) {
  rows <- list()
  for (key in names(fits)) rows[[key]] <- fa_fit_row(fits[[key]], d$R, key)
  tables <- list(提取方法对照 = do.call(rbind, rows))
  text <- NULL
  ml_brief <- NULL
  pa <- fits$pa
  if (!is.null(pa) && !inherits(pa, "error")) {
    first <- d$R
    diag(first) <- smc
    last <- eigen(pa$reduced, symmetric = TRUE, only.values = TRUE)$values
    tables$主因子法迭代 <- pa$trace
    tables$末次约化相关阵 <- dr_table(pa$reduced)
    tables$特征值对照 <- data.frame(序号 = seq_along(last), 原相关阵 = axes$values,
                                 初始约化阵 = eigen(first, symmetric = TRUE, only.values = TRUE)$values,
                                 末次约化阵 = last, 差值 = axes$values - last)
    note <- if (pa$converged) "收敛" else "未收敛"
    if (any(rowSums(pa$L^2) >= 1)) note <- paste0(note, "，存在 Heywood 异常解")
    text <- sprintf("主因子法以复相关系数平方为初始共同度，迭代 %d 次后%s。用共同度替代相关阵对角线上的 1，扣除特殊方差后，前 %d 个特征值之和从 %.3f 变为 %.3f。",
                    nrow(pa$trace), note, k, sum(axes$values[seq_len(k)]), sum(last[seq_len(k)]))
  }
  ml <- fits$ml
  if (!is.null(ml) && !inherits(ml, "error")) {
    test <- ml$test
    tests <- list(test)
    # 相邻因子数的似然比检验分别针对各自模型，不是模型之间的差异检验。
    for (m in setdiff(unique(c(1, k - 1, k + 1)), c(0, k))) {
      if (m >= ncol(d$R)) next
      neighbor <- tryCatch(fa_ml_fit(d, m, lower), error = function(e) NULL)
      if (!is.null(neighbor)) tests <- c(tests, list(neighbor$test))
    }
    all_tests <- do.call(rbind, tests)
    tables$极大似然拟合检验 <- all_tests[order(all_tests$因子数), ]
    if (is.na(test$P值)) {
      ml_brief <- if (test$自由度 == 0) sprintf("%d 因子模型的自由度为 0，无法检验拟合优度。", k) else
        "样本量未知或不足，未做似然比检验。"
    } else {
      decision <- if (test$P值 < alpha) sprintf("拒绝“%d 个因子足以解释总体相关结构”的假设", k) else
        sprintf("未拒绝“%d 个因子足以解释总体相关结构”的假设", k)
      level <- if (alpha == .05) "" else sprintf("（α = %g）", alpha)
      ml_brief <- sprintf("极大似然法拟合检验 χ²(%d) = %.2f，%s%s，%s。", test$自由度, test$卡方, p_phrase(test$P值), level, decision)
      if (test$特殊方差触及下界) ml_brief <- paste0(ml_brief, "特殊方差触及下界，卡方近似可能失准。")
    }
    text <- c(text, if (is.na(test$P值)) ml_brief else paste0("在多元正态假设下，", ml_brief))

  }
  list(tables = tables, text = text, ml_brief = ml_brief)
}

# 保留旋转、列排序、轴符号变化的完整变换，便于复核模型重建与得分。
fa_rotate <- function(L, rotation, normalize, flip) {
  k <- ncol(L)
  T <- diag(k)
  if (rotation != "none") {
    if (any(rowSums(L^2) < 1e-16) && (normalize || rotation == "promax"))
      stop("存在共同度为零的变量，请关闭 Kaiser 标准化或选择不旋转。")
    fit <- switch(rotation, varimax = stats::varimax(L, normalize = normalize),
                  promax = stats::promax(L), stop("旋转方式应选 none、varimax 或 promax。"))
    T <- fit$rotmat
  }
  # 对斜交解，模式系数乘因子相关阵才是结构载荷。
  pattern <- L %*% T
  phi <- solve(crossprod(T))
  order_cols <- order(colSums(pattern * (pattern %*% phi)), decreasing = TRUE)
  T <- T[, order_cols, drop = FALSE]
  pattern <- pattern[, order_cols, drop = FALSE]
  negative <- apply(pattern, 2, function(v) v[which.max(abs(v))]) < 0
  if (length(flip)) {
    if (!all(flip %in% seq_len(k))) stop("翻转的因子编号超出所选个数。")
    negative[flip] <- !negative[flip]
  }
  T[, negative] <- -T[, negative, drop = FALSE]
  dimnames(T) <- list(colnames(L), paste0("F", seq_len(k)))
  pattern <- L %*% T
  phi <- solve(crossprod(T))
  structure <- pattern %*% phi
  common <- tcrossprod(structure, pattern)
  list(T = T, pattern = pattern, phi = phi, structure = structure, common = common, h2 = diag(common))
}

fa_loadings_text <- function(rot, labels, cutoff, factor_names, h2_limit, rotation) {
  L <- rot$pattern
  if (length(factor_names) && length(factor_names) != ncol(L)) stop("请逐个填写因子名称，或将命名栏留空。")
  if (!length(factor_names)) factor_names <- rep("", ncol(L))
  count <- rowSums(abs(L) >= cutoff)
  principal <- max.col(abs(L), ties.method = "first")
  text <- brief <- character(ncol(L))
  for (j in seq_len(ncol(L))) {
    qualified <- which(abs(L[, j]) >= cutoff)
    sorted <- qualified[order(abs(L[qualified, j]), decreasing = TRUE)]
    name <- paste0(colnames(L)[j], if (nzchar(factor_names[j])) paste0("（", factor_names[j], "）"))
    if (!length(sorted)) {
      brief[j] <- sprintf("%s 无绝对载荷达到 %g 的指标", name, cutoff)
      text[j] <- paste0(brief[j], "，单独命名的依据较弱。")
      next
    }
    terms <- sprintf("%s %+.3f", labels[sorted], L[sorted, j])
    strength <- if (sum(principal[qualified] == j) < 2) "以该因子为主的指标不足两项。" else
      if (any(L[sorted, j] < 0) && any(L[sorted, j] > 0)) "正负载荷反映两组指标的相反变化。" else ""
    text[j] <- sprintf("%s 的主要载荷为 %s。%s", name, dr_names(terms), strength)
    main <- head(sorted, if (ncol(L) <= 3) 2L else 1L)
    brief[j] <- paste0(name, " 的主要载荷为 ", paste(sprintf("%s %+.2f", labels[main], L[main, j]), collapse = "、"))
  }
  low <- labels[rot$h2 < h2_limit]
  cross <- labels[count > 1]
  weak <- labels[count == 0]
  crossing <- if (length(cross)) paste0(dr_names(cross), "存在交叉载荷。") else
    if (ncol(L) > 1) "各指标均无交叉载荷。" else ""
  common <- if (length(low)) sprintf("%s的共同度低于 %g。", dr_names(low), h2_limit) else
    sprintf("各项共同度均不低于 %g。", h2_limit)
  detail <- paste0(crossing, if (length(weak)) paste0(dr_names(weak), "在各因子上的载荷绝对值均小于 ", cutoff, "。"), common)
  if (rotation == "promax") {
    peak <- max(abs(rot$phi[upper.tri(rot$phi)]))
    detail <- paste0(detail, sprintf("因子间最大绝对相关为 %.3f。", peak))
  }
  tab <- data.frame(变量 = rownames(L), 主要因子 = ifelse(count == 0, "未达阈值", colnames(L)[principal]),
                    主系数 = L[cbind(seq_len(nrow(L)), principal)], 达标载荷数 = count,
                    共同度 = rot$h2, 特殊方差 = 1 - rot$h2, row.names = NULL)
  if (length(cross) > 3L) crossing <- sprintf("共有 %d 项存在交叉载荷。", length(cross))
  if (length(low) > 3L) common <- sprintf("共有 %d 项的共同度低于 %g。", length(low), h2_limit)
  list(table = tab, text = c(text, detail), brief = paste0(paste(brief, collapse = "，"), "。"),
       structure = paste0(crossing, common))
}

fa_scores <- function(d, rot, method, ss, valid, rotation) {
  if (!valid) return(list())
  L <- rot$pattern
  if (method == "regression") {
    if (rcond(d$R) < 1e-12) return(list(text = "相关阵接近奇异，未用其逆矩阵估计回归法得分。"))
    weights <- solve(d$R, rot$structure)
    label <- "回归法（Thomson）"
  } else if (method == "bartlett") {
    if (any(1 - rot$h2 < 1e-10)) return(list(text = "特殊方差接近零，Bartlett 得分权重不稳定，略去得分。"))
    precision_L <- L / (1 - rot$h2)
    weights <- precision_L %*% solve(crossprod(L, precision_L))
    label <- "Bartlett 加权最小二乘法"
  } else stop("得分方法应选 regression 或 bartlett。")
  rhs <- dr_equations(weights, paste0("标准化(", rownames(L), ")"))
  tables <- list(得分系数 = dr_table(weights), 得分方程 = data.frame(因子 = names(rhs), 线性组合 = rhs))
  text <- sprintf("采用%s估计因子得分，得分系数对应标准化后的指标。", label)
  if (!is.null(d$x)) {
    scores <- scale(d$x) %*% weights
    tables$个体得分 <- data.frame(d$keys, scores)
    if (rotation != "promax") {
      score <- drop(scores %*% (ss / sum(ss)))
      tables$个体得分$加权得分 <- score
      tables$个体得分$加权排名 <- rank(-score)
      if (ncol(L) > 1) text <- paste0(text, "将各因子的方差贡献率归一化，作为综合得分的权重。")
    } else text <- paste0(text, "斜交因子的解释部分有重叠，保留分维度得分。")
  }
  list(tables = tables, text = text, weights = weights)
}

# 平行分析固定单进程和种子，退出后恢复调用者的随机数状态。
fa_parallel_check <- function(d, reps, seed) {
  if (isTRUE(reps == 0)) return(list())
  dr_number(reps, "平行分析次数", 10, 1000, TRUE)
  dr_number(seed, "随机种子", 0, .Machine$integer.max, TRUE)
  if (ncol(d$R) < 3) return(list(text = "平行分析仅在至少三项指标时运行。"))
  if (is.na(d$n) || d$n <= ncol(d$R)) return(list(text = "平行分析需已知且大于变量数的样本量，本次略去。"))
  old <- options(mc.cores = 1L)
  rng <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    options(old)
    if (is.null(rng)) rm(".Random.seed", envir = .GlobalEnv) else assign(".Random.seed", rng, envir = .GlobalEnv)
  })
  set.seed(seed)
  # 模拟空模型时也可能出现异常解，应与实际样本的异常解分开提示。
  warnings <- character()
  invisible(capture.output(
    fit <- withCallingHandlers(
      psych::fa.parallel(d$R, n.obs = d$n, fa = "fa", n.iter = reps, quant = .95, plot = FALSE),
      warning = function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      })
  ))
  simulations <- fit$values[, paste0("F", seq_len(ncol(d$R))), drop = FALSE]
  cutoff <- apply(simulations, 2, quantile, probs = .95)
  obs <- fit$fa.values
  n_keep <- which(c(obs <= cutoff, TRUE))[1] - 1L
  tab <- data.frame(序号 = seq_along(obs), 实测特征值 = obs, 随机第95百分位 = cutoff, row.names = NULL)
  draw <- exam_plot(function() {
    cols <- c(.toolkit_palette$blue, .toolkit_palette$amber)
    matplot(cbind(obs, cutoff), type = "b", pch = c(16, 1), col = cols, bty = "l",
            xlab = "因子序号", ylab = "约化特征值", main = "平行分析")
    legend("topright", c("实测", "随机第 95 百分位"), col = cols, lty = 1:2, pch = c(16, 1), bty = "n")
  })
  tables <- list(平行分析 = tab)
  note <- sprintf("平行分析模拟 %d 份同样本量的独立正态数据（种子 %d）。从第一项起有 %d 个实测约化特征值连续超过随机第 95 百分位。", reps, seed, n_keep)
  if (length(warnings)) {
    tables$平行分析警告 <- data.frame(提示 = unique(warnings))
    note <- paste0(note, "部分模拟出现估计警告，见平行分析警告表。")
  }
  list(tables = tables, plots = list(平行分析 = draw), text = note)
}

fa_loading_plot <- function(pattern) {
  if (nrow(pattern) > 60 || ncol(pattern) > 18) return(NULL)
  exam_plot(function() {
    par(mar = c(3, min(14, 1 + max(nchar(rownames(pattern), type = "width")) * .55), 3, 1))
    cols <- colorRampPalette(c(.toolkit_palette$amber, "white", .toolkit_palette$blue))(101)
    extent <- max(1, abs(pattern))
    ord <- rev(seq_len(nrow(pattern)))
    image(seq_len(ncol(pattern)), seq_len(nrow(pattern)), t(pattern[ord, , drop = FALSE]),
          col = cols, zlim = c(-extent, extent), axes = FALSE, xlab = "", ylab = "",
          main = "因子载荷（蓝为正，橙为负）")
    axis(1, at = seq_len(ncol(pattern)), labels = colnames(pattern), tick = FALSE)
    axis(2, at = seq_len(nrow(pattern)), labels = rownames(pattern)[ord], tick = FALSE, las = 1, cex.axis = .85)
    for (j in seq_len(ncol(pattern))) {
      values <- pattern[ord, j]
      text(j, seq_along(values), sprintf("%.2f", values), cex = .8,
           col = ifelse(values > .65 * extent, "white", "#222222"))
    }
  }, height = max(5.5, nrow(pattern) * .32 + 1.6))
}

#' 探索性因子分析。method 指提取算法，rotation 指旋转，score 指估分方法。
#' compare 为真时给出同维数的备选解和相邻 ML 检验，parallel_reps 为 0 时不模拟。
run_fa <- function(data, vars, id_col = NULL, input_type = "raw", n_obs = NULL,
                   rule = if (missing(k)) "kaiser" else "manual", k = 2, target = .7, alpha = .05,
                   method = "pa", rotation = "varimax", normalize = TRUE, score = "regression",
                   cutoff = .3, h2_limit = .3, factor_names = NULL, flip = NULL,
                   max_iter = 3000L, tol = 1e-6, lower = .005, compare = TRUE,
                   parallel_reps = 0, seed = 2026L) {
  args <- mget(setdiff(names(formals(run_fa)), "data"), envir = environment())
  dr_number(cutoff, "载荷判读阈值", 0, 1)
  dr_number(h2_limit, "共同度阈值", 0, 1)
  dr_number(max_iter, "迭代上限", 1, 100000, TRUE)
  dr_number(tol, "收敛容限", 1e-14, 1)
  dr_number(lower, "特殊方差下界", 1e-10, .99)
  d <- dr_input(data, vars, id_col, input_type, n_obs, module = "fa")
  diagnostics <- dr_diagnostics(d, alpha)
  axes <- pca_axes(d$R, "largest", NULL)
  sel <- dr_selection(axes$values, rule, k, target, TRUE, "公因子")
  k <- sel$k
  p <- length(vars)
  if (k >= p) stop("因子数需小于变量数，请减少指定个数或调低累计贡献率目标。")
  if (k == 1) rotation <- "none"
  if (!method %in% names(fa_method_names)) stop("请检查提取方法。")
  if (p < 3 && method != "pc") stop("两个指标无法单独识别共同因子模型，请选主成分法或补充指标。")

  methods <- if (compare) unique(c(method, "pc", "pa", "ml")) else method
  fits <- list()
  for (key in methods) {
    fit <- tryCatch(fa_extract(key, d, diagnostics$smc, k, axes, tol, max_iter, lower), error = identity)
    if (key == method && inherits(fit, "error")) stop(conditionMessage(fit), call. = FALSE)
    fits[[key]] <- fit
  }
  chosen <- fits[[method]]
  L <- chosen$L
  dimnames(L) <- list(vars, paste0("初始", seq_len(k)))
  negative <- apply(L, 2, function(v) v[which.max(abs(v))]) < 0
  L[, negative] <- -L[, negative, drop = FALSE]
  rot <- fa_rotate(L, rotation, normalize, flip)
  ss <- colSums(rot$pattern * rot$structure)
  explained <- 100 * sum(rot$h2) / p
  anomaly <- if (method != "pc") vars[rot$h2 >= 1] else character()
  identifiable <- method == "pc" || (p - k)^2 >= p + k
  valid <- !length(anomaly) && chosen$converged && identifiable

  domains <- attr(data, "exam_domains")
  if (valid && !length(factor_names) && all(vars %in% names(domains)) && rotation != "none") {
    # 仅在前两项主要载荷同向、达标且归属同一领域时采用课件名称。
    dominant <- max.col(abs(rot$pattern), ties.method = "first")
    factor_names <- vapply(seq_len(k), function(j) {
      loading <- rot$pattern[, j]
      pair <- order(abs(loading), decreasing = TRUE)[1:2]
      if (any(dominant[pair] != j) || any(abs(loading[pair]) < cutoff) || prod(loading[pair]) <= 0) return("")
      fields <- unique(domains[vars[pair]])
      if (length(fields) == 1L) fields else ""
    }, character(1))
  }
  detail <- fa_loadings_text(rot, d$labels, cutoff, factor_names, h2_limit, rotation)
  benchmark <- fa_comparisons(fits, d, k, axes, diagnostics$smc, lower, alpha)
  scoring <- fa_scores(d, rot, score, ss, valid, rotation)
  parallel <- fa_parallel_check(d, parallel_reps, seed)
  reconstructed <- rot$common
  diag(reconstructed) <- 1
  residual <- d$R - reconstructed
  masked <- rot$pattern
  masked[abs(masked) < cutoff] <- NA_real_
  fit_summary <- data.frame(因子 = colnames(rot$pattern), 旋转前列平方和 = colSums(L^2),
                            旋转后分摊方差 = ss, 占总方差百分比 = 100 * ss / p,
                            累计百分比 = 100 * cumsum(ss) / p, row.names = NULL)
  equations <- dr_equations(t(rot$pattern), colnames(rot$pattern))
  tables <- list(最终载荷 = dr_table(rot$pattern), 载荷筛读 = dr_table(masked),
                 共同度与归属 = detail$table, 方差贡献 = fit_summary,
                 原相关阵特征值 = sel$table, 未旋转载荷 = dr_table(L),
                 因子方程 = data.frame(标准化指标 = vars, 线性表达式 = paste0(equations, " + 特殊因子")),
                 旋转变换 = dr_table(rot$T, "初始因子"),
                 因子相关阵 = dr_table(rot$phi, "因子"), 结构载荷 = dr_table(rot$structure),
                 共同部分 = dr_table(rot$common), 再生相关阵 = dr_table(reconstructed),
                 残差相关阵 = dr_table(residual), 描述统计 = d$desc)
  tables <- c(tables, scoring$tables, benchmark$tables, diagnostics$tables, parallel$tables)
  plots <- c(list(碎石图 = dr_scree(sel),
                  载荷热图 = fa_loading_plot(rot$pattern)), parallel$plots)

  rotation_text <- switch(rotation, none = "不旋转", varimax = "作方差最大正交旋转", promax = "作 Promax 斜交旋转")
  extraction <- sprintf("用%s提取 %d 个公因子，%s", fa_method_names[[method]], k, rotation_text)
  status <- c(if (length(anomaly)) paste0(dr_names(anomaly), "的共同度达到或超过 1，出现 Heywood 现象"),
              if (!identifiable) "模型自由度为负，参数无法唯一估计",
              if (!chosen$converged) sprintf("经 %d 次迭代仍未收敛", nrow(chosen$trace)))
  if (valid) {
    main <- sprintf("%s，共解释总方差的 %.2f%%。非对角残差相关的最大绝对值为 %.3f。", extraction, explained, max(abs(residual)))
  } else {
    main <- paste0(extraction, "。", paste(status, collapse = "，"), "，不作因子命名和评分。")
  }
  rotation_note <- NULL
  if (valid && rotation != "none") {
    before <- sum(rowSums(abs(L) >= cutoff) > 1L)
    after <- sum(detail$table$达标载荷数 > 1L)
    interpretation <- if (rotation == "promax") {
      "斜交旋转允许因子相关。模式载荷表示控制其他因子后的系数，结构载荷表示指标与因子的相关。"
    } else {
      sprintf("正交旋转%s Kaiser 标准化，重新分配各因子的方差贡献，旋转前后共同度的最大绝对差为 %.2g。",
              if (normalize) "采用" else "未采用", max(abs(rowSums(L^2) - rot$h2)))
    }
    rotation_note <- paste0(interpretation, sprintf("以绝对载荷 %g 为界，旋转前后分别有 %d 项和 %d 项存在交叉载荷。", cutoff, before, after))
  }
  notes <- c(d$text, diagnostics$text, sel$text, parallel$text, main, rotation_note,
             if (valid) detail$text, benchmark$text, scoring$text)

  brief <- c(适用性 = dr_brief_test(d, diagnostics))
  if (valid) {
    decision <- switch(rule, manual = "按题设", cumulative = sprintf("按累计贡献率 %g%% 的标准，", 100 * target), kaiser = "")
    brief["提取与旋转"] <- sprintf("相关阵中%s。%s%s，累计解释 %.2f%% 的总方差。", sel$count, decision, extraction, explained)
    brief["因子含义"] <- detail$brief
    brief["共同度与归属"] <- detail$structure
  } else {
    brief["提取与旋转"] <- sprintf("相关阵中%s。%s。", sel$count, extraction)
    brief["估计情况"] <- paste0(paste(status, collapse = "，"), "，不作因子命名和评分。")
  }
  if (length(benchmark$ml_brief)) brief["模型拟合"] <- benchmark$ml_brief
  meta <- list(n = d$n, k = k, kmo = if (diagnostics$singular) NA_real_ else tables$适用性检验$KMO,
               explained = explained, valid = valid, brief = brief)
  new_exam_res("fa", "探索性因子分析", mv_call_code("run_fa", args), tables, Filter(Negate(is.null), plots),
               paste(notes, collapse = "\n\n"), meta, models = list(rotation = rot, fits = fits, weights = scoring$weights))
}

fa_controls <- function(df, vars) {
  hs <- setequal(vars, paste0("x", 1:9))
  shiny::tagList(
    dr_controls("fa", "公因子", 70, hs, if (hs) 3 else 2, dr_guess_type(df, vars)),
    shiny::selectInput("fa_method", "提取方法", setNames(names(fa_method_names), fa_method_names), selected = if (length(vars) == 2L) "pc" else "pa"),
    shiny::selectInput("fa_rotation", "旋转", setNames(names(fa_rotation_names), fa_rotation_names), selected = "varimax"),
    shiny::conditionalPanel("input.fa_rotation === 'varimax'",
      shiny::checkboxInput("fa_normalize", "Kaiser 标准化后旋转", TRUE)),
    shiny::selectInput("fa_score", "因子得分", c("回归法（Thomson）" = "regression", "Bartlett 法" = "bartlett")),
    shiny::checkboxInput("fa_compare", "对照主成分法、主因子法和极大似然法", TRUE),
    shiny::numericInput("fa_cutoff", "载荷绝对值判读阈值", .3, min = 0, max = 1, step = .05),
    shiny::numericInput("fa_h2", "低共同度阈值", .3, min = 0, max = 1, step = .05),
    shiny::textInput("fa_names", "按最终顺序命名（可选）", placeholder = "如 语言理解,视觉空间,加工速度"),
    shiny::tags$details(shiny::tags$summary("轴方向、平行分析与收敛设置"),
      shiny::textInput("fa_flip", "翻转因子编号（逗号分隔）"),
      shiny::numericInput("fa_parallel", "平行分析次数（0 关闭，开启至少 10）", 0, min = 0, max = 1000, step = 10),
      shiny::numericInput("fa_seed", "模拟种子", 2026, min = 0),
      shiny::numericInput("fa_max_iter", "主因子法迭代上限", 3000, min = 1),
      shiny::numericInput("fa_tol", "共同度最大变化容限", 1e-6, min = 1e-14),
      shiny::numericInput("fa_lower", "极大似然法特殊方差下界", .005, min = 1e-10, max = .99))
  )
}

fa_args <- function(input) {
  c(dr_args(input, "fa"), list(
    method = input$fa_method, rotation = input$fa_rotation, normalize = input$fa_normalize,
    score = input$fa_score, cutoff = input$fa_cutoff, h2_limit = input$fa_h2,
    factor_names = dr_vector(input$fa_names), flip = dr_vector(input$fa_flip, TRUE),
    max_iter = input$fa_max_iter, tol = input$fa_tol, lower = input$fa_lower,
    compare = input$fa_compare, parallel_reps = input$fa_parallel, seed = input$fa_seed))
}
