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
      stop(sprintf("第 %d 次迭代时，第 %d 个约化特征值为 %.4g（非正值），无法提取实数载荷。请减少公因子个数或改用其他提取方法。",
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
  if (p < 3 || dof < 0) stop(sprintf("%d 项指标不足以用极大似然法估计 %d 个公因子（模型自由度为负），请减少因子个数。", p, k))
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
  if (is.null(smc)) stop("相关阵不可逆，无法用该方法提取公因子，请先检查完全共线或重复的指标，或减少变量。")
  if (method == "pa") return(fa_pa_fit(R, smc, k, tol, max_iter))
  if (method == "ml") return(fa_ml_fit(d, k, lower))
  if (method == "minres") {
    fit <- psych::fa(R, nfactors = k, n.obs = d$n, rotate = "none", fm = "minres", scores = "none")
    return(list(L = unclass(fit$loadings), converged = TRUE))
  }
  stop("提取方法应选择 pc、pa、ml 或 minres。")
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
    note <- if (pa$converged) "收敛" else "尚未收敛"
    if (any(rowSums(pa$L^2) >= 1)) note <- paste0(note, "，且出现共同度达到或超过 1 的 Heywood 异常解")
    text <- sprintf("主因子法以各指标对其余指标的复相关系数平方（SMC）作为初始共同度，经 %d 次迭代后%s。用共同度替换相关阵对角线上的 1 以扣除特殊方差后，前 %d 个特征值之和由 %.3f 变为 %.3f。",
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
      ml_brief <- if (test$自由度 == 0) sprintf("%d 因子模型的自由度为 0（恰好饱和），无法进行拟合优度检验。", k) else
        "样本量未知或不足，未进行极大似然拟合检验。"
    } else {
      decision <- if (test$P值 < alpha) sprintf("拒绝“%d 个因子足以解释总体相关结构”的原假设", k) else
        sprintf("未拒绝“%d 个因子足以解释总体相关结构”的原假设", k)
      level <- if (alpha == .05) "" else sprintf("（α = %g）", alpha)
      ml_brief <- sprintf("极大似然法拟合检验 χ²(%d) = %.2f，%s%s，%s。", test$自由度, test$卡方, p_phrase(test$P值), level, decision)
      if (test$特殊方差触及下界) ml_brief <- paste0(ml_brief, "有指标的特殊方差触及设定下界，卡方近似可能不够准确。")
    }
    ml_detail <- if (is.na(test$P值)) ml_brief else {
      paste0("在多元正态假设下，", ml_brief,
             if (test$P值 < alpha) "大样本下该检验较为敏感，确定因子个数时还应结合残差相关阵与专业可解释性。" else "")
    }
    text <- c(text, ml_detail)

  }
  list(tables = tables, text = text, ml_brief = ml_brief)
}

# 保留旋转、列排序、轴符号变化的完整变换，便于复核模型重建与得分。
fa_rotate <- function(L, rotation, normalize, flip) {
  k <- ncol(L)
  T <- diag(k)
  if (rotation != "none") {
    if (any(rowSums(L^2) < 1e-16) && (normalize || rotation == "promax"))
      stop("存在共同度为 0 的指标，无法执行当前旋转，请关闭 Kaiser 标准化或选择不旋转。")
    fit <- switch(rotation, varimax = stats::varimax(L, normalize = normalize),
                  promax = stats::promax(L), stop("旋转方式应选择 none、varimax 或 promax。"))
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
    if (!all(flip %in% seq_len(k))) stop("需要翻转的因子编号超出了所选公因子个数，请检查输入。")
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
  if (length(factor_names) && length(factor_names) != ncol(L)) stop("因子名称的个数须与公因子个数一致，或将命名栏留空。")
  if (!length(factor_names)) factor_names <- rep("", ncol(L))
  count <- rowSums(abs(L) >= cutoff)
  principal <- max.col(abs(L), ties.method = "first")
  text <- brief <- character(ncol(L))
  for (j in seq_len(ncol(L))) {
    qualified <- which(abs(L[, j]) >= cutoff)
    sorted <- qualified[order(abs(L[qualified, j]), decreasing = TRUE)]
    name <- paste0(colnames(L)[j], if (nzchar(factor_names[j])) paste0("（", factor_names[j], "）"))
    name_sp <- if (grepl("[A-Za-z0-9]$", name)) " " else ""
    if (!length(sorted)) {
      brief[j] <- sprintf("%s%s上没有载荷绝对值达到 %g 的指标", name, name_sp, cutoff)
      text[j] <- paste0(brief[j], "，单独命名的依据较弱。")
      next
    }
    terms <- sprintf("%s %+.3f", labels[sorted], L[sorted, j])
    strength <- if (sum(principal[qualified] == j) < 2) "以该因子为主要归属的指标不足两项，单独成因子的依据偏弱。" else
      if (any(L[sorted, j] < 0) && any(L[sorted, j] > 0)) "正负载荷并存，反映两组指标的变化方向相反。" else ""
    text[j] <- sprintf("%s%s的主要载荷依次为 %s。%s", name, name_sp, dr_names(terms), strength)
    main <- head(sorted, if (ncol(L) <= 3) 2L else 1L)
    brief[j] <- paste0(name, name_sp, "的主要载荷为 ", paste(sprintf("%s %+.2f", labels[main], L[main, j]), collapse = "、"))
  }
  low <- labels[rot$h2 < h2_limit]
  cross <- labels[count > 1]
  weak <- labels[count == 0]
  crossing <- if (length(cross)) paste0(dr_names(cross), "存在交叉载荷。") else
    if (ncol(L) > 1) "各指标均无交叉载荷。" else ""
  common <- if (length(low)) sprintf("%s的共同度低于 %g。", dr_names(low), h2_limit) else
    sprintf("各指标的共同度均不低于 %g。", h2_limit)
  detail <- paste0(crossing, if (length(weak)) paste0(dr_names(weak), "在各公因子上的载荷绝对值均低于 ", cutoff, "。"), common)
  if (rotation == "promax") {
    peak <- max(abs(rot$phi[upper.tri(rot$phi)]))
    detail <- paste0(detail, sprintf("斜交旋转后，各公因子间相关系数的最大绝对值为 %.3f。", peak))
  }
  tab <- data.frame(变量 = rownames(L), 主要因子 = ifelse(count == 0, "未达阈值", colnames(L)[principal]),
                    主系数 = L[cbind(seq_len(nrow(L)), principal)], 达标载荷数 = count,
                    共同度 = rot$h2, 特殊方差 = 1 - rot$h2, row.names = NULL)
  if (length(cross)) {
    indicators <- if (length(cross) > 3L) sprintf("%d 项指标", length(cross)) else dr_names(cross)
    crossing <- sprintf("%s 在多个因子上的载荷绝对值均达到 %g，存在交叉载荷。", indicators, cutoff)
  }
  if (length(low)) {
    indicators <- if (length(low) > 3L) sprintf("%d 项指标", length(low)) else dr_names(low)
    common <- sprintf("%s 的共同度低于 %g。", indicators, h2_limit)
  }
  list(table = tab, text = c(text, detail), brief = paste0(paste(brief, collapse = "。"), "。"),
       structure = paste0(crossing, common))
}

fa_scores <- function(d, rot, method, ss, valid, rotation) {
  if (!valid) return(list())
  L <- rot$pattern
  if (method == "regression") {
    if (rcond(d$R) < 1e-12) return(list(text = "相关阵接近奇异，无法稳定求逆，因此未用回归法估计因子得分。"))
    weights <- solve(d$R, rot$structure)
    label <- "回归法（Thomson）"
  } else if (method == "bartlett") {
    if (any(1 - rot$h2 < 1e-10)) return(list(text = "有指标的特殊方差接近 0，Bartlett 得分权重不稳定，因此略去因子得分。"))
    precision_L <- L / (1 - rot$h2)
    weights <- precision_L %*% solve(crossprod(L, precision_L))
    label <- "Bartlett 加权最小二乘法"
  } else stop("因子得分估计方法应选择 regression 或 bartlett。")
  rhs <- dr_equations(weights, paste0("标准化(", rownames(L), ")"))
  tables <- list(得分系数 = dr_table(weights), 得分方程 = data.frame(因子 = names(rhs), 线性组合 = rhs))
  label_pad <- if (grepl("^[A-Za-z]", label)) paste0(" ", label) else label
  text <- sprintf("采用%s估计因子得分，得分系数对应标准化后的各项指标。", label_pad)
  if (!is.null(d$x)) {
    scores <- scale(d$x) %*% weights
    tables$个体得分 <- data.frame(d$keys, scores)
    if (rotation != "promax") {
      score <- drop(scores %*% (ss / sum(ss)))
      tables$个体得分$加权得分 <- score
      tables$个体得分$加权排名 <- rank(-score)
      if (ncol(L) > 1) text <- paste0(text, "将各公因子的方差贡献率归一化作为权重，计算每个对象的综合得分。")
    } else text <- paste0(text, "斜交公因子彼此相关，各自解释的方差存在重叠，不宜直接加权合成总分，因此仅保留分维度得分。")
  }
  list(tables = tables, text = text, weights = weights)
}

# 平行分析固定单进程和种子，退出后恢复调用者的随机数状态。
fa_parallel_check <- function(d, reps, seed) {
  if (isTRUE(reps == 0)) return(list())
  dr_number(reps, "平行分析次数", 10, 1000, TRUE)
  dr_number(seed, "随机种子", 0, .Machine$integer.max, TRUE)
  if (ncol(d$R) < 3) return(list(text = "平行分析至少需要 3 项指标，本次略去。"))
  if (is.na(d$n) || d$n <= ncol(d$R)) return(list(text = "平行分析需要已知且大于指标个数的样本量，本次略去。"))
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
  suggestion <- if (n_keep > 0L) {
    sprintf("从第 1 个因子起，有 %d 个实测约化特征值连续超过随机数据的第 95 百分位数，支持提取 %d 个公因子。", n_keep, n_keep)
  } else {
    "实测约化特征值均未超过随机数据的第 95 百分位数，提示共同因子结构较弱。"
  }
  note <- sprintf("平行分析模拟了 %d 份同样本量的独立正态随机数据（随机种子 %d）。%s", reps, seed, suggestion)
  if (length(warnings)) {
    tables$平行分析警告 <- data.frame(提示 = unique(warnings))
    note <- paste0(note, "部分随机模拟出现估计警告，详情见平行分析警告表。")
  }
  attr(draw, "hint") <- suggestion
  list(tables = tables, plots = list(平行分析 = draw), text = note)
}

# 两个面板共享颜色标尺和指标顺序，突出达到本题载荷界值的数字。
fa_loading_plot <- function(initial, pattern, labels, rotation, cutoff) {
  p <- nrow(pattern)
  k <- ncol(pattern)
  if (p > 60 || k > 18) return(NULL)
  compare <- rotation != "none" && k <= 5
  title <- switch(rotation, none = "未旋转载荷", promax = "斜交旋转后 · 模式载荷", varimax = "正交旋转后")
  extent <- max(1, abs(pattern), if (compare) abs(initial))
  hint <- sprintf("蓝色为正，橙色为负，粗体表示载荷绝对值达到 %g。", cutoff)
  if (compare) {
    cross <- function(m) sum(rowSums(abs(m) >= cutoff) > 1L)
    hint <- paste0(hint, sprintf("同时在多个因子上达标的指标，旋转前有 %d 项，旋转后有 %d 项。", cross(initial), cross(pattern)))
  }
  if (rotation == "promax") hint <- paste0(hint, "指标和因子的相关系数见“结构载荷”表。")
  exam_plot(function() {
    pal <- .toolkit_palette
    cols <- colorRampPalette(c(pal$amber, "white", pal$blue))(101)
    rows <- rev(seq_len(p))
    labs <- dr_plot_labels(labels, if (compare) 14 else 20)
    margin <- max(2.5, 1 + max(nchar(labs, type = "width")) * .43)
    par(mar = c(2.4, margin, 2.7, .6), mgp = c(2, .55, 0))
    draw <- function(m, heading) {
      image(seq_len(k), seq_len(p), t(m[rows, , drop = FALSE]),
            col = cols, zlim = c(-extent, extent), axes = FALSE, xlab = "", ylab = "")
      graphics::mtext(heading, 3, line = .85, font = 2)
      axis(1, at = seq_len(k), labels = colnames(m), tick = FALSE, cex.axis = .88)
      axis(2, at = seq_len(p), labels = labs[rows], tick = FALSE, las = 1, cex.axis = .84)
      abline(h = seq_len(p) - .5, v = seq_len(k) - .5, col = "white")
      for (j in seq_len(k)) {
        values <- m[rows, j]
        strong <- abs(values) >= cutoff
        ink <- ifelse(values > .60 * extent, "white", ifelse(strong, "#12262A", "#5A6B70"))
        text(j, seq_len(p), sprintf("%.2f", values), cex = if (k > 12) .63 else .84,
             col = ink, font = ifelse(strong, 2, 1))
      }
    }
    if (compare) {
      par(mfrow = c(1, 2))
      draw(initial, "旋转前")
    }
    draw(pattern, title)
  }, width = if (compare || k > 10) 9.6 else 8.4, height = max(3.6, p * .38 + 1.5), hint = hint)
}

fa_common_plot <- function(h2, labels, limit) {
  # 斜交旋转下用共同部分的对角元，保留因子间的协方差贡献。
  ord <- order(h2)
  if (length(ord) > 60) return(NULL)
  values <- h2[ord]
  rows <- seq_along(values)
  hint <- sprintf("彩色部分是公因子解释的方差比例，灰色部分是特殊方差。虚线为共同度界值 %g，%d 项指标低于界值。", limit, sum(h2 < limit))
  exam_plot(function() {
    pal <- .toolkit_palette
    par(mar = c(2.6, .5, 1, .6))
    plot(NA, xlim = c(-.40, 1.13), ylim = c(.5, length(rows) + .5),
         axes = FALSE, xlab = "", ylab = "", yaxs = "i")
    axis(1, seq(0, 1, .25), paste0(seq(0, 100, 25), "%"), tick = FALSE, cex.axis = .9)
    colors <- ifelse(values < limit, pal$amber, pal$teal)
    graphics::rect(0, rows - .29, 1, rows + .29, col = "#E7EDED", border = NA)
    graphics::rect(0, rows - .29, values, rows + .29, col = colors, border = NA)
    abline(v = limit, lty = 2, col = "#374D50", lwd = 1.5)
    text(-.035, rows, dr_plot_labels(labels)[ord], adj = 1, cex = .88)
    text(1.03, rows, sprintf("%.1f%%", 100 * values), adj = 0, cex = .88)
  }, height = max(3, length(rows) * .43 + 1), hint = hint)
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
  if (k >= p) stop("公因子个数必须小于指标个数，请减少指定个数或调低累计贡献率目标。")
  if (k == 1) rotation <- "none"
  if (!method %in% names(fa_method_names)) stop("未知的提取方法，请重新选择。")
  if (p < 3 && method != "pc") stop("仅有 2 项指标时无法识别常规共同因子模型，请改选主成分法或补充更多指标。")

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
  plots <- c(list(碎石图 = dr_scree(sel, target),
                  载荷热图 = fa_loading_plot(L, rot$pattern, d$labels, rotation, cutoff)), parallel$plots)
  if (valid) plots$各指标共同度 <- fa_common_plot(rot$h2, d$labels, h2_limit)
  plots <- c(plots, dr_qq_plots(d))

  rotation_text <- switch(rotation, none = "不旋转", varimax = "作方差最大正交旋转", promax = "作 Promax 斜交旋转")
  extraction <- sprintf("用%s提取 %d 个公因子，%s", fa_method_names[[method]], k, rotation_text)
  status <- c(if (length(anomaly)) paste0(dr_names(anomaly), "的共同度达到或超过 1，出现 Heywood 异常解（特殊方差为零或负数）"),
              if (!identifiable) "模型自由度为负，参数无法唯一识别",
              if (!chosen$converged) sprintf("经 %d 次迭代仍未收敛", nrow(chosen$trace)))
  if (valid) {
    main <- sprintf("%s，累计解释总方差的 %.2f%%。再生相关阵与原相关阵非对角残差的最大绝对值为 %.3f。", extraction, explained, max(abs(residual)))
  } else {
    main <- paste0(extraction, "。但", paste(status, collapse = "，"), "，因此暂不进行因子命名和得分计算。")
  }
  rotation_note <- NULL
  if (valid && rotation != "none") {
    before <- sum(rowSums(abs(L) >= cutoff) > 1L)
    after <- sum(detail$table$达标载荷数 > 1L)
    interpretation <- if (rotation == "promax") {
      "斜交旋转允许各公因子彼此相关。模式载荷表示控制其余因子后各因子对指标的直接权重，结构载荷表示指标与各因子之间的相关系数。"
    } else {
      sprintf("方差最大正交旋转%s Kaiser 标准化，只重新分配各公因子的方差贡献，不改变各指标共同度（旋转前后最大数值差为 %.2g）。",
              if (normalize) "采用了" else "未采用", max(abs(rowSums(L^2) - rot$h2)))
    }
    rotation_note <- paste0(interpretation, sprintf("以载荷绝对值 %g 为界，旋转前有 %d 项指标存在交叉载荷，旋转后为 %d 项。", cutoff, before, after))
  }
  notes <- c(d$text, diagnostics$text, sel$text, parallel$text, main, rotation_note,
             if (valid) detail$text, benchmark$text, scoring$text)

  brief <- c(适用性 = dr_brief_test(d, diagnostics))
  if (valid) {
    decision <- switch(rule, manual = "按题设", cumulative = sprintf("按累计贡献率 %g%% 的标准，", 100 * target), kaiser = "")
    brief["提取与旋转"] <- sprintf("相关阵中%s。%s%s，累计解释总方差的 %.2f%%。", sel$count, decision, extraction, explained)
    brief["因子含义"] <- detail$brief
    brief["共同度与归属"] <- detail$structure
  } else {
    brief["提取与旋转"] <- sprintf("相关阵中%s。%s。", sel$count, extraction)
    brief["估计情况"] <- paste0(paste(status, collapse = "，"), "，暂不进行因子命名和得分计算。")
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
