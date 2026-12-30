## 主成分与探索性因子分析共用的样本、矩阵、适用性检验和保留规则。
## 课件《主成分分析》4–25 页与《因子分析》8–14 页。

dr_table <- function(x, label = "变量") {
  first <- data.frame(key = rownames(x), stringsAsFactors = FALSE)
  names(first) <- label
  data.frame(first, x, row.names = NULL, check.names = FALSE)
}

dr_names <- function(x, limit = 5L) {
  if (!length(x)) return("无")
  shown <- head(x, limit)
  suffix <- if (length(x) > limit) {
    pad <- if (grepl("[A-Za-z0-9]$", tail(shown, 1L))) " " else ""
    sprintf("%s等 %d 项", pad, length(x))
  } else ""
  paste0(paste(shown, collapse = "、"), suffix)
}

dr_number <- function(x, label, lower = -Inf, upper = Inf, integer = FALSE) {
  if (length(x) != 1L || !is.finite(x) || x < lower || x > upper || (integer && x != floor(x)))
    stop(label, "超出允许范围或格式不正确，请检查输入。", call. = FALSE)
}

dr_vector <- function(x, numeric = FALSE) {
  if (!length(x) || all(!nzchar(trimws(x)))) return(NULL)
  entries <- trimws(unlist(strsplit(as.character(x), "[,，;；]+")))
  if (!numeric) return(entries)
  values <- suppressWarnings(as.numeric(entries))
  if (any(!is.finite(values))) stop("请填写有限数值，并用逗号分隔。", call. = FALSE)
  values
}

# 每行是观测时，统一用同一批完整记录拟合。给定矩阵时不能反推个体得分。
dr_input <- function(data, vars, id_col, input_type, n_obs, y = NULL, module = "pca") {
  if (length(vars) < 2 || anyDuplicated(vars) || !all(vars %in% names(data)))
    stop("请至少选择两个互不重复的数值指标。")
  if (any(c(id_col, y) %in% vars) || anyDuplicated(c(id_col, y))) stop("编号列和回归结局不能同时作为分析指标，请先移除。")
  if (!all(c(id_col, y) %in% names(data))) stop("所选的编号列或结局列不在数据表中，请重新选择。")
  needed <- c(vars, y)
  is_num <- vapply(data[needed], is.numeric, logical(1))
  if (!all(is_num)) stop("分析指标和结局都应为数值列，请检查 ", dr_names(needed[!is_num]), "。")
  p <- length(vars)
  labels <- vars
  course_labels <- attr(data, "exam_course_labels")[[module]]
  for (j in seq_along(vars)) {
    label <- attr(data[[vars[j]]], "label", exact = TRUE)
    if (is.null(label)) label <- attr(data, "exam_labels")[vars[j]]
    if (vars[j] %in% names(course_labels)) label <- course_labels[vars[j]]
    if (length(label) && !is.na(label) && nzchar(label)) labels[j] <- paste0(vars[j], "（", label, "）")
  }
  if (input_type == "raw") {
    finite <- rowSums(!is.finite(as.matrix(data[needed]))) == 0
    x <- as.matrix(data[finite, vars, drop = FALSE])
    n <- nrow(x)
    if (n < 3) stop("剔除含缺失值或非有限值的行后，剩余完整记录不足 3 条，无法进行分析。")
    sd0 <- apply(x, 2, sd)
    if (any(sd0 == 0)) stop("常数列的方差为 0，无法标准化或降维，请先移除 ", dr_names(vars[sd0 == 0]), "。")
    ids <- if (is.null(id_col)) exam_file_rows(data)[finite] else as.character(data[[id_col]][finite])
    keys <- data.frame(原行号 = which(finite), 标识 = ids)
    desc <- data.frame(变量 = vars, 均值 = colMeans(x), 标准差 = sd0, 方差 = sd0^2,
                       最小值 = apply(x, 2, min), 中位数 = apply(x, 2, median),
                       最大值 = apply(x, 2, max), row.names = NULL)
    subject <- exam_subject(data)
    field_names <- sub("^[^（]+（(.+)）$", "\\1", labels)
    grades <- subject == "学生" && all(exam_grade_fields(field_names))
    intro <- if (grades) sprintf("共纳入 %s，分析其 %d 门成绩。", exam_count(n, subject), p) else
      sprintf("共纳入 %s，分析 %d 项指标。", exam_count(n, subject), p)
    if (any(!finite)) intro <- paste0(sprintf("剔除 %d 条含缺失值或非有限值的记录后，", sum(!finite)), intro)
    return(list(x = x, keys = keys, desc = desc, n = n, S = cov(x), R = cor(x), labels = labels,
                subject = subject, references = exam_ref(data, id_col, which(finite)), grades = grades, text = intro))
  }
  if (!input_type %in% c("cor", "cov")) stop("输入数据类型应为 raw（原始数据）、cor（相关阵）或 cov（协方差阵）。")
  if (!is.null(y)) stop("主成分回归需要逐条观测的原始数据，仅输入矩阵无法拟合。")
  a <- as.matrix(data[vars])
  if (nrow(a) != p || any(!is.finite(a)) || max(abs(a - t(a))) > 1e-7 || any(diag(a) <= 0))
    stop("请按行列相同的指标顺序提供完整的对称方阵，且对角线元素必须为正数。")
  if (input_type == "cor" && any(abs(diag(a) - 1) > 1e-7)) stop("相关阵的对角线元素应全部为 1，请核对数据。")
  rownames(a) <- vars
  if (min(eigen(cov2cor(a), symmetric = TRUE, only.values = TRUE)$values) < -1e-8)
    stop("输入的矩阵不符合半正定要求（存在负特征值），请核对录入数值、舍入精度和行列顺序。")
  if (is.null(n_obs) || is.na(n_obs)) n_obs <- NA_integer_ else dr_number(n_obs, "样本量", 3, Inf, TRUE)
  mat_name <- if (input_type == "cor") "相关阵" else "协方差阵"
  matrix_intro <- if (is.na(n_obs)) {
    sprintf("本题仅给出 %d 项指标的%s，未提供样本量，因此略去需要样本量的统计检验，也无法计算个体得分。", p, mat_name)
  } else {
    sprintf("本题仅给出 %d 项指标的%s，样本量为 %d。由于缺少原始个体数据，无法计算个体得分。", p, mat_name, n_obs)
  }
  list(S = if (input_type == "cov") a, R = cov2cor(a), n = n_obs, labels = labels, text = matrix_intro)
}

dr_diagnostics <- function(d, alpha) {
  dr_number(alpha, "检验水准", 1e-10, 1 - 1e-10)
  R <- d$R
  p <- ncol(R)
  pairs <- which(upper.tri(R), arr.ind = TRUE)
  pair <- pairs[which.max(abs(R[pairs])), ]
  start <- sprintf("两两相关中，绝对值最大的一对是 %s 和 %s（r = %.3f）。",
                   colnames(R)[pair[1]], colnames(R)[pair[2]], R[pair[1], pair[2]])
  if (rcond(R) < 1e-12) {
    return(list(tables = list(相关阵 = dr_table(R)), singular = TRUE,
                text = paste0(start, "相关阵奇异或接近奇异（存在完全或近似线性相关），常规偏相关、KMO 和 Bartlett 球形检验均不适用。")))
  }
  inv <- solve(R)
  partial <- -cov2cor(inv)
  diag(partial) <- 0
  off <- R - diag(p)
  simple_sum <- colSums(off^2)
  both <- simple_sum + colSums(partial^2)
  msa <- ifelse(both > 0, simple_sum / both, NA_real_)
  kmo <- if (sum(both) > 0) sum(simple_sum) / sum(both) else NA_real_
  grade <- if (is.na(kmo)) "相关均为零，KMO 无定义" else
    as.character(cut(kmo, c(-Inf, .6, .7, .8, .9, Inf), right = FALSE,
                     labels = c("偏低", "勉强可用", "中等", "良好", "极好")))
  df <- p * (p - 1) / 2
  correction <- d$n - 1 - (2 * p + 5) / 6
  chi <- if (isTRUE(correction > 0)) max(0, -correction * as.numeric(determinant(R)$modulus)) else NA_real_
  prob <- pchisq(chi, df, lower.tail = FALSE)
  test <- data.frame(样本量 = d$n, KMO = kmo, 评价 = grade, 相关阵行列式 = det(R),
                     Bartlett卡方 = chi, 自由度 = df, P值 = prob, 检验水准 = alpha)
  diag(partial) <- 1
  indicators <- data.frame(变量 = colnames(R), 单项MSA = msa, 初始共同度SMC = 1 - 1 / diag(inv),
                           方差膨胀因子 = diag(inv), row.names = NULL)
  note <- if (is.na(kmo)) "各指标间相关均为 0，KMO 无法计算" else
    sprintf("KMO = %.4f，%s", kmo, if (grade == "勉强可用") "降维适用性勉强可用" else paste0("降维适用性", grade))
  if (p == 2 && is.finite(kmo)) note <- "仅有两项指标且存在非零相关时，KMO 恒为 0.5000，是否适合降维主要看第一主成分的方差贡献率"
  judgement <- if (is.na(prob)) "由于样本量未知或不足，未进行 Bartlett 球形检验。" else {
    conclusion <- if (prob >= alpha) "尚无充分证据表明总体相关阵偏离单位阵，指标间相关性偏弱，降维依据有限。" else
      if (p == 2) "拒绝总体相关阵为单位阵的原假设，两项指标存在显著相关。" else
        if (isTRUE(kmo >= .6)) "拒绝总体相关阵为单位阵的原假设，指标间存在显著相关，适合提取共同结构。" else
          "拒绝总体相关阵为单位阵的原假设，指标间虽有统计显著的相关，但整体 KMO 偏低。"
    sprintf("Bartlett 球形检验 χ²(%d) = %.3f，%s（α = %g），%s", df, chi, p_phrase(prob), alpha, conclusion)
  }
  weak <- colnames(R)[is.na(msa) | msa < .5 - 1e-12]
  if (length(weak)) judgement <- paste0(judgement, "单项采样适切性（MSA）衡量单个指标适合降维的程度，其中 ", dr_names(weak), " 的 MSA 低于 0.5 或无法计算。")
  list(tables = list(适用性检验 = test, 相关阵 = dr_table(R), 单项适用性 = indicators,
                     偏相关阵 = dr_table(partial), 相关阵的逆 = dr_table(inv)),
       singular = FALSE, smc = 1 - 1 / diag(inv), text = paste0(start, note, "。", judgement))
}

# 按课件的两条数值准则同时给出建议，避免把碎石图拐点机械指定为答案。
dr_selection <- function(values, rule, k, target, standardized, noun) {
  dr_number(target, "累计贡献率目标", .0001, 1)
  prop <- values / sum(values)
  cum <- cumsum(prop)
  rank <- sum(values > max(values) * .Machine$double.eps * length(values))
  cut <- mean(values)
  above <- sum(values > cut * (1 + 1e-12))
  reach <- min(which(cum >= target - 1e-12))
  cutoff <- if (standardized) " 1" else sprintf("平均方差 %.4g", cut)
  if (!rule %in% c("manual", "kaiser", "cumulative")) stop("保留准则必须为 manual、kaiser 或 cumulative。")
  if (rule == "kaiser") k <- max(above, 1L)
  if (rule == "cumulative") k <- reach
  dr_number(k, paste0("保留", noun, "数（上限 ", rank, "）"), 1, rank, TRUE)
  count <- if (above) sprintf("有 %d 个特征值大于%s", above, cutoff) else
    sprintf("没有特征值大于%s", cutoff)
  action <- switch(rule,
    manual = sprintf("本次按题设保留 %d 个%s", k, noun),
    kaiser = if (above) sprintf("本次按特征值准则保留 %d 个%s", k, noun) else
      sprintf("由于所有特征值均未大于%s，本次仅保留第 1 个%s用于展示", cutoff, noun),
    cumulative = sprintf("本次按累计贡献率达到 %g%% 的准则保留 %d 个%s", target * 100, k, noun))
  contribution <- if (noun == "主成分") sprintf("累计解释总方差的 %.2f%%", 100 * cum[k]) else
    sprintf("原相关阵前 %d 个特征值占总方差的 %.2f%%", k, 100 * cum[k])
  statement <- sprintf("%s，若要求累计贡献率达到 %g%% 则需保留 %d 个%s。%s%s，%s。",
                       count, target * 100, reach, noun, if (above != reach) "两条准则存在分歧，" else "",
                       action, contribution)
  if (k == length(values)) statement <- paste0(statement, "此时保留了全部维度，并未实现降维。")
  if (k < length(values) && abs(values[k] - values[k + 1]) < max(values) * 1e-8)
    statement <- paste0(statement, "截断处相邻两个特征值相同或极为接近，对应方向不唯一，单独解释该轴时稳定性较差。")
  tab <- data.frame(序号 = seq_along(values), 特征值 = values, 贡献率百分比 = 100 * prop,
                    累计百分比 = 100 * cum, 保留 = seq_along(values) <= k)
  brief <- switch(rule,
    kaiser = if (above > 0L) sprintf("%s，保留这 %d 个%s，%s。", count, k, noun, contribution) else
      sprintf("%s，仅保留第 1 个%s用于展示，%s。", count, noun, contribution),
    cumulative = sprintf("%s，按累计贡献率达到 %g%% 的标准保留 %d 个%s，%s。", count, target * 100, k, noun, contribution),
    manual = sprintf("%s，按题设保留 %d 个%s，%s。", count, k, noun, contribution))
  if (k == length(values)) brief <- paste0(brief, "此时保留了全部维度。")
  list(k = k, rank = rank, table = tab, text = statement, brief = brief, count = count)
}

# 上下两图共用序号，分别显示特征值和累计方差比例，避免双纵轴混读。
dr_scree <- function(selection, target) {
  tab <- selection$table
  k <- selection$k
  ticks <- tab$序号
  if (nrow(tab) > 20) ticks <- unique(round(seq(1, nrow(tab), length.out = 10)))
  pal <- .toolkit_palette
  colors <- ifelse(tab$保留, pal$teal, "#9DACB1")
  draw_panel <- function(values, upper, guide, title, subtitle, percent = FALSE) {
    plot(tab$序号, values, type = "n", ylim = c(0, upper * 1.06),
         axes = FALSE, xlab = "", ylab = "", yaxs = "i")
    at <- if (percent) seq(0, 100, 25) else pretty(c(0, upper), n = 4)
    axis(2, at, if (percent) paste0(at, "%") else at, las = 1, tick = FALSE, cex.axis = .9)
    axis(1, ticks, tick = FALSE, cex.axis = .9)
    abline(h = at, col = "#E4EAEA")
    abline(h = guide, lty = 2, col = pal$amber)
    graphics::lines(tab$序号, values, col = "#94A7AC", lwd = 1.6)
    graphics::points(tab$序号, values, col = colors, pch = 19, cex = 1.1)
    graphics::points(k, values[k], pch = 1, col = pal$teal, cex = 1.65)
    graphics::mtext(title, side = 3, line = .7, adj = 0, font = 2, col = pal$teal)
    graphics::mtext(subtitle, side = 3, line = .7, adj = 1, col = "#975913", cex = .86)
  }
  exam_plot(function() {
    par(mfrow = c(2, 1), mar = c(2.2, 3.5, 2.4, 1.2), mgp = c(2, .55, 0))
    average <- mean(tab$特征值)
    draw_panel(tab$特征值, max(tab$特征值), average,
               sprintf("特征值 · 保留前 %d 项", k), sprintf("虚线为均值 %.4g", average))
    draw_panel(tab$累计百分比, 100, target * 100,
               sprintf("前 %d 项累计占 %.2f%%", k, tab$累计百分比[k]),
               sprintf("虚线为目标 %g%%", target * 100), TRUE)
  }, hint = selection$brief)
}

# 长标签优先保留变量名，截断后同名的标签用原列序号区分。
dr_plot_labels <- function(labels, width = 18) {
  short <- ifelse(nchar(labels, type = "width") > width, sub("（.*）$", "", labels), labels)
  long <- nchar(short, type = "width") > width
  if (any(long)) short[long] <- paste0(strtrim(short[long], width - 2), "…")
  duplicate <- duplicated(short) | duplicated(short, fromLast = TRUE)
  if (any(duplicate)) short[duplicate] <- paste0(which(duplicate), " ", short[duplicate])
  short
}

# 只保留一轴时直接比较相关系数，正负方向与得分方程同步。
pca_single_loading <- function(r, labels) {
  show <- head(order(abs(r), decreasing = TRUE), 30L)
  values <- r[show]
  hint <- "向右表示与第一主成分正相关，向左表示负相关。条形越长，相关越强。"
  if (length(r) > length(show)) hint <- paste0("按相关系数绝对值展示前 30 项。", hint)
  exam_plot(function() {
    pal <- .toolkit_palette
    par(mar = c(3.5, 1, 2.5, 1))
    rows <- rev(seq_along(values))
    plot(NA, xlim = c(-1.95, 1.16), ylim = c(.4, length(rows) + .6),
         axes = FALSE, xlab = "", ylab = "", main = "各指标与第一主成分的相关系数")
    axis(1, at = seq(-1, 1, .5), tick = FALSE)
    abline(v = seq(-1, 1, .5), col = "#DBE5E5")
    abline(v = 0, col = pal$grey)
    graphics::rect(0, rows - .25, values, rows + .25, border = NA,
                   col = ifelse(values >= 0, pal$blue, pal$amber))
    text(-1.12, rows, dr_plot_labels(labels)[show], adj = 1, cex = .85)
    text(1.23, rows, sprintf("%.2f", values), adj = 1, cex = .85)
  }, height = max(3.3, length(show) * .37 + 1.5), hint = hint)
}

# 只移动圆外的标签，箭头始终指向真实的相关载荷。近邻标签按纵坐标依次排开。
pca_circle_labels <- function(x, y, labels, side) {
  ids <- which(if (side == 1) x >= 0 else x < 0)
  if (!length(ids)) return()
  ids <- ids[order(y[ids])]
  offset <- (seq_along(ids) - 1) * .145
  base <- cummax(pmax(-1, y[ids] - offset))
  pos <- pmin(base, 1 - max(offset)) + offset
  graphics::segments(x[ids], y[ids], side * 1.09, pos, col = "#96ACB2", lty = 3)
  text(side * 1.12, pos, labels[ids], adj = if (side == 1) 0 else 1, cex = .83)
}

pca_loading_plot <- function(C, labels, selection) {
  if (selection$k == 1) return(pca_single_loading(C[, 1], labels))
  plane <- C[, 1:2, drop = FALSE]
  strength <- rowSums(plane^2)
  show <- head(order(strength, decreasing = TRUE), 12L)
  x <- plane[show, 1]
  y <- plane[show, 2]
  labs <- dr_plot_labels(labels, 14)[show]
  axes <- sprintf("PC%d（%.1f%%）", 1:2, selection$table$贡献率百分比[1:2])
  hint <- sprintf("前两个主成分共解释 %.2f%% 的总方差。箭头越长，这两个主成分对该指标的解释越充分。比较靠近圆周的箭头，方向相近表示正相关，方向相反表示负相关。",
                  selection$table$累计百分比[2])
  if (length(labels) > length(show)) hint <- paste0(hint, "按这两个主成分的解释比例标注前 12 项，其余用灰点表示。")
  exam_plot(function() {
    pal <- .toolkit_palette
    par(mar = c(2.9, 2.7, .6, .6), mgp = c(1.6, .45, 0))
    plot(NA, xlim = c(-1.86, 1.86), ylim = c(-1.08, 1.08), asp = 1,
         axes = FALSE, xlab = axes[1], ylab = axes[2])
    ticks <- seq(-1, 1, .5)
    axis(1, ticks, tick = FALSE, cex.axis = .82)
    axis(2, ticks, tick = FALSE, las = 1, cex.axis = .82)
    theta <- seq(0, 2 * pi, length.out = 361)
    graphics::lines(cos(theta), sin(theta), col = "#94ABA9", lwd = 1.3)
    graphics::lines(.5 * cos(theta), .5 * sin(theta), col = "#DBE5E5", lty = 2)
    graphics::segments(c(-1, 0), c(0, -1), c(1, 0), c(0, 1), col = "#AFBFC4")
    if (nrow(plane) > length(show)) graphics::points(plane[-show, , drop = FALSE], pch = 16, col = "#AAB8BA")
    pca_circle_labels(x, y, labs, -1)
    pca_circle_labels(x, y, labs, 1)
    nonzero <- strength[show] > .001
    if (any(nonzero)) arrows(0, 0, x[nonzero], y[nonzero], length = .07, angle = 22,
                             lwd = 1.6, col = pal$teal)
    if (any(!nonzero)) graphics::points(x[!nonzero], y[!nonzero], pch = 16, col = pal$teal)
  }, hint = hint)
}

# 每张图最多排九个指标。标准化便于比较不同量纲的偏态和尾部。
dr_qq_page <- function(x, labels) {
  force(labels)
  n <- ncol(x)
  cols <- if (n <= 4) min(2, n) else 3L
  rows <- ceiling(n / cols)
  expected <- stats::qnorm(stats::ppoints(nrow(x)))
  hint <- "横轴为标准正态分布的理论分位数，纵轴为各指标的标准化观测值。点越贴近斜线，分布越接近正态。留意两端有无持续偏离。"
  exam_plot(function() {
    pal <- .toolkit_palette
    par(mfrow = c(rows, cols), mar = c(2.1, 2.6, 2.2, .6), mgp = c(1, .4, 0),
        tcl = -.2, cex = .88, las = 1)
    for (j in seq_len(n)) {
      values <- sort(as.numeric(scale(x[, j])))
      plot(expected, values, type = "n", bty = "l", xlab = "", ylab = "",
           col.axis = pal$grey, cex.axis = .86)
      abline(a = 0, b = 1, col = pal$amber, lwd = 1.5)
      graphics::points(expected, values, pch = 16, cex = .65, col = adjustcolor(pal$blue, .65))
      graphics::mtext(labels[j], side = 3, line = .55, font = 2, cex = .9)
    }
  }, width = if (cols == 1) 4.3 else 8.4, height = max(3.2, rows * 2.65), hint = hint)
}

dr_qq_plots <- function(d) {
  if (is.null(d$x)) return(list())
  pages <- list()
  for (start in seq(1L, ncol(d$x), by = 9L)) {
    end <- min(start + 8L, ncol(d$x))
    title <- "正态 Q–Q 图"
    if (ncol(d$x) > 9L) title <- sprintf("%s · 第 %d–%d 项", title, start, end)
    index <- start:end
    pages[[title]] <- dr_qq_page(d$x[, index, drop = FALSE], dr_plot_labels(d$labels)[index])
  }
  pages
}

dr_equations <- function(coefs, terms) {
  apply(coefs, 2, function(b) {
    rhs <- paste(sprintf("%+.4g×%s", b, terms), collapse = " ")
    sub("^\\+", "", rhs)
  })
}

# 在统一尺度按特征分解求主轴。整列变号同步作用于系数、载荷、得分和回归还原。
pca_axes <- function(A, orient, flip) {
  eig <- eigen(A, symmetric = TRUE)
  values <- pmax(eig$values, 0)
  V <- eig$vectors
  dimnames(V) <- list(colnames(A), paste0("PC", seq_along(values)))
  if (!orient %in% c("largest", "sum", "eigen", "rotation")) stop("未知的特征向量方向设置，请重新选择。")
  if (orient == "rotation") {
    if (ncol(A) != 2) stop("二维纯旋转定向仅适用于 2 项指标。")
    if (V[1, 1] < 0) V[, 1] <- -V[, 1]
    if (det(V) < 0) V[, 2] <- -V[, 2]
  } else if (orient != "eigen") {
    ref <- if (orient == "sum") colSums(V) else apply(V, 2, function(v) v[which.max(abs(v))])
    V[, ref < 0] <- -V[, ref < 0]
  }
  if (length(flip)) {
    if (!all(flip %in% seq_along(values))) stop("需要翻转的轴编号超出有效范围，请检查输入。")
    V[, flip] <- -V[, flip, drop = FALSE]
  }
  # 相关载荷是原变量与得分的相关。协方差阵下还需除以原变量标准差。
  C <- sweep(V, 2, sqrt(values), "*") / sqrt(diag(A))
  C[, values <= max(values) * .Machine$double.eps * length(values)] <- NA_real_
  list(V = V, values = values, C = C)
}

pca_axis_text <- function(axes, ix, labels, axis_names, grades = FALSE) {
  V <- axes$V[, ix, drop = FALSE]
  if (length(axis_names) && length(axis_names) != ncol(V)) stop("主成分名称的个数须与保留的主成分数一致，或将命名栏留空。")
  if (length(axis_names)) colnames(V) <- paste0(colnames(V), "（", axis_names, "）")
  paragraphs <- brief <- character(ncol(V))
  short_labels <- if (ncol(V) > 3L) rownames(V) else labels
  # 简答中用短而唯一的变量含义代替重复的编码，详解和表中保留原码。
  plain <- sub("^[^（]+（(.+)）$", "\\1", short_labels)
  if (!anyDuplicated(plain) && all(nchar(plain) <= 10)) short_labels <- plain
  for (j in seq_len(ncol(V))) {
    b <- V[, j]
    top <- order(abs(b), decreasing = TRUE)[seq_len(min(3L, length(b)))]
    evidence <- paste(sprintf("%s %+.3f", labels[top], b[top]), collapse = "、")
    pos <- b > 1e-8
    neg <- b < -1e-8
    if (any(pos) && any(neg)) {
      positive <- which(pos)[order(abs(b[pos]), decreasing = TRUE)]
      negative <- which(neg)[order(abs(b[neg]), decreasing = TRUE)]
      pos_txt <- dr_names(labels[positive], 3)
      neg_txt <- dr_names(labels[negative], 3)
      sp_l <- if (grepl("[A-Za-z0-9]$", pos_txt)) " " else ""
      sp_r <- if (grepl("^[A-Za-z0-9]", neg_txt)) " " else ""
      sp_e <- if (grepl("[A-Za-z0-9]$", neg_txt)) " " else ""
      direction <- sprintf("%s%s与%s%s%s系数符号相反，形成对比，得分越高说明前者相对越突出。",
                           pos_txt, sp_l, sp_r, neg_txt, sp_e)
      # 同一方向的系数接近时，合并说明这组指标的含义。
      leading <- function(indices) {
        prominent <- indices[abs(b[indices]) >= .8 * abs(b[indices[1]])]
        dr_names(short_labels[prominent], 3)
      }
      short <- if (grades) {
        sprintf("反映 %s 与 %s 的相对差异，得分越高，前者的成绩相对越好", leading(positive), leading(negative))
      } else {
        sprintf("反映 %s 与 %s 的对比，得分越高说明前者相对越突出", leading(positive), leading(negative))
      }
      if (min(sum(b[pos]^2), sum(b[neg]^2)) < .01) {
        direction <- sprintf("另一侧系数平方和不足 1%%，该轴变异主要由 %s 决定（系数 %+.3f）。", labels[top[1]], b[top[1]])
        short <- sprintf("主要反映 %s 的变化（系数 %+.2f）", short_labels[top[1]], b[top[1]])
      }
    } else {
      same_sign <- if (any(pos)) "正" else "负"
      change <- if (any(pos)) "高" else "低"
      all_nonzero <- all(pos | neg)
      coef_scope <- if (all_nonzero) "各指标系数" else "非零系数"
      if (grades && all_nonzero) {
        direction <- sprintf("各科系数均为%s，得分越高说明整体成绩越%s。", same_sign, change)
        short <- sprintf("反映整体成绩，各科系数均为%s，%s", same_sign,
                         if (any(pos)) "成绩越好则得分越高" else "成绩越好则得分越低")
      } else if (sum(pos | neg) == 1L) {
        short <- sprintf("主要反映 %s 的变化（系数 %+.2f）", short_labels[top[1]], b[top[1]])
        direction <- paste0(short, "。")
      } else {
        direction <- sprintf("%s均为%s，得分越高说明这些指标的综合水平越%s。", coef_scope, same_sign, change)
        short <- sprintf("反映各项指标的整体水平，%s均为%s，其中 %s 的权重最大（%+.2f）",
                         coef_scope, same_sign, short_labels[top[1]], b[top[1]])
      }
    }
    brief[j] <- sprintf("%s（%.1f%%）%s", colnames(V)[j], 100 * axes$values[j] / sum(axes$values), short)
    paragraphs[j] <- sprintf("%s 解释总方差的 %.2f%%，主要得分系数依次为 %s。%s", colnames(V)[j],
                             100 * axes$values[j] / sum(axes$values), evidence, direction)
  }
  weak <- apply(abs(axes$C[, ix, drop = FALSE]), 1, max) < .3
  if (any(weak)) {
    weak_txt <- dr_names(labels[weak])
    sp <- if (grepl("[A-Za-z0-9]$", weak_txt)) " " else ""
    paragraphs <- c(paragraphs, paste0(weak_txt, sp, "与各保留主成分的相关系数绝对值均低于 0.3，降维后这些指标保留的信息较少。"))
  }
  separator <- "。"
  list(text = paragraphs, brief = paste0(paste(brief, collapse = separator), "。"))
}

pca_geometry <- function(d, A, axes, z, weights) {
  vars <- colnames(A)
  p <- ncol(A)
  W <- cbind(等权平均 = rep(1 / p, p), 等权单位方向 = rep(1 / sqrt(p), p))
  if (length(weights)) {
    if (length(weights) != p || any(!is.finite(weights)) || !any(weights != 0)) stop("自定义权重须按所选指标顺序逐项填写，且不能全为 0。")
    W <- cbind(W, 自定组合 = weights, 自定单位方向 = weights / sqrt(sum(weights^2)))
    if (all(weights >= 0)) W <- cbind(W, 学分权重 = weights / sum(weights))
  }
  W <- cbind(W, 首轴绝对值归一 = abs(axes$V[, 1]) / sum(abs(axes$V[, 1])))
  rownames(W) <- vars
  combo <- data.frame(组合 = colnames(W), 权重长度 = sqrt(colSums(W^2)),
                      分析尺度方差 = diag(crossprod(W, A %*% W)), row.names = NULL)
  if (!is.null(d$S)) combo$原尺度方差 <- diag(crossprod(W, d$S %*% W))
  if (!is.null(d$x)) combo$原尺度均值 <- drop(colMeans(d$x) %*% W)
  tables <- list(线性组合 = combo, 组合权重 = dr_table(W))
  if (!is.null(d$x)) tables$原尺度线性组合 <- data.frame(d$keys, d$x %*% W, check.names = FALSE)
  plots <- list()
  note <- NULL
  if (length(weights)) {
    note <- sprintf("按题给权重构成的线性组合在分析尺度上的方差为 %.4g。将权重向量化为单位长度后方差为 %.4g，而同一尺度下第一主成分的方差为 %.4g。",
                    combo$分析尺度方差[3], combo$分析尺度方差[4], axes$values[1])
  }
  if (p == 2) {
    V <- axes$V
    angle <- atan2(V[2, 1], V[1, 1]) * 180 / pi
    alt <- matrix(c(1, 1, -1, 1), 2, 2) / sqrt(2)
    alt_cov <- crossprod(alt, A %*% alt)
    tables$二维旋转 <- data.frame(首轴角度 = angle, 基底行列式 = det(V),
                              四十五度方差1 = alt_cov[1, 1], 四十五度方差2 = alt_cov[2, 2],
                              四十五度协方差 = alt_cov[1, 2])
    note <- c(note, sprintf("在分析尺度上，第一主轴与 %s 正半轴的有向夹角为 %.2f°。两个主轴的方差分别为 %.4g 和 %.4g，合计 %.4g。若换为 45° 方向的正交基，两个新坐标间的协方差为 %.4g。",
                    vars[1], angle, axes$values[1], axes$values[2], sum(axes$values), alt_cov[1, 2]))
    if (!is.null(z)) plots$二维主轴 <- exam_plot(function() {
      lim <- max(abs(z)) * 1.08
      plot(z, asp = 1, xlim = c(-lim, lim), ylim = c(-lim, lim), pch = 16, cex = .7,
           bty = "l", col = .toolkit_palette$grey, main = "主轴与投影方向")
      abline(h = 0, v = 0, lty = 3)
      for (j in 1:2) {
        a <- V[, j] * min(2 * sqrt(axes$values[j]), lim)
        if (sum(a^2) > 1e-12) arrows(-a[1], -a[2], a[1], a[2], length = .09, lwd = 2,
                                  col = c(.toolkit_palette$blue, .toolkit_palette$amber)[j])
      }
      legend("topright", c("PC1", "PC2"), col = c(.toolkit_palette$blue, .toolkit_palette$amber), lwd = 2, bty = "n")
    }, hint = "蓝色箭头沿第一主轴，点在这个方向上投影的方差最大。橙色箭头沿与它垂直的第二主轴。")
  }
  list(tables = tables, plots = plots, text = note)
}

# 比较全部可识别维度下的原量纲系数。主成分得分在训练样本中正交。
pca_regression <- function(d, y, yname, axes, scores, selection, divisor, ridge_lambda,
                           ridge_max, ridge_step) {
  X <- d$x
  if (sd(y) == 0) stop("回归结局为常数，方差为 0，无法拟合回归或比较拟合优度。")
  r <- selection$rank
  k <- selection$k
  T <- scores[, seq_len(r), drop = FALSE]
  yc <- y - mean(y)
  gamma <- drop(crossprod(T, yc)) / colSums(T^2)
  directions <- sweep(axes$V[, seq_len(r), drop = FALSE], 2, gamma, "*") / divisor
  slopes <- directions
  if (r > 1) {
    for (j in 2:r) slopes[, j] <- slopes[, j - 1] + directions[, j]
  }
  intercepts <- mean(y) - drop(colMeans(X) %*% slopes)
  pred <- sweep(X %*% slopes, 2, intercepts, "+")
  r2 <- 1 - colSums((pred - y)^2) / sum(yc^2)
  ols <- lm.fit(cbind(截距 = 1, X), y)
  r2_ols <- 1 - sum(ols$residuals^2) / sum(yc^2)
  coeff <- data.frame(模型 = paste0("PCR ", seq_len(r)), 截距 = intercepts, t(slopes),
                      R方 = r2, row.names = NULL, check.names = FALSE)
  coeff[nrow(coeff) + 1, ] <- c(list("OLS"), as.list(c(ols$coefficients, r2_ols)))
  tables <- list(原量纲回归对照 = coeff,
                 成分回归 = data.frame(主成分 = colnames(T), 成分系数 = gamma, 累计R方 = r2,
                                       增量R方 = diff(c(0, r2)), row.names = NULL),
                 回归拟合值 = data.frame(d$keys, 实测 = y, 主成分回归 = pred[, k], 普通最小二乘 = ols$fitted.values))
  tables$含结局相关阵 <- dr_table(cor(cbind(X, setNames(data.frame(y), yname))))
  changed <- colnames(X)[which(slopes[, k] * ols$coefficients[-1] < 0)]
  message <- if (k == ncol(X)) "保留全部主成分时，还原后的回归系数和拟合值与普通最小二乘回归完全一致。" else
    if (r < ncol(X)) "自变量设计阵不满秩，普通最小二乘回归系数不唯一。" else
      sprintf("与普通最小二乘回归（R² = %.4f）相比，主成分回归的样本内 R² 降低了 %.3f 个百分点。", r2_ols, 100 * (r2_ols - r2[k]))
  if (length(changed)) message <- paste0(message, "其中 ", dr_names(changed), " 的回归系数符号发生改变，说明其估计方向对成分取舍较敏感。")
  brief <- sprintf("以 %s 为结局，用前 %d 个主成分拟合回归的 R² = %.4f，普通最小二乘回归的 R² = %.4f。", yname, k, r2[k], r2_ols)
  if (length(changed)) {
    term <- changed[1]
    brief <- paste0(brief, sprintf("其中 %s 的回归系数从普通最小二乘的 %.4f 变为 %.4f，方向对成分取舍较敏感。",
                                   term, ols$coefficients[term], slopes[term, k]))
  }
  if (r < ncol(X)) brief <- sprintf("自变量设计阵不满秩，普通最小二乘回归系数不唯一。以 %s 为结局，主成分回归的 R² = %.4f。", yname, r2[k])
  if (k < r) {
    last <- (k + 1):r
    delta <- diff(c(0, r2))
    most <- last[which.max(delta[last])]
    message <- paste0(message, sprintf("在被舍弃的成分中，PC%d 对结局的增量 R² 最大，为 %.4f。", most, delta[most]))
  }
  signs <- ifelse(slopes[, k] >= 0, "+", "−")
  rhs <- paste(sprintf("%s %.4g×%s", signs, abs(slopes[, k]), colnames(X)), collapse = " ")
  text <- sprintf("以 %s 为结局，用前 %d 个主成分得分建立回归，得分尺度上的截距即结局均值 %.4g。将系数还原到原始指标尺度后，%s 的预测值 = %.4g %s，样本内 R² = %.4f。%s",
                  yname, k, mean(y), yname, intercepts[k], rhs, r2[k], message)
  plots <- list()
  if (!is.null(ridge_lambda)) {
    ridge <- pca_ridge(X, y, ridge_lambda, ridge_max, ridge_step)
    tables$岭回归路径 <- ridge$path
    tables$回归拟合值$指定岭回归 <- ridge$predicted
    tables$原量纲回归对照 <- rbind(tables$原量纲回归对照, ridge$comparison)
    plots$岭迹 <- ridge$plot
    text <- c(text, ridge$text)
  }
  list(tables = tables, plots = plots, text = text, brief = brief)
}

pca_ridge <- function(X, y, ridge_lambda, ridge_max, ridge_step) {
  yc <- y - mean(y)
  dr_number(ridge_lambda, "指定岭参数", 0)
  dr_number(ridge_max, "岭参数上限", ridge_lambda)
  dr_number(ridge_step, "岭参数步长", max(1e-10, ridge_max / 2000), ridge_max)
  grid <- seq(0, ridge_max, by = ridge_step)
  grid[abs(grid - ridge_lambda) < ridge_step * 1e-10] <- ridge_lambda
  grid <- sort(unique(c(grid, ridge_lambda, ridge_max)))
  # MASS::lm.ridge 按均方根标准化 X。直接在其 SVD 尺度计算，可安全处理零奇异值。
  xc <- scale(X, scale = FALSE)
  rms <- sqrt(colMeans(xc^2))
  s <- svd(sweep(xc, 2, rms, "/"))
  keep <- s$d > max(s$d) * max(dim(X)) * .Machine$double.eps
  vals <- s$d[keep]
  left <- s$u[, keep, drop = FALSE]
  denom <- outer(vals^2, grid, "+")
  b <- (s$v[, keep, drop = FALSE] %*% (vals * drop(crossprod(left, yc)) / denom)) / rms
  b0 <- mean(y) - drop(colMeans(X) %*% b)
  sse <- colSums((sweep(X %*% b, 2, b0, "+") - y)^2)
  gcv <- sse / (nrow(X) - colSums(vals^2 / denom))^2
  ridge_r2 <- 1 - sse / sum(yc^2)
  best <- which.min(gcv)
  manual <- match(ridge_lambda, grid)
  path <- data.frame(岭参数 = grid, GCV = gcv, R方 = ridge_r2, 截距 = b0, t(b),
                     row.names = NULL, check.names = FALSE)
  names(path)[4 + seq_len(ncol(X))] <- colnames(X)
  predicted <- drop(b0[manual] + X %*% b[, manual])
  show <- unique(c(manual, best))
  comparison <- data.frame(模型 = paste0("岭 λ=", grid[show]), 截距 = b0[show], t(b[, show, drop = FALSE]),
                           R方 = ridge_r2[show], check.names = FALSE)
  names(comparison)[2 + seq_len(ncol(X))] <- colnames(X)
  plot <- exam_plot(function() {
    cols <- grDevices::hcl.colors(ncol(X), "Dark 3")
    matplot(grid, t(b), type = "l", lty = 1, lwd = 2, col = cols, bty = "l",
            xlab = "岭参数", ylab = "原量纲系数", main = "岭迹图")
    abline(h = 0, v = grid[best], lty = 3)
    if (ncol(X) <= 12) legend("topright", colnames(X), col = cols, lty = 1, bty = "n")
  }, hint = "沿横轴向右看各系数何时趋于稳定。竖虚线标出广义交叉验证误差最小的岭参数。")
  text <- sprintf("岭回归取指定岭参数 λ = %g 时，样本内 R² = %.4f。按广义交叉验证（GCV）准则，λ = %g 时 GCV 最小，对应 R² = %.4f。", ridge_lambda, ridge_r2[manual], grid[best], ridge_r2[best])
  if (grid[best] == ridge_max) text <- paste0(text, "该最小值落在当前搜索上界，可适当调高上限继续观察。")
  list(path = path, predicted = predicted, comparison = comparison, plot = plot, text = text)
}

# 按未舍入得分确定最高分，并列时列出各对象。两种排名的首位相同时合写一句。
pca_ranking_text <- function(d, pc1, composite = NULL) {
  leaders <- function(rows) {
    shown <- exam_ref_list(d$references[head(rows, 3L)])
    if (length(rows) > 3L) shown <- paste0(shown, "等 ", exam_count(length(rows), d$subject, full = FALSE))
    shown
  }
  sentence <- function(what, score, rows) {
    tie <- if (length(rows) > 1L) "并列" else ""
    sprintf("%s%s最高的是%s（%.4f）。", what, tie, leaders(rows), max(score))
  }
  first <- which(pc1 == max(pc1))
  result <- sentence("第一主成分得分", pc1, first)
  if (is.null(composite)) return(result)
  top <- which(composite == max(composite))
  if (identical(first, top)) {
    rank <- if (length(top) == 1L) "均列第一" else "均并列第一"
    return(sprintf("%s在两项排名中%s，第一主成分得分为 %.4f，加权综合得分为 %.4f。",
                   leaders(top), rank, max(pc1), max(composite)))
  }
  paste0(result, sentence("加权综合得分", composite, top))
}

pca_individuals <- function(d, axes, z, sel, A, group, drop_vars) {
  scores <- z %*% axes$V
  ix <- seq_len(sel$k)
  wt <- axes$values[ix] / sum(axes$values[ix])
  index <- drop(scores[, ix, drop = FALSE] %*% wt)
  rank_pc1 <- rank(-scores[, 1])
  indiv <- data.frame(d$keys, scores[, ix, drop = FALSE], 首轴排名 = rank_pc1,
                      贡献率加权 = index, 加权排名 = rank(-index), check.names = FALSE)
  tables <- list(个体得分 = indiv,
                 得分协方差阵 = dr_table(cov(scores), "成分"),
                 综合权重 = data.frame(主成分 = colnames(scores)[ix], 归一化权重 = wt))
  best <- pca_ranking_text(d, scores[, 1], if (sel$k > 1) index)
  contrast <- apply(axes$V[, ix, drop = FALSE], 2, function(b) any(b < -1e-8) && any(b > 1e-8))
  ranking <- if (any(contrast)) {
    if (sel$k == 1) "第一主成分正负系数相间，反映的是指标间的相对差异，不宜直接当作整体高低的排名。" else
      "所保留的成分中包含正负系数相间的对比轴，按方差贡献率加权得到的综合得分也会混入结构偏向差异。"
  } else "各指标系数方向一致，可按第一主成分得分比较整体水平。"
  text <- paste0(if (sel$k > 1) "将各保留主成分的方差贡献率归一化作为权重，计算每个对象的加权综合得分。", best, ranking)
  brief <- c(综合评价 = best)
  if (rcond(d$R) >= 1e-12) {
    dist2 <- mahalanobis(d$x, colMeans(d$x), d$S, tol = 0)
    log_density <- -.5 * (ncol(d$x) * log(2 * pi) + as.numeric(determinant(d$S)$modulus) + dist2)
    tables$多元正态密度 <- data.frame(d$keys, 马氏距离平方 = dist2, 对数密度 = log_density, 密度 = exp(log_density))
  }
  if (length(drop_vars)) {
    left <- setdiff(colnames(A), drop_vars)
    if (length(left) < 2 || !all(drop_vars %in% colnames(A))) stop("删项敏感性分析需在所选指标中操作，且删除后至少保留两项指标。")
    reduced <- pca_axes(A[left, left], "largest", NULL)
    reduced_score <- drop(z[, left] %*% reduced$V[, 1])
    if (cor(reduced_score, scores[, 1]) < 0) reduced_score <- -reduced_score
    rank_new <- rank(-reduced_score)
    tables$删项排名对照 <- data.frame(d$keys, 原首轴 = scores[, 1], 删项首轴 = reduced_score,
                                   原排名 = rank_pc1, 删项排名 = rank_new, 名次上升 = rank_pc1 - rank_new)
    rank_cor <- cor(rank_pc1, rank_new)
    max_change <- max(abs(rank_pc1 - rank_new))
    brief <- c(brief, 删项对照 = sprintf("剔除 %s 后，新旧第一主成分排名的 Spearman 秩相关为 %.3f，最大名次变动为 %g 位。",
                                         dr_names(drop_vars), rank_cor, max_change))
    text <- c(text, sprintf("保持同一批样本并剔除 %s 后，第一主成分的方差贡献率由 %.2f%% 变为 %.2f%%。统一主轴方向后，新旧第一主成分得分的 Pearson 相关为 %.3f，排名的 Spearman 秩相关为 %.3f，最大名次变动为 %g 位。",
                            dr_names(drop_vars), sel$table$贡献率百分比[1], 100 * reduced$values[1] / sum(reduced$values),
                            cor(reduced_score, scores[, 1]), rank_cor, max_change))
  }
  group_id <- factor(rep("全体", nrow(d$x)))
  if (!is.null(group)) {
    group_id <- addNA(factor(group), ifany = TRUE)
    if (nlevels(group_id) > 30) stop("分组数量超过 30 类，请核对是否误将编号列选作了分组列。")
    levels(group_id)[is.na(levels(group_id))] <- "缺失组别"
    axis_ix <- seq_len(min(2L, sel$k))
    means <- aggregate(scores[, axis_ix, drop = FALSE], list(组别 = group_id), mean)
    means$例数 <- as.vector(table(group_id))
    tables$分组得分均值 <- means
    groups <- as.character(means$组别)
    group_names <- ifelse(grepl("组$|^缺失组别$", groups), groups, paste(groups, "组"))
    group_means <- sprintf("%s（%s）的 PC1 均值为 %.3f", group_names, exam_count(means$例数, d$subject, FALSE), means$PC1)
    if (sel$k >= 2) group_means <- paste0(group_means, sprintf("，PC2 均值为 %.3f", means$PC2))
    shown_groups <- if (length(group_means) > 5L) {
      paste0(paste(head(group_means, 5L), collapse = "。"), "。其余组别见分组得分均值表。")
    } else paste0(paste(group_means, collapse = "。"), "。")
    comparison <- shown_groups
    if (nrow(means) == 2L && sel$k >= 2) {
      comparison <- sprintf("%s 与 %s 的 PC1 均值分别为 %.2f 和 %.2f，PC2 均值分别为 %.2f 和 %.2f。",
                            group_names[1], group_names[2], means$PC1[1], means$PC1[2], means$PC2[1], means$PC2[2])
    }
    text <- c(text, paste0("按组别比较主成分得分，", shown_groups))
    brief <- c(if (length(drop_vars)) brief["删项对照"], 分组比较 = comparison)
  }
  score_hint <- if (sel$k == 1L) "箱内横线是得分中位数，箱体覆盖中间一半的得分。" else
    "每个点代表一条记录。两个点越近，它们在前两个主成分上的得分越相似。"
  plot_scores <- exam_plot(function() {
    cols <- grDevices::hcl.colors(nlevels(group_id), "Dark 3")
    if (sel$k == 1) {
      boxplot(scores[, 1] ~ group_id, col = cols, ylab = "PC1", xlab = "", main = "第一主成分得分")
    } else {
      labs <- sprintf("PC%d (%.1f%%)", 1:2, sel$table$贡献率百分比[1:2])
      plot(scores[, 1:2], pch = 16, col = adjustcolor(cols[group_id], .7), bty = "l",
           xlab = labs[1], ylab = labs[2], main = "主成分得分")
      abline(h = 0, v = 0, lty = 3)
      if (!is.null(group)) legend("topright", levels(group_id), col = cols, pch = 16, bty = "n", ncol = ceiling(length(cols) / 10))
    }
  }, hint = score_hint)
  list(tables = tables, plots = list(得分分布 = plot_scores), text = text, scores = scores, brief = brief)
}

# 两类降维题共用的手写检验结论。直接取本次适用性检验，不另行计算。
dr_brief_test <- function(d, diagnostics) {
  sample <- if (is.null(d$x)) {
    n <- if (is.na(d$n)) "未给出样本量" else paste("样本量为", d$n)
    paste0("题目仅给出矩阵，", n, "，无法计算个体得分")
  } else {
    paste("共纳入", exam_count(d$n, d$subject))
  }
  if (diagnostics$singular) return(paste0(sample, "。相关阵奇异或接近奇异，常规 KMO 和 Bartlett 球形检验均不适用。"))
  test <- diagnostics$tables$适用性检验
  kmo <- if (is.na(test$KMO)) "KMO 无法计算" else sprintf("KMO = %.3f", test$KMO)
  if (is.na(test$P值)) return(paste0(sample, "。", kmo, "，因样本量未知或不足，未做 Bartlett 球形检验。"))
  conclusion <- if (test$P值 >= test$检验水准) "未拒绝总体相关阵为单位阵的原假设，降维依据有限" else
    if (isTRUE(test$KMO < .6) && ncol(d$R) > 2) "总体相关阵显著偏离单位阵，但整体 KMO 偏低" else "指标间存在显著相关"
  level <- if (test$检验水准 == .05) "" else sprintf("（α = %g）", test$检验水准)
  sep <- if (is.null(d$x)) "。" else "，"
  sprintf("%s%s%s。Bartlett 检验 χ²(%d) = %.2f，%s%s，%s。",
          sample, sep, kmo, test$自由度, test$Bartlett卡方, p_phrase(test$P值), level, conclusion)
}

#' 相关阵或协方差阵主成分分析。vars 为指标名，y 为可选连续结局，
#' group 仅用于分组展示。返回 exam_res，models 内保留原精度主轴和得分。
run_pca <- function(data, vars, id_col = NULL, input_type = "raw", n_obs = NULL,
                    basis = "cor", rule = if (missing(k)) "kaiser" else "manual", k = 2, target = .8, alpha = .05,
                    orient = "largest", flip = NULL, weights = NULL, drop_vars = NULL, axis_names = NULL,
                    y = NULL, group = NULL, ridge_lambda = 3, ridge_max = 10,
                    ridge_step = .1) {
  args <- mget(setdiff(names(formals(run_pca)), "data"), envir = environment())
  d <- dr_input(data, vars, id_col, input_type, n_obs, y)
  if (!is.null(group) && (!group %in% names(data) || group %in% vars)) stop("分组列应独立于降维指标，请另选分组列。")
  A <- switch(basis, cor = d$R, cov = d$S, stop("分析矩阵应选择 cor（相关阵）或 cov（协方差阵）。"))
  if (is.null(A)) stop("仅输入相关阵时无法恢复原始方差，请选择基于相关阵分析。")
  if (is.null(d$x) && (length(group) || length(drop_vars))) stop("分组比较和删项排名对照均需要原始个体数据，仅输入矩阵无法进行。")
  standardized <- basis == "cor"
  diag_res <- dr_diagnostics(d, alpha)
  axes <- pca_axes(A, orient, flip)
  sel <- dr_selection(axes$values, rule, k, target, standardized, "主成分")
  ix <- seq_len(sel$k)
  basis_text <- if (is.null(d$x)) {
    if (standardized) "分析基于标准化尺度的相关阵，各指标的初始方差均为 1。" else
      "分析基于题给协方差阵，保留各指标原始量纲，方差较大的指标更容易影响主成分方向。"
  } else if (standardized) {
    "分析基于相关阵，即先将各项指标减均值再除以样本标准差，使各指标具有相同的初始方差 1。"
  } else {
    "分析基于协方差阵，仅对各项指标减均值并保留原始量纲，因此方差较大的指标更容易影响主成分方向。"
  }
  unit <- if (standardized) "标准化" else "中心化"
  equations <- dr_equations(axes$V[, ix, drop = FALSE], paste0(unit, "(", vars, ")"))
  tables <- list(特征值与贡献率 = sel$table, 得分系数 = dr_table(axes$V),
                 相关载荷 = dr_table(axes$C), 得分方程 = data.frame(成分 = names(equations), 得分 = equations))
  tables <- c(tables, diag_res$tables)
  tables$矩阵性质 <- data.frame(迹 = sum(diag(A)), 特征值之和 = sum(axes$values), 行列式 = det(A),
                               数值秩 = sel$rank, 特征向量正交误差 = max(abs(crossprod(axes$V) - diag(ncol(A)))))
  if (!is.null(d$S)) {
    tables$协方差阵 <- dr_table(d$S)
    if (rcond(d$S) >= 1e-12) tables$协方差阵的逆 <- dr_table(solve(d$S))
  }
  axis_report <- pca_axis_text(axes, ix, d$labels, axis_names, isTRUE(d$grades))
  notes <- c(paste0(d$text, basis_text), diag_res$text, sel$text,
             "各主成分之间互不相关，各自的方差等于对应的特征值。单位特征向量给出得分方程中的系数，相关载荷则表示原指标与各主成分得分之间的相关系数。",
             axis_report$text)
  basis_name <- if (standardized) "相关阵" else "协方差阵"
  brief <- c(适用性 = dr_brief_test(d, diag_res), 保留个数 = paste0(basis_name, "中", sel$brief),
             成分含义 = axis_report$brief)
  plots <- list(碎石图 = dr_scree(sel, target))
  z <- NULL
  scores <- NULL
  if (!is.null(d$x)) {
    divisor <- if (standardized) sqrt(diag(d$S)) else rep(1, ncol(d$x))
    z <- scale(d$x, scale = divisor)
    tables$描述统计 <- d$desc
    tables$分析尺度数据 <- data.frame(d$keys, z, check.names = FALSE)
    tables$离差阵 <- dr_table(d$S * (d$n - 1))
    individuals <- pca_individuals(d, axes, z, sel, A, if (!is.null(group)) data[[group]][d$keys$原行号],
                                   drop_vars)
    scores <- individuals$scores
    tables <- c(tables, individuals$tables)
    plots <- c(plots, individuals$plots)
    include_ranking <- is.null(y) && is.null(group)
    notes <- c(notes, if (include_ranking) individuals$text else individuals$text[-1])
    extra <- individuals$brief
    if (!include_ranking) extra <- extra[names(extra) != "综合评价"]
    brief <- c(brief, extra)
  }
  geometry <- pca_geometry(d, A, axes, z, weights)
  tables <- c(tables, geometry$tables)
  plots <- c(plots, geometry$plots)
  notes <- c(notes, geometry$text)
  if (length(vars) == 2 && is.null(y)) {
    brief["主轴方向"] <- sprintf("第一主轴与 %s 正半轴的有向夹角为 %.2f°，两主轴的方差分别为 %.4g 和 %.4g。",
                                  vars[1], tables$二维旋转$首轴角度, axes$values[1], axes$values[2])
  }
  if (!is.null(y)) {
    reg <- pca_regression(d, data[[y]][d$keys$原行号], y, axes, scores, sel, divisor,
                          ridge_lambda, ridge_max, ridge_step)
    tables <- c(reg$tables, tables)
    plots <- c(plots, reg$plots)
    notes <- c(notes, reg$text)
    brief["主成分回归"] <- reg$brief
  }
  loading_name <- if (sel$k == 1L) "第一主成分载荷" else "变量相关圆"
  plots[[loading_name]] <- pca_loading_plot(axes$C, d$labels, sel)
  plots <- c(plots, dr_qq_plots(d))
  meta <- list(n = d$n, k = sel$k, y = y, kmo = if (diag_res$singular) NA_real_ else tables$适用性检验$KMO,
               explained = sel$table$累计百分比[sel$k], brief = brief)
  new_exam_res("pca", if (is.null(y)) "主成分分析与综合评价" else "主成分分析与主成分回归",
               mv_call_code("run_pca", args), tables, Filter(Negate(is.null), plots), paste(notes, collapse = "\n\n"),
               meta = meta, models = list(axes = axes, scores = scores))
}

dr_guess_type <- function(df, vars) {
  if (length(vars) < 2L || length(vars) != nrow(df) || !all(vars %in% names(df))) return("raw")
  block <- as.matrix(df[vars])
  if (!is.numeric(block) || any(!is.finite(block)) || max(abs(block - t(block))) > 1e-7) return("raw")
  if (all(abs(diag(block) - 1) < 1e-7)) "cor" else "cov"
}

dr_controls <- function(prefix, noun, target, manual, k, type) {
  id <- function(key) paste0(prefix, "_", key)
  shiny::tagList(
    shiny::selectInput(id("input_type"), "输入数据", c("每行一个对象" = "raw", "相关阵" = "cor", "协方差阵" = "cov"), selected = type),
    shiny::conditionalPanel(sprintf("input.%s_input_type !== 'raw'", prefix),
      shiny::helpText("请按行列相同的指标顺序选中整个方阵，样本量未知时留空即可。"),
      shiny::textInput(id("n_obs"), "原样本量", value = "", placeholder = "未知时留空")),
    shiny::selectInput(id("rule"), paste0(noun, "保留准则"),
      c("特征值大于平均值（相关阵为 1）" = "kaiser", "累计贡献率达标" = "cumulative",
        "按题意指定个数" = "manual"), selected = if (manual) "manual" else "kaiser"),
    shiny::conditionalPanel(sprintf("input.%s_rule === 'manual'", prefix),
      shiny::numericInput(id("k"), paste0(noun, "个数"), k, min = 1, step = 1)),
    shiny::numericInput(id("target"), "累计贡献率目标（%）", target, min = 1, max = 100, step = 1),
    shiny::numericInput(id("alpha"), "检验水准", .05, min = .0001, max = .9999, step = .01)
  )
}

dr_args <- function(input, prefix) {
  get_value <- function(key) input[[paste0(prefix, "_", key)]]
  n_obs <- NULL
  n_text <- get_value("n_obs")
  if (!identical(get_value("input_type"), "raw") && length(n_text) && !is.na(n_text) && nzchar(trimws(n_text))) {
    n_obs <- suppressWarnings(as.numeric(n_text))
    dr_number(n_obs, "原样本量（至少 3 的整数）", 3, Inf, TRUE)
  }
  list(input_type = get_value("input_type"), n_obs = n_obs, rule = get_value("rule"),
       k = get_value("k"), target = get_value("target") / 100, alpha = get_value("alpha"))
}

pca_controls <- function(df, vars) {
  other <- setdiff(names(df), vars)
  numeric_cols <- other[vapply(df[other], is.numeric, logical(1))]
  default_pcr <- "glu" %in% numeric_cols
  grip <- setequal(vars, c("L_max", "R_max"))
  type <- dr_guess_type(df, vars)
  shiny::tagList(
    shiny::selectInput("pca_basis", "分析矩阵", c("相关阵 · 标准化" = "cor", "协方差阵 · 仅中心化" = "cov"),
                       selected = if (grip || type == "cov") "cov" else "cor"),
    dr_controls("pca", "主成分", 80, default_pcr, 2, type),
    shiny::conditionalPanel("input.pca_input_type === 'raw'",
      shiny::selectInput("pca_y", "主成分回归结局（可选）", c("不拟合回归" = "", exam_choices(df, numeric_cols)),
                         selected = if (default_pcr) "glu" else ""),
      shiny::conditionalPanel("input.pca_y && input.pca_y.length > 0",
        shiny::checkboxInput("pca_ridge", "对照岭回归", TRUE),
        shiny::conditionalPanel("input.pca_ridge",
          shiny::numericInput("pca_lambda", "指定岭参数", 3, min = 0, step = .1),
          shiny::numericInput("pca_max", "岭参数搜索上限", 10, min = .001),
          shiny::numericInput("pca_step", "搜索步长", .1, min = .0001))),
      shiny::selectInput("pca_group", "分组展示（可选）", c("全部对象" = "", exam_choices(df, other)),
                         selected = if ("diagnosis" %in% other) "diagnosis" else ""),
      shiny::selectInput("pca_drop", "另做删项前后排名对照", exam_choices(df, as.character(vars)), multiple = TRUE)),
    shiny::textInput("pca_names", "按轴顺序命名（可选）", placeholder = "如 整体水平,文理偏向"),
    shiny::tags$details(shiny::tags$summary("方向、线性组合与学分权重"),
      shiny::selectInput("pca_orient", "轴的方向", c("绝对值最大系数取正" = "largest", "系数之和取正" = "sum",
          "保留 eigen 方向" = "eigen", "二维纯旋转" = "rotation"),
          selected = if (grip) "rotation" else "largest"),
      shiny::textInput("pca_flip", "另行翻转的轴编号（逗号分隔）", placeholder = "例如 2,3"),
      shiny::textInput("pca_weights", "按指标顺序输入权重或学分", placeholder = "例如 0.6,0.4"),
      shiny::helpText(shiny::textOutput("pca_variable_order", inline = TRUE)))
  )
}

pca_args <- function(input) {
  raw <- identical(input$pca_input_type, "raw")
  c(dr_args(input, "pca"), list(
    basis = input$pca_basis, orient = input$pca_orient, flip = dr_vector(input$pca_flip, TRUE),
    weights = dr_vector(input$pca_weights, TRUE), axis_names = dr_vector(input$pca_names), drop_vars = if (raw) input$pca_drop,
    y = if (raw && isTRUE(nzchar(input$pca_y))) input$pca_y,
    group = if (raw && isTRUE(nzchar(input$pca_group))) input$pca_group,
    ridge_lambda = if (isTRUE(input$pca_ridge)) input$pca_lambda,
    ridge_max = input$pca_max, ridge_step = input$pca_step))
}
