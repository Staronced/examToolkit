## 聚类分析 | 本年课件第 7–27 页、两次课堂 R 脚本及 31 省作业
## Q 型聚类的对象是行，R 型是列。分类标签仅用于描述和回填，不做组间显著性检验。

.cl_distance <- c(euclidean = "欧氏距离", manhattan = "绝对值距离", maximum = "切比雪夫距离",
                  minkowski = "明氏距离", canberra = "兰氏距离（求和）", canberra_mean = "兰氏距离（平均）",
                  mahalanobis = "马氏距离", matching = "配合距离", binary = "Jaccard 距离", gower = "Gower 混合距离")
.cl_linkage <- c(single = "最短距离法", complete = "最长距离法", average = "类平均法",
                 ward.D2 = "离差平方和法（Ward.D2）", centroid = "重心法（课堂 R 原距离）",
                 centroid_geom = "重心法（几何重心）", median = "中间距离法",
                 average_rms = "类平均法（均方根距离）", flexible = "可变类平均法")
.cl_similarity <- c(pearson = "Pearson 相关", spearman = "Spearman 秩相关", kendall = "Kendall 秩相关",
                    cosine = "夹角余弦", phi = "二分类点相关 φ", tetra = "四分相关（课件正弦近似）",
                    contingency = "Pearson 列联系数", cramer = "Cramér V（标准 min）",
                    cramer_slide = "课件第 11 页列联公式（max）")
.cl_transforms <- c(abs = "1 − |c|", signed = "1 − c", sine = "√(1 − c²)", squared = "1 − c²")
.cl_initial <- c(random = "随机多起点", rows = "按行号指定", manual = "输入中心矩阵", group = "预分组均值", density = "密度法",
                 quantile = "分位数初值", ward = "Ward 分组均值")
.cl_nongeometric <- c("matching", "binary", "gower")
.cl_general <- c("single", "complete", "average", "average_rms", "flexible")
.cl_colors <- c("#24608A", "#BF6410", "#087966", "#945695", "#B24942", "#517A21")
.cl_matrix_limit <- 80L
.cl_pair_limit <- 2000L

.cl_int <- function(value, label, lower = 1L) {
  if (length(value) != 1 || !is.finite(value) || value != floor(value) ||
      value < lower || value > .Machine$integer.max) {
    stop(label, "应为不小于 ", lower, " 的整数。")
  }
  as.integer(value)
}

.cl_row_numbers <- function(values, rows, label) {
  if (!length(values) || anyDuplicated(values) || !all(values %in% rows)) {
    stop(label, "请填写互不重复的有效行号。行号按输入表的原始位置从 1 开始，剔除缺失行后不重新编号。")
  }
  match(values, rows)
}

.cl_text <- function(x, n = 8L) {
  items <- utils::head(x, n)
  shown <- paste(items, collapse = "、")
  if (length(x) > n) {
    pad <- if (grepl("[A-Za-z0-9]$", utils::tail(items, 1L))) " " else ""
    paste0(shown, pad, "等 ", length(x), " 个")
  } else shown
}

# 前几类只列数字，将量词和称呼放在最后一个数字之后。
.cl_sizes <- function(sizes, subject) {
  if (length(unique(sizes)) == 1L) return(paste0("每类均有 ", exam_count(sizes[1], subject)))
  counts <- c(utils::head(sizes, -1L), exam_count(utils::tail(sizes, 1L), subject))
  paste0("各类分别有 ", paste(counts, collapse = "、"))
}

.cl_members <- function(x, limit = 8L) {
  shown <- exam_ref_list(utils::head(x, limit))
  if (length(x) > limit) paste0(shown, "等") else shown
}

.cl_matrix_table <- function(x, label = "对象") {
  tbl <- data.frame(rownames(x), unclass(x), check.names = FALSE, row.names = NULL)
  names(tbl) <- make.unique(c(label, colnames(x)))
  tbl
}

.cl_binary <- function(df) {
  as_binary <- function(x) {
    if (is.factor(x)) x <- as.character(x)
    if (!all(x %in% c(0, 1))) stop("二值指标必须编码为 0 和 1，并确认 1 代表阳性或具备该特征。")
    as.numeric(x)
  }
  vapply(df, as_binary, numeric(nrow(df)))
}

## 名义资料只比较标签，不对任意数字编码计算欧氏距离。
.cl_categories <- function(df, distance) {
  if (distance == "binary") return(stats::dist(.cl_binary(df), method = "binary"))
  if (distance == "matching") {
    df[] <- lapply(df, factor)
  } else {
    for (j in seq_along(df)) {
      if (is.character(df[[j]]) || is.logical(df[[j]])) df[[j]] <- factor(df[[j]])
    }
  }
  stats::as.dist(cluster::daisy(df, metric = "gower", warnBin = FALSE))
}

.cl_numeric <- function(df) {
  bad <- names(df)[!vapply(df, is.numeric, logical(1))]
  if (length(bad)) stop("当前距离度量要求数值指标，请检查 ", .cl_text(bad), "，或改用分类资料度量。")
  x <- as.matrix(df)
  if (!all(is.finite(x))) stop("数据中存在无穷大或非有限值，请核查原始数据。")
  x
}

.cl_q_data <- function(df, distance, standardize, power, need_pairs) {
  if (distance %in% .cl_nongeometric) {
    note <- switch(distance, matching = "各列均视为名义变量，两对象之间的距离等于取值不同的指标所占比例。",
                   binary = "仅比较至少一方取 1（阳性）的指标，双方同为 0（共同阴性）的指标不计入分母。两行全为 0 时，按 R 的约定将距离记为 0。",
                   gower = "数值指标按极差归一化到 0 至 1，有序因子按等级计距，名义变量和文本按取值是否相同计距。使用数字编码的名义变量需先指定为名义指标。")
    return(list(d = .cl_categories(df, distance), note = note))
  }
  x <- .cl_numeric(df)
  sd_x <- apply(x, 2, stats::sd)
  if (distance %in% c("canberra", "canberra_mean")) {
    if (any(x <= 0)) stop("课件定义的兰氏距离要求原始指标全部为正值，不能对标准化后的 Z 分数计算。")
    d <- stats::dist(x, method = "canberra")
    if (distance == "canberra_mean") d <- d / ncol(x)
    note <- "基于原始正值数据，逐项计算两数绝对差与两数之和的比值。取平均的兰氏距离与 R 默认求和值仅相差指标个数这一倍数。"
  } else if (distance == "mahalanobis") {
    ## 协方差分解 S = U' U，使白化空间的欧氏距离等于马氏距离。
    upper <- tryCatch(chol(stats::cov(x)), error = function(e) NULL)
    if (is.null(upper) || rcond(upper) < 1e-8) stop("协方差阵奇异或接近奇异，无法求逆计算马氏距离，请去掉共线冗余指标或改选欧氏距离。")
    x <- t(backsolve(upper, t(scale(x, scale = FALSE)), transpose = TRUE))
    dimnames(x) <- list(rownames(df), paste0("白化坐标", seq_len(ncol(x))))
    d <- stats::dist(x)
    note <- "利用样本协方差阵消除指标间的量纲差异与线性相关，并将平方马氏距离开方作为对象间距离。后续合并与平方和分解均在变换后的去相关坐标上进行。"
  } else {
    if (standardize && any(sd_x == 0)) stop("常数列的方差为 0，无法标准化，请先移除 ", .cl_text(names(sd_x)[sd_x == 0]), "。")
    if (distance == "minkowski" && (!is.finite(power) || power < 1)) stop("明氏距离的阶数 p 必须不小于 1。")
    if (standardize) x <- scale(x)
    d <- if (need_pairs) stats::dist(x, method = distance, p = power)
    note <- if (standardize) "具体做法是将各列减去样本均值再除以样本标准差，以消除量纲差异。" else "沿用原始尺度计算，数值跨度较大的指标更容易主导分组。"
    if (distance == "minkowski") note <- paste0(note, "本次明氏距离取 ", power, " 阶。")
  }
  list(x = x, d = d, note = note)
}

.cl_contingency <- function(df, method) {
  s <- diag(ncol(df))
  for (i in seq_len(ncol(df) - 1L)) {
    for (j in seq.int(i + 1L, ncol(df))) {
      counts <- table(factor(df[[i]]), factor(df[[j]]))
      n <- sum(counts)
      expected <- outer(rowSums(counts), colSums(counts)) / n
      chi2 <- sum((counts - expected)^2 / expected)
      denom <- switch(method, contingency = n + chi2,
                      cramer = n * min(dim(counts) - 1L), cramer_slide = n * max(dim(counts) - 1L))
      s[i, j] <- s[j, i] <- sqrt(chi2 / denom)
    }
  }
  s
}

.cl_similarity_matrix <- function(df, similarity) {
  constant <- vapply(df, function(x) length(unique(x)) < 2L, logical(1))
  if (any(constant) && similarity != "cosine") stop("常数列没有变异，无法计算该相似系数，请先移除 ", .cl_text(names(df)[constant]), "。")
  if (similarity %in% c("contingency", "cramer", "cramer_slide")) {
    return(.cl_contingency(df, similarity))
  }
  if (similarity %in% c("phi", "tetra")) {
    x <- .cl_binary(df)
    if (similarity == "phi") return(stats::cor(x))
    ## (+1/-1) 编码内积是同号数与异号数之差。此近似与一般四分相关极大似然估计有别。
    return(sin(pi / 2 * crossprod(2 * x - 1) / nrow(x)))
  }
  if (similarity %in% c("spearman", "kendall")) {
    for (j in seq_along(df)) if (is.ordered(df[[j]])) df[[j]] <- as.integer(df[[j]])
  }
  x <- .cl_numeric(df)
  if (similarity == "cosine") {
    if (any(colSums(x^2) == 0)) stop("存在全零向量，无法计算夹角余弦，请检查数据。")
    return(stats::cov2cor(crossprod(x)))
  }
  stats::cor(x, method = similarity)
}

.cl_r_data <- function(df, target, similarity, transform, id) {
  if (ncol(df) < 2L) stop("R 型聚类至少需要选择 2 个指标。")
  if (target == "corr") {
    s <- .cl_numeric(df)
    if (nrow(s) != ncol(s)) stop("输入的相关阵必须为方阵。请将行名列设为 ID，并选中其余全部数值列。")
    if (!is.null(id)) {
      if (anyDuplicated(id) || !setequal(id, names(df))) stop("相关阵的行 ID 必须与所选列名一一对应，且不能重复。")
      s <- s[match(names(df), id), , drop = FALSE]
    }
    if (max(abs(s - t(s))) > 1e-7 || max(abs(diag(s) - 1)) > 1e-7 || max(abs(s)) > 1 + 1e-7) {
      stop("相关阵必须对称，对角线全为 1，且所有元素都在 −1 至 1 之间。")
    }
    note <- ""
    if (min(eigen(s, symmetric = TRUE, only.values = TRUE)$values) < -1e-6) {
      note <- paste0(note, "该矩阵存在负特征值，以下仅将其作为一般相似系数矩阵用于聚类。")
    }
  } else {
    s <- .cl_similarity_matrix(df, similarity)
    note <- switch(similarity,
      cramer_slide = "采用课件第 11 页以行数减 1 与列数减 1 中较大者为分母的列联公式。标准 Cramér V 以较小者为分母，两者在非方形列联表上结果不同。",
      cramer = "标准 Cramér V 以行数减 1 与列数减 1 中较小者为分母，取值在 0 至 1 之间，反映分类变量的关联强弱。",
      contingency = "Pearson 列联系数的上界受列联表维数影响，跨表比较关联强弱时宜同时参考 Cramér V。",
      tetra = "采用课件基于同号与异号频数差的正弦近似公式，当潜在正态变量对半分组时最有依据。",
      cosine = "夹角余弦衡量未中心化向量的方向接近程度，平移数据原点可能改变聚类结果。",
      "")
  }
  dimnames(s) <- list(names(df), names(df))
  s[] <- pmin(1, pmax(-1, s))
  diag(s) <- 1
  dissimilarity <- switch(transform, abs = 1 - abs(s), signed = 1 - s,
                           sine = sqrt(1 - s^2), squared = 1 - s^2)
  if (any(s < 0)) {
    direction <- if (transform == "signed") "采用 1 − c 时区分正负方向，负相关较强的指标距离更远。" else
      "当前距离变换只看相关强弱，强负相关与强正相关的指标都可能归入同一类。"
    note <- paste0(note, direction)
  }
  list(s = s, d = stats::as.dist(dissimilarity), note = note)
}

.cl_prepare <- function(data, vars, id_col, target, distance, standardize, power,
                        similarity, transform, need_pairs) {
  if (!length(vars) || anyDuplicated(vars) || !all(c(vars, id_col) %in% names(data))) stop("请选择互不重复的有效指标。")
  if (length(id_col) && id_col %in% vars) stop("ID 列不能同时选作聚类指标，请先移除。")
  df <- as.data.frame(data, check.names = FALSE)[, vars, drop = FALSE]
  rows <- which(stats::complete.cases(df))
  if (length(rows) < 2L) stop("完整观测不足 2 行，请检查数据中的缺失值。")
  if (target == "corr" && length(rows) != nrow(data)) stop("输入的相关阵存在缺失值，请先补全后再分析。")
  df <- df[rows, , drop = FALSE]
  id <- if (length(id_col)) as.character(data[[id_col]][rows])
  if (target == "Q") {
    labels <- if (is.null(id)) rownames(df) else id
    blank <- is.na(labels) | !nzchar(labels)
    labels[blank] <- paste0("行", rows[blank])
    labels <- make.unique(labels)
    rownames(df) <- labels
    z <- .cl_q_data(df, distance, standardize, power, need_pairs)
    z$metric <- .cl_distance[[distance]]
    z$euclidean <- distance %in% c("euclidean", "mahalanobis")
  } else {
    labels <- vars
    z <- .cl_r_data(df, target, similarity, transform, id)
    coeff <- if (target == "corr") "给定相关系数" else .cl_similarity[[similarity]]
    z$metric <- paste0("以", if (grepl("^[A-Z]", coeff)) " ", coeff, "作为相似系数 c，指标间距离取 ", .cl_transforms[[transform]])
    z$euclidean <- FALSE
  }
  if (!is.null(z$d)) {
    if (!all(is.finite(z$d))) stop("计算出的距离包含非有限值，请核查指标范围与编码。")
    attr(z$d, "Labels") <- labels
  }
  # 表格沿用原标签。解读单独保留完整称呼，与分类结果逐行对应。
  row_subject <- exam_subject(data)
  subject <- if (target == "Q") row_subject else "指标"
  references <- if (target == "Q") exam_ref(data, id_col, rows) else labels
  c(z, list(raw = df, rows = rows, labels = labels, target = target, dropped = nrow(data) - length(rows),
            row_subject = row_subject, unit = subject, references = references))
}

## 复算题只取指定两行。dist 按下三角逐列压缩存储，大样本无需还原完整方阵。
.cl_pair <- function(z, pair_rows, distance, power) {
  ix <- if (length(pair_rows)) .cl_row_numbers(pair_rows, z$rows, "复算距离时，") else 1:2
  if (length(ix) != 2L) stop("复算两对象间距离时，请指定两个不同的行号。")
  left <- min(ix)
  right <- max(ix)
  pos <- length(z$rows) * (left - 1) - left * (left - 1) / 2 + right - left
  d <- if (is.null(z$d)) as.numeric(stats::dist(z$x[ix, , drop = FALSE])) else as.numeric(z$d[pos])
  summary <- data.frame(样品一 = z$labels[ix[1]], 样品二 = z$labels[ix[2]], 度量 = z$metric, 距离 = d)
  if (z$euclidean) summary$距离平方 <- d^2
  if (is.null(z$x)) {
    value <- function(x) as.character(x[ix])
    pair <- vapply(z$raw, value, character(2))
    if (distance == "binary") pair <- .cl_binary(z$raw)[ix, , drop = FALSE]
    detail <- data.frame(指标 = names(z$raw), 样品一 = pair[1, ], 样品二 = pair[2, ], row.names = NULL)
    if (distance != "gower") {
      detail$相同 <- pair[1, ] == pair[2, ]
      detail$计入分母 <- if (distance == "binary") pair[1, ] != 0 | pair[2, ] != 0 else TRUE
      summary$配合数 <- sum(detail$相同 & detail$计入分母)
      summary$计入分母 <- sum(detail$计入分母)
      summary$相似比例 <- 1 - d
    }
  } else {
    a <- z$x[ix[1], ]
    b <- z$x[ix[2], ]
    detail <- data.frame(指标或坐标 = colnames(z$x), 样品一 = a, 样品二 = b,
                         绝对差 = abs(a - b), 差平方 = (a - b)^2, row.names = NULL)
    if (distance == "minkowski") detail$绝对差的幂 <- abs(a - b)^power
    if (distance %in% c("canberra", "canberra_mean")) detail$相对差 <- abs(a - b) / (a + b)
  }
  list(指定样品距离 = summary, 逐项复算 = detail)
}

## 算法及方法对照 -----------------------------------------------------------
.cl_tree <- function(d, method, beta) {
  if (method == "flexible") {
    if (!is.finite(beta) || beta >= 1) stop("可变类平均法的参数 β 必须小于 1。")
    return(stats::as.hclust(cluster::agnes(d, method = "gaverage", par.method = beta)))
  }
  if (method %in% c("centroid_geom", "median", "average_rms")) {
    base <- switch(method, centroid_geom = "centroid", median = "median", average_rms = "average")
    fit <- stats::hclust(d^2, method = base)
    fit$height <- sqrt(pmax(0, fit$height))
    return(fit)
  }
  stats::hclust(d, method = method)
}

## 复原逐步合并。每次只更新新类中心，避免对每个 k 重复遍历所有观测。
.cl_merges <- function(tree, z) {
  n <- length(z$labels)
  size <- c(rep(1, n), numeric(n - 1L))
  keys <- c(z$labels, paste0("第", seq_len(n - 1L), "步所得类"))
  index <- ifelse(tree$merge < 0L, -tree$merge, n + tree$merge)
  left <- index[, 1]
  right <- index[, 2]
  if (z$euclidean) {
    centers <- rbind(z$x, matrix(0, n - 1L, ncol(z$x)))
    delta <- numeric(n - 1L)
  }
  for (i in seq_len(n - 1L)) {
    a <- left[i]
    b <- right[i]
    size[n + i] <- size[a] + size[b]
    if (!z$euclidean) next
    delta[i] <- size[a] * size[b] / size[n + i] * sum((centers[a, ] - centers[b, ])^2)
    centers[n + i, ] <- (size[a] * centers[a, ] + size[b] * centers[b, ]) / size[n + i]
  }
  tbl <- data.frame(步骤 = seq_len(n - 1L), 左类 = keys[left], 右类 = keys[right],
                    左类数目 = size[left], 右类数目 = size[right], 高度 = tree$height,
                    高度增量 = c(NA_real_, diff(tree$height)), 剩余类数 = (n - 1L):1L)
  if (z$euclidean) tbl$类内平方和增量 <- delta
  tbl
}

.cl_ss <- function(merges) {
  if (is.null(merges$类内平方和增量)) return(NULL)
  n <- nrow(merges) + 1L
  k <- n:1L
  within <- c(0, cumsum(merges$类内平方和增量))
  total <- within[n]
  between <- total - within
  ms <- ifelse(k < n, within / (n - k), NA_real_)
  pseudo_f <- ifelse(k > 1 & ms > 0, between / (k - 1) / ms, NA_real_)
  ## 按课堂 R 脚本，以本步增量除以当前全体类内均方。
  pseudo_t2 <- ifelse(ms > 0, c(NA_real_, diff(within)) / ms, NA_real_)
  data.frame(类数 = k, SSW = within, SSB = between, R2 = if (total > 0) between / total else NA_real_,
             pseudoF = pseudo_f, pseudoT2 = pseudo_t2)
}

.cl_centers <- function(x, group) {
  sizes <- tabulate(group)
  sweep(rowsum(x, group, reorder = TRUE), 1, sizes, "/")
}

.cl_manual_centers <- function(value, k, x) {
  if (is.character(value) && length(value) == 1L) {
    lines <- strsplit(trimws(value), "[\r\n;；]+")[[1L]]
    fields <- strsplit(trimws(lines), "[,，[:space:]]+")
    if (any(lengths(fields) != ncol(x))) stop("初始中心的每一行都应包含 ", ncol(x), " 个数值，与所选指标数一致。")
    value <- matrix(suppressWarnings(as.numeric(unlist(fields))), ncol = ncol(x), byrow = TRUE)
  }
  if (!is.matrix(value) || !is.numeric(value) || nrow(value) != k || ncol(value) != ncol(x) ||
      !all(is.finite(value))) stop("请按每行一个中心的方式，输入 ", k, " 行原始尺度的有限数值。")
  colnames(value) <- colnames(x)
  if (!is.null(attr(x, "scaled:center"))) {
    value <- scale(value, center = attr(x, "scaled:center"), scale = attr(x, "scaled:scale"))
  }
  value
}

.cl_start <- function(z, k, init, seed_rows, init_col, data, radius, initial_centers) {
  x <- z$x
  if (init == "random") return(k)
  if (init == "manual") return(.cl_manual_centers(initial_centers, k, x))
  if (init == "rows") {
    ix <- .cl_row_numbers(seed_rows, z$rows, "指定凝聚点时，")
    if (length(ix) != k) stop("指定初始凝聚点的行号个数必须等于类别数 K。")
    return(x[ix, , drop = FALSE])
  }
  if (init == "group") {
    if (!length(init_col) || !init_col %in% names(data)) stop("请选择用来提供预分组的列。")
    if (init_col %in% colnames(x)) stop("预分组列不能同时选作聚类指标，请先从指标中移除。")
    g <- factor(data[[init_col]][z$rows])
    if (anyNA(g) || nlevels(g) != k) stop("纳入分析的每一行都必须有预分组标签，且组数恰好等于 K。")
    return(.cl_centers(x, as.integer(g)))
  }
  if (init == "quantile") {
    probs <- (seq_len(k) - 0.5) / k
    return(apply(x, 2, stats::quantile, probs = probs, names = FALSE))
  }
  d <- if (is.null(z$d)) stats::dist(x) else z$d
  if (init == "ward") return(.cl_centers(x, stats::cutree(stats::hclust(d, "ward.D2"), k)))
  if (!is.finite(radius) || radius <= 0) stop("密度法的邻域半径必须为正数。")
  near <- as.matrix(d) <= radius
  density <- rowSums(near)
  chosen <- integer()
  for (i in seq_len(k)) {
    if (max(density) == 0) stop("在当前邻域半径下无法选出 ", k, " 个初始凝聚点，请缩小半径或减小类别数 K。")
    pick <- which.max(density)
    chosen <- c(chosen, pick)
    density[near[pick, ]] <- 0
  }
  x[chosen, , drop = FALSE]
}

.cl_fit_km <- function(x, centers, seed, nstart, iter_max, algorithm) {
  ## 不改变同一工作台中其他分析的伪随机数状态。
  old_seed <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  on.exit({
    if (!is.null(old_seed)) assign(".Random.seed", old_seed, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
  })
  set.seed(seed)
  if (is.matrix(centers) && anyDuplicated(centers)) stop("所设初始中心存在重复，请更换初值或减小类别数 K。")
  fit <- stats::kmeans(x, centers = centers, iter.max = iter_max,
                        nstart = if (is.matrix(centers)) 1L else nstart, algorithm = algorithm)
  if (any(fit$size == 0)) stop("迭代过程中出现空类，请更换初始中心或减少类别数 K。")
  if (fit$iter > iter_max || isTRUE(fit$ifault != 0)) stop("K 均值法未能正常收敛，请适当提高最大迭代次数或更换初始中心。")
  fit
}

.cl_squared <- function(x, centers) {
  distances <- matrix(0, nrow(x), nrow(centers))
  for (j in seq_len(nrow(centers))) {
    distances[, j] <- rowSums(sweep(x, 2, centers[j, ], "-")^2)
  }
  colnames(distances) <- paste0("到中心", seq_len(nrow(centers)), "的平方距离")
  distances
}

## 指定初值、按批更新时可逐轮核对课件第 24 页的手算过程。
.cl_lloyd_steps <- function(x, centers, iter_max) {
  steps <- list()
  for (i in seq_len(iter_max)) {
    sq <- .cl_squared(x, centers)
    groups <- max.col(-sq, ties.method = "first")
    steps[[i]] <- data.frame(轮次 = i, 对象 = rownames(x), sq, 归类 = groups, check.names = FALSE)
    if (length(unique(groups)) < nrow(centers)) break
    updated <- .cl_centers(x, groups)
    if (isTRUE(all.equal(updated, centers, check.attributes = FALSE))) break
    centers <- updated
  }
  do.call(rbind, steps)
}

.cl_silhouette <- function(group, d) {
  if (is.null(d) || length(unique(group)) %in% c(1L, length(group))) return(rep(NA_real_, length(group)))
  cluster::silhouette(as.integer(group), d)[, "sil_width"]
}

## 按两两之间的同类/异类关系比较划分，避免不同方法的标签编号干扰。
.cl_ari <- function(a, b) {
  both <- table(a, b)
  common <- sum(choose(both, 2))
  count_a <- sum(choose(rowSums(both), 2))
  count_b <- sum(choose(colSums(both), 2))
  expected <- count_a * count_b / choose(length(a), 2)
  maximum <- (count_a + count_b) / 2
  if (maximum == expected) return(1)
  (common - expected) / (maximum - expected)
}

.cl_comparison <- function(groups, z, main) {
  rows <- list()
  for (method in names(groups)) {
    g <- groups[[method]]
    size <- tabulate(g)
    sil <- .cl_silhouette(g, z$d)
    rows[[method]] <- data.frame(
      方法 = method, 各类例数 = paste(size, collapse = " / "),
      单独成类 = .cl_text(z$labels[size[g] == 1L], 15),
      平均轮廓系数 = mean(sil), 负轮廓数 = sum(sil < 0), 与主结果的调整兰德指数 = .cl_ari(main, g)
    )
    if (z$euclidean) {
      means <- .cl_centers(z$x, g)
      rows[[method]]$类内平方和 <- sum((z$x - means[g, , drop = FALSE])^2)
    }
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

.cl_k_grid <- function(z, km, max_k, seed, nstart, iter_max, algorithm) {
  ## 指定初值只适用于本次 K。其他 K 以同一随机种子多起点拟合以供比较。
  limit <- min(max_k, nrow(z$x) - 1L, nrow(unique(z$x)))
  grid <- sort(unique(c(seq_len(limit), length(km$size))))
  out <- data.frame(类数 = grid, 类内平方和 = NA_real_, 类间占比 = NA_real_,
                    最小类例数 = NA_integer_, 平均轮廓系数 = NA_real_, 初值 = "随机")
  for (j in seq_along(grid)) {
    k <- grid[j]
    if (k == length(km$size)) {
      fit <- km
      out$初值[j] <- "当前设置"
    } else {
      fit <- tryCatch(.cl_fit_km(z$x, k, seed, nstart, iter_max, algorithm), error = function(e) NULL)
    }
    if (is.null(fit)) {
      out$初值[j] <- "拟合失败"
      next
    }
    out$类内平方和[j] <- fit$tot.withinss
    out$类间占比[j] <- fit$betweenss / fit$totss
    out$最小类例数[j] <- min(fit$size)
    out$平均轮廓系数[j] <- mean(.cl_silhouette(fit$cluster, z$d))
  }
  out$上一步下降量 <- c(NA_real_, -diff(out$类内平方和))
  out
}

.cl_sensitivity <- function(z, km, omit, seed, nstart, iter_max, algorithm) {
  skip <- .cl_row_numbers(omit, z$rows, "敏感性分析中，")
  x <- z$x[-skip, , drop = FALSE]
  k <- length(km$size)
  if (nrow(x) <= k || nrow(unique(x)) < k) stop("排除指定行后剩余的可用记录不足，无法构造初始中心，请减少排除的行数。")
  fit <- .cl_fit_km(x, k, seed, nstart, iter_max, algorithm)
  original <- km$cluster[-skip]
  comp <- data.frame(原行号 = z$rows[-skip], 对象 = rownames(x), 全样本类别 = original, 暂去后类别 = fit$cluster)
  tab <- table(原类别 = original, 新类别 = fit$cluster)
  ari <- .cl_ari(original, fit$cluster)
  note <- sprintf("暂时排除%s后，沿用原分析尺度，以随机多起点重新分为 %d 类。其余成员两次分组的调整兰德指数为 %.3f，%s",
                  .cl_members(z$references[skip]), k, ari,
                  if (ari == 1) "分组结果完全一致。" else "部分成员的归属发生了变化。")
  means <- .cl_centers(.cl_numeric(z$raw)[-skip, , drop = FALSE], fit$cluster)
  list(members = comp, cross = .cl_matrix_table(as.matrix(tab), "原类别"),
       means = .cl_matrix_table(means, "暂去后类别"), note = note)
}

## 成员解释与诊断 -----------------------------------------------------------
.cl_profiles <- function(z, g) {
  raw <- .cl_numeric(z$raw)
  means <- .cl_centers(raw, g)
  sds <- apply(raw, 2, stats::sd)
  contrasts <- sweep(sweep(means, 2, colMeans(raw), "-"), 2, ifelse(sds > 0, sds, 1), "/")
  stats <- data.frame(变量 = colnames(raw), 均值 = colMeans(raw), 标准差 = sds,
                      最小值 = apply(raw, 2, min), 最大值 = apply(raw, 2, max), row.names = NULL)
  centers <- .cl_centers(z$x, g)
  size <- tabulate(g)
  dist <- if (!z$euclidean) as.matrix(z$d)
  by_group <- data.frame(类别 = seq_along(size), 例数 = size, means, check.names = FALSE)
  names(by_group) <- make.unique(names(by_group))
  report <- short <- character(length(size))
  representatives <- character(length(size))
  for (i in seq_along(size)) {
    ix <- which(g == i)
    varying <- which(sds > 0)
    strongest <- utils::head(varying[order(abs(contrasts[i, varying]), decreasing = TRUE)], 3L)
    if (!length(strongest)) {
      representatives[i] <- z$labels[ix[1]]
      report[i] <- sprintf("第 %d 类有 %s，各项指标均无差异。", i, exam_count(size[i], z$unit))
      next
    }
    single <- size[i] == 1L
    variables <- sub("([A-Za-z0-9])$", "\\1 ", colnames(raw))
    terms <- sprintf("%s%s为 %.2f（%+.2f 个标准差）", variables[strongest], if (single) "" else "均值",
                     means[i, strongest], contrasts[i, strongest])
    refs <- if (size[i] <= 10L) exam_ref_list(z$references[ix]) else ""
    members <- if (nzchar(refs) && nchar(refs) <= 40L && !grepl("（", refs)) paste0("（", refs, "）") else ""
    detail <- if (single) paste0("仅有", refs) else paste0("有 ", exam_count(size[i], z$unit), members)
    report[i] <- sprintf("第 %d 类%s，%s。", i, detail, paste(terms, collapse = "，"))
    tag <- if (single) paste0("仅有", refs, "，") else if (length(g) <= 8L && nchar(members) <= 20L) members else ""
    lead <- utils::head(strongest, if (length(size) <= 2L) 2L else 1L)
    lead <- lead[abs(contrasts[i, lead]) >= 1e-7]
    direction <- if (!length(lead)) "各项指标的均值都接近全样本均值" else {
      paste0(variables[lead], if (!single) "均值", ifelse(contrasts[i, lead] > 0, "偏高", "偏低"),
             sprintf("（%.4g）", means[i, lead]), collapse = "、")
    }
    short[i] <- paste0("第 ", i, " 类", tag, if (!single) "的",
                       if (!single && grepl("^[A-Za-z0-9]", direction)) " ", direction)
    if (z$euclidean) {
      d2 <- rowSums(sweep(z$x[ix, , drop = FALSE], 2, centers[i, ], "-")^2)
      representatives[i] <- z$labels[ix[which.min(d2)]]
    } else {
      representatives[i] <- z$labels[ix[which.min(rowSums(dist[ix, ix, drop = FALSE]))]]
    }
  }
  delta <- NULL
  if (z$euclidean && any(size == 1L) && any(size > 1L)) {
    ## 固定其余成员，将单独成类的成员并入各候选类后重新计算该类中心。
    groups <- which(size > 1L)
    pieces <- list()
    for (i in which(size == 1L)) {
      increment <- .cl_squared(centers[i, , drop = FALSE], centers[groups, , drop = FALSE])
      increment <- as.numeric(increment) * size[groups] / (size[groups] + 1)
      pieces[[as.character(i)]] <- data.frame(单例 = z$labels[g == i], 拟并入类 = groups, 类内平方和增量 = increment)
    }
    delta <- do.call(rbind, pieces)
    rownames(delta) <- NULL
  }
  by_group <- data.frame(by_group, 代表样品 = representatives, check.names = FALSE)
  names(by_group) <- make.unique(names(by_group))
  if (length(report) > 10) report <- c(report[1:10], "其余类别的特征请查看「各类原始均值」表。")
  if (!is.null(delta)) {
    best <- delta[which.min(delta$类内平方和增量), ]
    ref <- z$references[match(best$单例, z$labels)]
    report <- c(report, sprintf("若将单独成类的对象并入其他非单例类，把%s并入第 %d 类时类内平方和增加最少，增量为 %.3f。",
                                ref, best$拟并入类, best$类内平方和增量))
  }
  list(tables = list(各类原始均值 = by_group, 各类分析尺度中心 = .cl_matrix_table(centers, "类别"),
                     各指标概况 = stats, 单例并入代价 = delta),
       contrasts = contrasts[, sds > 0, drop = FALSE],
       short = short,
       report = paste("各类的主要特征如下，括号内为该类均值偏离全样本均值的幅度（以全样本标准差为单位）。", paste(report, collapse = "\n"), sep = "\n"))
}

.cl_representatives <- function(z, g) {
  dist <- as.matrix(z$d)
  groups <- split(seq_along(g), g)
  report <- short <- character(length(groups))
  pieces <- list()
  for (i in seq_along(groups)) {
    ix <- groups[[i]]
    avg <- if (length(ix) == 1L) NA_real_ else rowSums(dist[ix, ix, drop = FALSE]) / (length(ix) - 1)
    repr <- if (length(ix) == 1L) 1L else which.min(avg)
    pieces[[i]] <- data.frame(类别 = i, 对象 = z$labels[ix], 类内平均距离 = avg, 代表候选 = seq_along(ix) == repr)
    members <- z$references[ix]
    if (length(ix) == 1L) {
      short[i] <- sprintf("第 %d 类仅有%s", i, members)
      report[i] <- paste0(short[i], "。")
      next
    }
    short[i] <- if (length(g) <= 8L || (z$target != "Q" && length(g) <= 18L)) {
      paste0("第 ", i, " 类包括", .space_before_label(exam_ref_list(members)))
    } else paste0("第 ", i, " 类以", members[repr], "为代表")
    report[i] <- sprintf("第 %d 类包括%s，其中%s的类内平均距离最小，为 %.3f。", i, .cl_members(members), members[repr], avg[repr])
  }
  tbl <- do.call(rbind, pieces)
  rownames(tbl) <- NULL
  if (z$target == "Q") {
    desc <- list()
    for (j in seq_along(z$raw)) {
      by_class <- split(z$raw[[j]], g)
      common <- function(x) {
        if (is.numeric(x) && z$metric == .cl_distance[["gower"]]) return(sprintf("均值 %.3f", mean(x)))
        freq <- sort(table(x), decreasing = TRUE)
        paste0(names(freq)[1], "（", max(freq), "/", length(x), "）")
      }
      desc[[j]] <- data.frame(指标 = names(z$raw)[j], 类别 = seq_along(groups),
                              均值或众数及频数 = vapply(by_class, common, character(1)))
    }
    profile <- do.call(rbind, desc)
    rownames(profile) <- NULL
  } else {
    profile <- NULL
    report <- c(report, "每类通常选取类内平均距离最小的指标作为代表。若出现并列，表中默认标出排序靠前的第一项。")
  }
  list(tables = list(代表候选 = tbl, 各类常见取值 = profile), short = short, report = paste(report, collapse = "\n"))
}

.cl_tree_note <- function(tree, merges, linkage, beta, k, references) {
  method <- switch(linkage,
    single = "以两类成员之间的最小距离作为类间距离。",
    complete = "以两类成员之间的最大距离作为类间距离，所得各类通常较为紧凑。",
    average = "从两类中各取一个成员，以所有配对距离的算术平均值作为类间距离。",
    average_rms = "先对两类的成对距离平方求平均再开方，对应课件第 16 页的平方距离定义。",
    centroid = "按课堂 R 脚本直接将欧氏距离输入重心法递推，所得合并高度通常不等于两类几何重心的欧氏距离。",
    centroid_geom = "以平方距离递推更新重心，再开方还原为两类几何重心之间的欧氏距离。",
    median = "合并时对两类中心取等权平均，不考虑两类样本量大小的差异。",
    flexible = sprintf("可变类平均法取参数 β = %.3f，当 β = 0 时退化为普通类平均法。", beta),
    ward.D2 = "每次优先合并使类内平方和增加最少的两类。在 Ward.D2 中直接输入欧氏距离，每一步的类内平方和增量等于合并高度的平方除以 2。")
  first_pair <- references[-tree$merge[1, ]]
  first <- sprintf("最先合并的是%s和%s，合并高度为 %.4f。", first_pair[1], first_pair[2], merges$高度[1])
  h <- tree$height
  gap <- NULL
  if (any(diff(h) < 0)) {
    jump <- "合并高度出现逆序，本次按合并步数截取类别。"
  } else if (length(h) < 2L || all(diff(h) == 0)) {
    jump <- "相邻合并高度未出现明显跳跃。"
  } else {
    i <- which.max(diff(h))
    suggested <- length(h) + 1L - i
    gap <- sprintf("合并高度从 %.3f 升至 %.3f，最大跳跃前有 %d 类。", h[i], h[i + 1L], suggested)
    jump <- sprintf("合并高度从 %.3f 升至 %.3f 时增幅最大，跳跃前有 %d 类，%s",
                    h[i], h[i + 1L], suggested,
                    if (k == suggested) "与本次选定的类数一致。" else "与本次选定的类数不同。")
    if (sum(diff(h) == max(diff(h))) > 1L) jump <- paste0(jump, "最大增幅存在并列，此处列出首次出现的位置。")
    if (k < length(h) + 1L && h[length(h) - k + 1L] == h[length(h) - k + 2L]) {
      jump <- paste0(jump, "截断处相邻合并高度相等，改变数据排列顺序可能影响归类。")
    }
  }
  list(note = paste0("系统聚类采用", .cl_linkage[[linkage]], "，截取 ", k, " 类。", method, first, jump),
       gap = if (is.null(gap)) jump else gap)
}

.cl_km_note <- function(km, grid, init, algorithm, seed, nstart, iter_max, seed_refs, init_col, radius) {
  start <- switch(init,
    random = sprintf("设随机种子 %d，尝试 %d 组随机初值，保留类内平方和最小的结果", seed, nstart),
    manual = "将题给中心换算到分析尺度后作为初值",
    rows = paste0("以", .cl_members(seed_refs), "对应的点为初始中心"),
    group = paste0("取预分组列“", init_col, "”的各组均值为初始凝聚点"),
    density = paste0("在半径为 ", radius, " 的邻域内优先选择近邻较多的点作为初始中心，各中心间的距离大于该半径"),
    quantile = "各变量按等概率区间的中间分位数初始化",
    ward = "采用 Ward 分组的均值初始化")
  k <- length(km$size)
  note <- sprintf("K 均值法设定 K = %d，%s。采用 %s 算法，最大迭代 %d 轮，实际迭代 %d 轮收敛。总平方和为 %.3f，类内平方和为 %.3f，类间平方和为 %.3f，占总平方和的 %.2f%%。",
                  k, start, algorithm, iter_max, km$iter, km$totss, km$tot.withinss, km$betweenss, 100 * km$betweenss / km$totss)
  before <- grid$上一步下降量[grid$类数 == k]
  after <- grid$上一步下降量[grid$类数 == k + 1L]
  if (length(after) && all(is.finite(c(before, after)))) {
    change <- if (any(c(before, after) < 0)) "类内平方和未随类数增加单调下降，说明部分初值收敛到了局部最优解。" else if (before > after) {
      "继续增加一类后，类内平方和的降幅减小。"
    } else "继续增加一类时，类内平方和的降幅并未收窄。"
    note <- paste0(note, sprintf("类别数从 %d 增至 %d，再增至 %d，类内平方和分别减少 %.3f 和 %.3f。%s",
                                 k - 1L, k, k + 1L, before, after, change))
  }
  note
}

.cl_diagnose <- function(z, groups, main, comp, sil) {
  sizes <- tabulate(main)
  note <- paste0(.cl_sizes(sizes, z$unit), "。")
  if (length(groups) > 1L) {
    ari <- comp$与主结果的调整兰德指数
    same <- comp$方法[ari > 1 - 1e-9]
    if (length(same) == length(groups)) {
      note <- paste0(note, sprintf("参与比较的 %d 种方法分组完全一致。", length(groups)))
    } else if (length(same) == 1L) {
      note <- paste0(note, "其余方法的分组结果均与主方法不同。")
    } else {
      note <- paste0(note, sprintf("参与比较的 %d 种方法中，另有 %d 种与主方法分组一致。", length(groups), length(same) - 1L))
    }
    if (min(ari) < 1 - 1e-9) {
      note <- paste0(note, sprintf("其中%s与主方法差异最大，调整兰德指数为 %.3f（越接近 1 表示两种分组越一致）。", comp$方法[which.min(ari)], min(ari)))
    }
  }
  if (any(sizes == 1L) && any(sizes > 1L)) {
    isolated <- z$references[sizes[main] == 1L]
    note <- paste0(note, .cl_members(isolated), if (length(isolated) > 1L) "各自成类。" else "单独成类。")
  }
  if (all(is.finite(sil))) {
    note <- paste0(note, sprintf("平均轮廓系数为 %.3f（越接近 1 表示归类越清晰）。", mean(sil)))
    if (any(sil < 0)) {
      negative <- z$references[sil < 0]
      who <- if (length(negative) <= 3L) .cl_members(negative) else {
        paste0(.cl_members(negative, 3L), " ", exam_count(length(negative), z$unit))
      }
      note <- paste0(note, who, "的轮廓系数为负，说明其到最近邻类的平均距离小于到本类其他成员的平均距离。")
    }
    if (any(sizes == 1L)) note <- paste0(note, "单独成类的对象轮廓系数按 0 计算。")
  } else if (is.null(z$d)) {
    note <- paste0(note, "大样本下 K 均值未生成完整两两距离矩阵，因此略去轮廓系数。")
  } else {
    note <- paste0(note, "每类仅含一个成员，无法计算轮廓系数。")
  }
  note
}

## 最短法可能在很小的合并高度下连接远端对象。由合并表直接找最大类的最后一次成类高度。
.cl_chain_note <- function(hierarchy, diameter, z) {
  tree <- hierarchy$trees[["single"]]
  if (is.null(tree) || is.null(diameter)) return(NULL)
  row <- diameter[diameter$方法 == .cl_linkage[["single"]], ]
  if (row$例数 < 3L) return(NULL)
  g <- hierarchy$groups[[.cl_linkage[["single"]]]]
  n <- length(g)
  before_cut <- seq_len(n - hierarchy$k)
  merged_group <- integer(length(before_cut))
  for (step in before_cut) {
    node <- tree$merge[step, 1]
    merged_group[step] <- if (node < 0) g[-node] else merged_group[node]
  }
  height <- max(tree$height[before_cut[merged_group == row$最大类编号]])
  if (row$直径 <= height + 1e-8) return(NULL)
  endpoints <- z$references[match(c(row$端点一, row$端点二), z$labels)]
  sprintf("在最短距离法下，最大的一类包含 %s，在合并高度 %.3f 时即已形成，但其中%s与%s相距最远，距离达到 %.3f。两者借助中间近邻逐步串连入同一类，体现了最短距离法的链化现象。",
          exam_count(row$例数, z$unit), height, endpoints[1], endpoints[2], row$直径)
}

## 作图 -------------------------------------------------------------------
.cl_tree_plot <- function(tree, method, k) {
  n <- length(tree$order)
  graphics::par(mar = c(1.5, 4, 3, 1))
  graphics::plot(tree, hang = -1, main = paste0("聚类谱系图 · ", .cl_linkage[[method]]), xlab = "", ylab = "合并高度",
                 sub = "", labels = if (n > 65L) FALSE else tree$labels, cex = min(1, 29 / n))
  if (k < n && all(diff(tree$height) >= 0)) {
    cut <- tree$height[c(n - k, n - k + 1L)]
    if (diff(cut) > 0) graphics::abline(h = mean(cut), lty = 2, col = .toolkit_palette$red)
  }
}

.cl_scatter <- function(x, groups) {
  if (ncol(x) == 2L) {
    scores <- x
    title <- "聚类结果（分析尺度）"
  } else {
    pc <- stats::prcomp(x, rank. = 2L)
    scores <- pc$x[, 1:2, drop = FALSE]
    title <- sprintf("前两个主成分上的聚类分布（累计贡献率 %.1f%%）", 100 * sum(pc$sdev[1:2]^2) / sum(pc$sdev^2))
  }
  palette <- rep(.cl_colors, length.out = max(groups))
  symbols <- rep(c(16, 17, 15, 18, 8, 4), each = length(.cl_colors), length.out = max(groups))
  graphics::par(mar = c(5, 5, 3, 1))
  graphics::plot(scores, xlab = colnames(scores)[1], ylab = colnames(scores)[2], main = title,
                 pch = symbols[groups], col = palette[groups], bty = "l", cex = 1.15)
  if (nrow(x) <= 12L) graphics::text(scores, labels = rownames(scores), pos = 3, cex = .8, xpd = NA)
  if (max(groups) <= 12L) {
    graphics::legend("topright", legend = paste0("第 ", seq_along(palette), " 类"),
                     col = palette, pch = symbols, bty = "n", ncol = ceiling(max(groups) / 4), cex = .82)
  }
}

.cl_heatmap <- function(s, ord) {
  s <- s[ord, ord, drop = FALSE]
  n <- nrow(s)
  graphics::par(mar = c(7, 7, 3, 1))
  pal <- grDevices::colorRampPalette(c("#B34E11", "#FFFFFF", "#17547E"))(101L)
  graphics::image(seq_len(n), seq_len(n), s[, n:1L, drop = FALSE], col = pal, zlim = c(-1, 1),
                  axes = FALSE, xlab = "", ylab = "", main = "指标间相似系数（橙 −1，白 0，蓝 +1）")
  if (n <= 50) {
    graphics::axis(1, at = seq_len(n), labels = colnames(s), las = 2, tick = FALSE, cex.axis = min(.9, 26 / n))
    graphics::axis(2, at = seq_len(n), labels = rev(colnames(s)), las = 1, tick = FALSE, cex.axis = min(.9, 26 / n))
  }
}

## 同一类内按轮廓系数从高到低排列，单例在零点标出，避免空白被误解为缺失。
.cl_silhouette_plot <- function(group, sil, labels) {
  pal <- .toolkit_palette
  sizes <- tabulate(group)
  n <- length(group)
  k <- length(sizes)
  order_id <- order(group, -sil)
  value <- sil[order_id]
  membership <- group[order_id]
  show_names <- n <= 20L && max(nchar(labels, type = "width")) <= min(22, 3 * graphics::par("din")[1])
  name_width <- if (show_names) max(graphics::strwidth(labels, units = "inches", cex = .88)) + .15 else 0
  graphics::par(mai = c(.45, .96 + name_width, .56, .27))

  # 保持每条等高，小类上下留白，给类别和数量留出空间。
  gap <- max(.5, n / 50)
  height <- pmax(sizes, n / 13) + gap
  centers <- sum(height) - cumsum(height) + height / 2
  within_group <- seq_len(n) - rep(cumsum(sizes) - sizes, sizes)
  y <- centers[membership] + (sizes[membership] + 1) / 2 - within_group
  left <- min(-.2, floor(5 * min(value)) / 5)
  ticks <- seq(left, 1, by = .2)
  graphics::plot.new()
  graphics::plot.window(c(left, 1), c(0, sum(height)), xaxs = "i", yaxs = "i")
  graphics::axis(1, at = ticks, labels = sprintf("%.1f", ticks), tick = FALSE, line = -.55, col.axis = pal$grey)
  graphics::abline(v = ticks, col = grDevices::adjustcolor(pal$grey, .15))
  bar_color <- ifelse(value < 0, pal$red, c(pal$blue, pal$teal)[1L + (membership - 1L) %% 2L])
  # 密集横条不留亚像素间隙，避免位图出现条纹。
  half <- if (sum(height) > 80) .5 else .44
  graphics::rect(0, y - half, value, y + half, col = bar_color, border = NA)
  graphics::abline(v = 0, col = pal$grey, lwd = 1.4)
  graphics::abline(v = mean(value), col = pal$amber, lty = 2, lwd = 2)
  at_zero <- value == 0
  graphics::points(value[at_zero], y[at_zero], pch = 16, col = pal$grey, cex = .8)
  heading <- sprintf("平均轮廓系数 %.3f（虚线）    负值 %d / %d", mean(value), sum(value < 0), n)
  graphics::mtext(heading, side = 3, line = .7, font = 2, at = graphics::grconvertX(.5, "ndc"), xpd = NA)

  group_labels <- sprintf("第 %d 类\nn = %d", seq_len(k), sizes)
  group_labels[sizes == 1L] <- sprintf("第 %d 类\n单例", which(sizes == 1L))
  label_rows <- seq(1L, k, by = ceiling(k / 18))
  label_gap <- min(-diff(centers[label_rows])) * graphics::par("pin")[2] / sum(height)
  if (label_gap < .38) group_labels <- sprintf("第 %d 类", seq_len(k))
  graphics::text(graphics::grconvertX(.46, from = "inches"), centers[label_rows],
                 group_labels[label_rows], xpd = NA, cex = .88, col = pal$grey)
  if (show_names) {
    graphics::text(left, y, labels[order_id], pos = 2, xpd = NA, cex = .88)
  }
}

.cl_silhouette_hint <- function(sil, group, references) {
  example <- if (any(sil < 0)) {
    i <- which.min(sil)
    sprintf("红色横条表示该对象到另一类的平均距离更短，本次最低值为 %.3f（%s）。", sil[i], references[i])
  } else "系数接近 0 时，到本类和最近的另一类的平均距离相近。"
  single <- if (any(tabulate(group) == 1L)) "，单独成类时按约定记为 0"
  paste0("轮廓系数越接近 1，归类越明确", single, "。", example)
}

## Gower 距离中的数字编码名义变量已转成因子，仅对有变异的数值列计算均值差。
.cl_gower_contrasts <- function(raw, group) {
  include <- vapply(raw, function(x) is.numeric(x) && stats::sd(x) > 0, logical(1))
  if (!any(include)) return(NULL)
  .cl_centers(scale(raw[, include, drop = FALSE]), group)
}

.cl_profile_heatmap <- function(contrasts, sizes) {
  pal <- .toolkit_palette
  cols <- nrow(contrasts)
  rows <- ncol(contrasts)
  labels <- colnames(contrasts)
  # 长变量名保留首尾，便于区分同一指标在不同时间点的后缀。
  budget <- if (cols <= 4L) 5 else 3.6
  limit <- max(12L, min(32L, floor(budget * graphics::par("din")[1])))
  long <- labels[nchar(labels, type = "width") > limit]
  if (length(long)) {
    suffix <- substring(long, nchar(long) - 3L)
    prefix <- strtrim(long, limit - nchar(suffix, type = "width") - 2L)
    labels[labels %in% long] <- paste0(prefix, "…", suffix)
  }
  margin <- max(graphics::strwidth(labels, units = "inches", cex = .92)) + .18
  graphics::par(mai = c(.68, margin, .65, .15))
  graphics::plot.new()
  graphics::plot.window(c(.5, cols + .5), c(.5, rows + .5), xaxs = "i", yaxs = "i")
  graphics::text(.5, rows:1L, labels, pos = 2, xpd = NA, cex = .92)
  cell_width <- graphics::par("pin")[1] / cols
  header <- if (cell_width > .58) sprintf("第 %s 类\nn = %d", rownames(contrasts), sizes) else rownames(contrasts)
  graphics::text(seq_len(cols), rows + .5, header, pos = 3, xpd = NA, cex = .9)

  # 颜色围绕全样本均值对称，数值保留原始指标的方向和偏离幅度。
  values <- as.vector(contrasts)
  span <- max(1, abs(values))
  palette <- grDevices::colorRampPalette(c(pal$red, "white", pal$blue))(201L)
  fill <- palette[101L + round(100 * values / span)]
  x <- rep(seq_len(cols), rows)
  y <- rep(rows:1L, each = cols)
  graphics::rect(x - .5, y - .5, x + .5, y + .5, col = fill, border = "white", lwd = 2)
  numbers <- ifelse(abs(values) < .005, "0.00", sprintf("%+.2f", values))
  if (cell_width < .45) numbers <- ifelse(abs(values) < .05, "0.0", sprintf("%+.1f", values))
  text_size <- min(.95, .91 * cell_width / max(graphics::strwidth(numbers, units = "inches")))
  ink <- ifelse(abs(values) / span > .65, "white", "#17282D")
  if (text_size >= .65) graphics::text(x, y, numbers, col = ink, cex = text_size)
  graphics::mtext("类均值与全样本均值之差（单位为标准差）", side = 1, line = 1,
                  at = graphics::grconvertX(.5, "ndc"), xpd = NA)
}

.cl_profile_plot <- function(contrasts, sizes, mixed) {
  if (!length(contrasts)) return(NULL)
  hint <- "沿每一行比较各类，蓝色表示高于全样本均值，红色表示低于全样本均值。"
  if (mixed) hint <- paste0(hint, "图中只比较数值指标。")
  # 只在维度较多时筛选显示项，标准化始终使用全部有效观测。
  if (nrow(contrasts) > 10L) {
    keep <- sort(utils::head(order(sizes, decreasing = TRUE), 10L))
    contrasts <- contrasts[keep, , drop = FALSE]
    sizes <- sizes[keep]
    hint <- paste0(hint, "图中列出样本数最多的 10 类。")
  }
  if (ncol(contrasts) > 20L) {
    spread <- apply(contrasts, 2, function(x) diff(range(x)))
    contrasts <- contrasts[, utils::head(order(spread, decreasing = TRUE), 20L), drop = FALSE]
    hint <- paste0(hint, "图中列出标准化后类间均值极差最大的 20 项。")
  }
  peak <- arrayInd(which.max(abs(contrasts)), dim(contrasts))
  delta <- contrasts[peak]
  if (abs(delta) >= .005) {
    label <- .space_before_label(colnames(contrasts)[peak[2]])
    hint <- paste0(hint, sprintf("第 %s 类的%s比全样本均值%s %.2f 个标准差。",
                               rownames(contrasts)[peak[1]], sub("([A-Za-z0-9])$", "\\1 ", label),
                               if (delta > 0) "高" else "低", abs(delta)))
  }
  exam_plot(function() .cl_profile_heatmap(contrasts, sizes),
            width = max(7.4, 3.2 + nrow(contrasts) * .75),
            height = max(3.1, 1.4 + ncol(contrasts) * .43), hint = hint)
}

.cl_plots <- function(z, trees, main, grid, sil, contrasts) {
  plots <- list()
  for (key in names(trees)) {
    draw <- local({
      method <- key
      function() .cl_tree_plot(trees[[method]], method, max(main))
    })
    plots[[paste0("谱系图 · ", .cl_linkage[[key]])]] <- exam_plot(draw,
      hint = "从下往上看各类的合并过程。两次合并之间的高度差很大时，可以考虑在这段间隔内切分。")
  }
  if (!is.null(z$s)) {
    draw <- function() .cl_heatmap(z$s, trees[[1]]$order)
    plots$变量相似系数 <- exam_plot(draw, width = 7.5, height = 7,
      hint = "指标按聚类顺序排列。沿对角线寻找成片的高相似系数，观察哪些指标可以归为一类。")
  }
  if (!is.null(z$x) && ncol(z$x) > 1L && any(apply(z$x, 2, stats::sd) > 0)) {
    plots$主结果分布 <- exam_plot(function() .cl_scatter(z$x, main),
      hint = "颜色代表本次分组。先找各类聚集的位置，再看哪些类在图上有重叠。")
  }
  if (!is.null(grid)) {
    draw <- function() {
      graphics::par(mar = c(4, 5, 3, 1))
      graphics::plot(grid$类数, grid$类内平方和, type = "b", pch = 16, col = .toolkit_palette$blue,
                     xlab = "类别数 K", ylab = "类内平方和", main = "K 均值法的肘部图", bty = "l")
      graphics::abline(v = max(main), lty = 2, col = .toolkit_palette$amber)
    }
    plots$肘部图 <- exam_plot(draw,
      hint = "看类内平方和在哪个位置由快速下降转为平缓。虚线是本次选定的类数。")
  }
  if (all(is.finite(sil)) && max(z$d) > 0) {
    plots$轮廓系数图 <- exam_plot(function() .cl_silhouette_plot(main, sil, z$labels),
                                  height = min(10, max(5, max(main) * .65 + 1)),
                                  hint = .cl_silhouette_hint(sil, main, z$references))
  }
  mixed <- z$target == "Q" && z$metric == .cl_distance[["gower"]]
  if (mixed) contrasts <- .cl_gower_contrasts(z$raw, main)
  plots$各类特征热图 <- .cl_profile_plot(contrasts, tabulate(main), mixed)
  plots
}

.cl_tree_groups <- function(z, linkage, beta, compare, k, cut_height) {
  if (!z$euclidean && !linkage %in% .cl_general) {
    stop("所选类间距离方法要求欧氏几何空间，请改用欧氏距离或马氏距离，或改选类平均法等通用方法。")
  }
  methods <- linkage
  if (compare) {
    standard <- c("single", "complete", "average", if (z$euclidean) "ward.D2")
    methods <- unique(c(linkage, standard))
  }
  trees <- list()
  for (method in methods) trees[[method]] <- .cl_tree(z$d, method, beta)
  tree <- trees[[1L]]
  if (!is.null(cut_height)) {
    if (!is.finite(cut_height) || any(diff(tree$height) < 0)) stop("切树高度无效，或合并高度出现逆序，无法按高度截断，请改用固定类别数 K。")
    k <- length(unique(stats::cutree(tree, h = cut_height)))
  }
  if (k < 2L || k > length(z$labels)) stop("请调整类别数或切树高度，使最终类别数介于 2 与 ", length(z$labels), " 之间。")
  groups <- lapply(trees, stats::cutree, k = k)
  names(groups) <- unname(.cl_linkage[methods])
  merges <- .cl_merges(tree, z)
  text <- .cl_tree_note(tree, merges, linkage, beta, k, z$references)
  note <- text$note
  if (!is.null(cut_height)) note <- paste0("在高度 ", cut_height, " 处截断。", note)
  list(trees = trees, groups = groups, merges = merges, note = note, gap = text$gap, k = k)
}

.cl_diameter <- function(z, groups) {
  if (is.null(z$d) || length(z$labels) > .cl_pair_limit) return(NULL)
  dist <- as.matrix(z$d)
  result <- list()
  for (method in names(groups)) {
    g <- groups[[method]]
    ix <- which(g == which.max(tabulate(g)))
    sub <- dist[ix, ix, drop = FALSE]
    pair <- arrayInd(which.max(sub), dim(sub))
    result[[method]] <- data.frame(方法 = method, 最大类编号 = g[ix[1]], 例数 = length(ix), 直径 = max(sub),
                                   端点一 = z$labels[ix[pair[1]]], 端点二 = z$labels[ix[pair[2]]])
  }
  out <- do.call(rbind, result)
  rownames(out) <- NULL
  diag(dist) <- Inf
  nearest <- max.col(-dist, ties.method = "first")
  local <- data.frame(对象 = z$labels, 最近对象 = z$labels[nearest],
                      最近距离 = dist[cbind(seq_along(nearest), nearest)])
  list(diameter = out, nearest = local)
}

.cl_tables <- function(z, main, sil, hierarchy, km, grid, initial, trace, sensitivity, groups, comp) {
  df <- data.frame(对象 = z$labels, 类别 = main, 轮廓系数 = sil, row.names = NULL)
  if (z$target == "Q") df <- cbind(原行号 = z$rows, df)
  if (!is.null(hierarchy)) df$系统类别 <- hierarchy$groups[[1L]]
  if (!is.null(km)) {
    df$K均值类别 <- km$cluster
    df$距所属中心 <- sqrt(rowSums((z$x - km$centers[main, , drop = FALSE])^2))
  }
  tables <- list(分类结果 = df, 方法对照 = comp, K均值类数比较 = grid)
  if (length(groups) > 1L) {
    tables$各方法类别 <- data.frame(对象 = z$labels, groups, check.names = FALSE, row.names = NULL)
  }
  if (!is.null(hierarchy)) {
    tables$逐步合并 <- hierarchy$merges
    tables$系统聚类平方和分解 <- .cl_ss(hierarchy$merges)
  }
  if (!is.null(km)) {
    tables$K均值各类损失 <- data.frame(类别 = seq_along(km$size), 例数 = km$size, 类内平方和 = km$withinss)
    if (is.matrix(initial)) {
      tab <- data.frame(中心 = seq_len(nrow(initial)), initial, check.names = FALSE)
      names(tab) <- make.unique(names(tab))
      tables$初始中心 <- tab
    }
    tables$按批修改过程 <- trace
    tables$敏感性成员 <- sensitivity$members
    tables$敏感性交叉表 <- sensitivity$cross
    tables$敏感性原始均值 <- sensitivity$means
  }
  geometry <- .cl_diameter(z, groups)
  tables$最大类直径 <- geometry$diameter
  tables$最近邻 <- geometry$nearest
  if (!is.null(z$x)) tables$分析坐标 <- .cl_matrix_table(z$x)
  if (!is.null(z$s)) tables$相似系数 <- .cl_matrix_table(z$s, "指标")
  if (!is.null(z$d) && length(z$labels) <= .cl_matrix_limit) tables$距离矩阵 <- .cl_matrix_table(as.matrix(z$d))
  tables
}

# 题给相关阵的每行是一个指标，不能将矩阵维数当成观测数。
.cl_design <- function(z, args, detail = FALSE) {
  metrics <- exam_count(ncol(z$raw), "指标")
  if (detail) metrics <- paste0(metrics, "（", .cl_members(names(z$raw)), "）")
  count <- exam_count(length(z$rows), z$row_subject)
  if (z$target == "Q") {
    metric <- if (args$distance == "minkowski") paste0(args$power, " 阶明氏距离") else z$metric
    if (grepl("^[A-Z0-9]", metric)) metric <- paste0(" ", metric)
    method <- if (!is.null(attr(z$x, "scaled:scale"))) {
      paste0("将 ", count, "的 ", metrics, "分别标准化")
    } else paste0("根据 ", count, "的 ", metrics)
    design <- paste0(method, "，采用", metric, "进行 Q 型聚类。")
  } else {
    source <- if (z$target == "corr") "根据题给相关矩阵" else paste0("根据 ", count, "的数据")
    design <- paste0(source, "，对 ", metrics, "进行 R 型聚类。", z$metric, "。")
  }
  if (z$dropped) design <- paste0(design, "另有 ", exam_count(z$dropped, z$row_subject), "因指标缺失未纳入分析。")
  if (detail) design <- paste0(design, z$note)
  design
}

# 纸笔短答直接使用主分析的中心、成员和合并记录。类数多时列出规模最大的几类。
.cl_brief <- function(z, args, hierarchy, km, meta, profile, tables, sensitivity, zero_distance) {
  brief <- c(分析方法 = .cl_design(z, args))
  if (zero_distance) {
    return(c(brief, 聚类结果 = "两两距离均为零，无法据此区分类别。"))
  }
  if (length(hierarchy)) {
    rule <- if (args$linkage == "ward.D2") "Ward 法" else .cl_linkage[[args$linkage]]
    where <- if (!is.null(args$cut_height)) paste0("在高度 ", args$cut_height, " 处截断，") else ""
    brief["系统聚类"] <- paste0("采用", if (rule == "Ward 法") " ", rule, "，", where, "分为 ", meta$k, " 类。", hierarchy$gap)
  }
  if (length(km)) {
    start <- switch(args$init,
      random = paste0("尝试 ", args$nstart, " 组随机初值"),
      rows = paste0("以", .cl_members(z$references[match(args$seed_rows, z$rows)]), "对应的点为初始中心"),
      manual = "采用题给的初始中心",
      paste0("用", if (args$init == "ward") " ", .cl_initial[[args$init]], "确定初始中心"))
    brief["K 均值"] <- sprintf("K 均值法将数据分为 %d 类，%s。类内平方和为 %.3f，类间平方和占总平方和的 %.2f%%。",
                             meta$k, start, km$tot.withinss, 100 * km$betweenss / km$totss)
  }
  comp <- tables$方法对照
  size <- if (meta$k <= 8L) .cl_sizes(tabulate(tables$分类结果$类别), z$unit) else {
    paste0("共分 ", meta$k, " 类")
  }
  if (is.finite(meta$silhouette)) size <- paste0(size, sprintf("，平均轮廓系数为 %.3f", meta$silhouette))
  if (meta$strategy == "both") size <- paste0("按 K 均值法分组，", size)
  agreement <- ""
  if (nrow(comp) > 1L) {
    ari <- comp$与主结果的调整兰德指数
    agreement <- if (all(ari > 1 - 1e-9)) "所比较的几种方法分组完全一致。" else {
      sprintf("其中%s与主方法分组差异最大，调整兰德指数为 %.3f。", comp$方法[which.min(ari)], min(ari))
    }
  }
  brief["聚类结果"] <- paste0(size, "。", agreement)
  shown <- if (meta$k > 6L) utils::head(order(tabulate(tables$分类结果$类别), decreasing = TRUE), 3L) else seq_len(meta$k)
  prefix <- if (meta$k > 6L) "以下列出规模最大的三类。" else ""
  brief["类别特征"] <- paste0(prefix, paste(profile$short[shown], collapse = "。"), "。")
  if (length(sensitivity)) brief["敏感性分析"] <- sensitivity$note
  brief
}

#' 对观测对象、指标或给定相关阵作聚类，返回 exam_res。
#' data 为原始表，vars 为指标列名，id_col 不参与距离计算。target 取 Q、R、corr。
#' strategy 可同时运行系统聚类和 K 均值，此时以 K 均值作主结果。
#' seed_rows 与 sensitivity_rows 按输入表的行号指定，完整案例筛选不改变行号。
#' nominal 给出 Gower 距离中按名义变量处理的列。pair_rows 可复算指定两行距离。
#' init = "manual" 时 initial_centers 接收 K 行原尺度矩阵，列次序与 vars 相同。
#' 已计算的完整距离对象保存在 models$distance。
run_cluster <- function(data, vars, id_col = NULL, target = "Q", strategy = NULL, k = 2L,
                        standardize = TRUE, distance = "euclidean", power = 3,
                        similarity = "pearson", transform = "abs", linkage = NULL,
                        beta = -.25, compare = TRUE, cut_height = NULL, max_k = 8L,
                        seed = 2026L, nstart = 25L, iter_max = 100L, algorithm = "Hartigan-Wong",
                        init = "random", seed_rows = NULL, init_col = NULL, radius = 1,
                        sensitivity_rows = NULL, initial_centers = NULL, nominal = NULL,
                        pair_rows = NULL) {
  target <- match.arg(target, c("Q", "R", "corr"))
  distance <- match.arg(distance, names(.cl_distance))
  similarity <- match.arg(similarity, names(.cl_similarity))
  transform <- match.arg(transform, names(.cl_transforms))
  can_km <- target == "Q" && distance == "euclidean"
  k <- .cl_int(k, "类别数", 2L)
  if (is.null(strategy)) {
    strategy <- if (can_km && is.null(cut_height) && nrow(data) > k) "both" else "hierarchy"
  }
  strategy <- match.arg(strategy, c("both", "hierarchy", "kmeans"))
  if (!can_km && strategy != "hierarchy") stop("K 均值法仅限于采用数值指标与欧氏距离的 Q 型聚类，请改选系统聚类。")
  if (!is.null(cut_height) && strategy != "hierarchy") stop("按高度切树时请将分析策略设为仅系统聚类。")
  init <- match.arg(init, names(.cl_initial))
  need_pairs <- strategy != "kmeans" || nrow(data) <= .cl_pair_limit || init %in% c("ward", "density")
  if (length(nominal)) {
    if (distance != "gower" || !all(nominal %in% vars)) stop("按名义变量处理的列只能从 Gower 距离的分析指标中选择。")
    data[nominal] <- lapply(data[nominal], factor)
  }
  z <- .cl_prepare(data, vars, id_col, target, distance, standardize, power, similarity, transform, need_pairs)
  if (length(nominal)) z$note <- paste0(z$note, .cl_text(nominal), "按名义变量处理。")
  n <- length(z$labels)
  if (is.null(linkage)) linkage <- if (z$euclidean) "ward.D2" else "average"
  linkage <- match.arg(linkage, names(.cl_linkage))
  args <- list(vars = vars, id_col = id_col, target = target, strategy = strategy, k = k)
  if (target == "Q") {
    args <- c(args, list(standardize = standardize, distance = distance))
    if (distance == "minkowski") args$power <- power
    args$nominal <- nominal
    args$pair_rows <- pair_rows
  } else args <- c(args, list(similarity = similarity, transform = transform))

  hierarchy <- km <- initial <- trace <- grid <- sensitivity <- km_note <- NULL
  groups <- list()
  if (strategy != "kmeans") {
    hierarchy <- .cl_tree_groups(z, linkage, beta, compare, k, cut_height)
    k <- hierarchy$k
    groups <- hierarchy$groups
    args <- c(args, list(linkage = linkage, beta = beta, compare = compare, cut_height = cut_height))
  }
  if (strategy != "hierarchy") {
    if (k >= n || k > nrow(unique(z$x))) stop("K 均值法的类别数 K 须小于完整记录行数，且不能超过不同观测组合的个数。")
    seed <- .cl_int(seed, "随机种子", 0L)
    nstart <- .cl_int(nstart, "随机起点数")
    iter_max <- .cl_int(iter_max, "迭代上限")
    max_k <- .cl_int(max_k, "比较类数上限", 2L)
    algorithm <- match.arg(algorithm, c("Hartigan-Wong", "MacQueen", "Lloyd", "Forgy"))
    initial <- .cl_start(z, k, init, seed_rows, init_col, data, radius, initial_centers)
    km <- .cl_fit_km(z$x, initial, seed, nstart, iter_max, algorithm)
    groups[["K 均值"]] <- km$cluster
    if (is.matrix(initial) && algorithm %in% c("Lloyd", "Forgy")) trace <- .cl_lloyd_steps(z$x, initial, iter_max)
    grid <- .cl_k_grid(z, km, max_k, seed, nstart, iter_max, algorithm)
    seed_refs <- if (init == "rows") z$references[match(seed_rows, z$rows)]
    km_note <- .cl_km_note(km, grid, init, algorithm, seed, nstart, iter_max, seed_refs, init_col, radius)
    if (length(sensitivity_rows)) sensitivity <- .cl_sensitivity(z, km, sensitivity_rows, seed, nstart, iter_max, algorithm)
    args <- c(args, list(max_k = max_k, seed = seed, nstart = nstart, iter_max = iter_max,
                         algorithm = algorithm, init = init))
    if (init == "rows") args$seed_rows <- seed_rows
    if (init == "manual") args$initial_centers <- initial_centers
    if (init == "group") args$init_col <- init_col
    if (init == "density") args$radius <- radius
    args$sensitivity_rows <- sensitivity_rows
  }

  main <- if (is.null(km)) groups[[1L]] else km$cluster
  sil <- .cl_silhouette(main, z$d)
  comp <- .cl_comparison(groups, z, main)
  profile <- if (!is.null(z$x)) .cl_profiles(z, main) else .cl_representatives(z, main)
  tables <- .cl_tables(z, main, sil, hierarchy, km, grid, initial, trace, sensitivity, groups, comp)
  tables <- append(tables, profile$tables, after = 2L)
  if (target == "Q") tables <- c(tables, .cl_pair(z, pair_rows, distance, power))
  plots <- .cl_plots(z, hierarchy$trees, main, grid, sil, profile$contrasts)

  title <- if (target == "Q") "Q 型聚类" else "R 型聚类"
  setup <- .cl_design(z, args, detail = TRUE)
  if (strategy == "both") setup <- paste0(setup, "下文以 K 均值法的分组和类中心作为主结果，并与系统聚类对照。")
  zero_distance <- !is.null(z$d) && all(z$d == 0)
  if (zero_distance) {
    setup <- paste0(setup, "所有对象两两距离均为 0，分组结果仅取决于程序对并列的处理。")
  }
  guidance <- paste0("计算使用 R ",
                     getRversion(), " 和 cluster ", utils::packageVersion("cluster"), "。")
  report <- paste(c(setup, hierarchy$note, km_note, .cl_diagnose(z, groups, main, comp, sil),
                    .cl_chain_note(hierarchy, tables$最大类直径, z), profile$report, sensitivity$note, guidance), collapse = "\n\n")
  pair_refs <- if (target == "Q") {
    pair <- tables$指定样品距离
    z$references[match(c(pair$样品一, pair$样品二), z$labels)]
  }
  meta <- list(n = n, k = k, sizes = paste(tabulate(main), collapse = " / "), silhouette = mean(sil),
               target = target, strategy = strategy, dropped = z$dropped, subject = z$unit,
               references = z$references, pair_refs = pair_refs)
  meta$brief <- .cl_brief(z, args, hierarchy, km, meta, profile, tables, sensitivity, zero_distance)
  models <- list(tree = hierarchy$trees[[1L]], trees = hierarchy$trees, kmeans = km, distance = z$d)
  new_exam_res("cluster", title, mv_call_code("run_cluster", args), tables, plots, report, meta, models)
}

## Shiny 控件。自动模式随度量切换，避免误将变量相关距离送进 K 均值或 Ward。
cluster_controls <- function(df, vars) {
  choices <- function(x) stats::setNames(names(x), unname(x))
  is_corr <- nrow(df) == length(vars) && length(vars) >= 2L &&
    all(vapply(df[vars], is.numeric, logical(1))) && isTRUE(all(abs(diag(as.matrix(df[vars])) - 1) < 1e-7))
  province <- all(c("地区", "每千人口入院人次", "床位周转次数") %in% names(df))
  ear <- all(c("EC", "EK", "EZ", "EX", "ECX", "EI", "AI") %in% names(df))
  use_scores <- length(attr(df, "exam_scores")) > 0L
  default_k <- if (province || (is_corr && "总肩宽" %in% vars)) 4L else if (ear) 5L else 2L
  allow_km <- "input.cluster_target == 'Q' && input.cluster_distance == 'euclidean'"
  use_tree <- paste0("!(", allow_km, ") || input.cluster_strategy != 'kmeans'")
  use_km <- paste0(allow_km, " && input.cluster_strategy != 'hierarchy'")
  geometric <- "input.cluster_target == 'Q' && ['euclidean','mahalanobis'].includes(input.cluster_distance)"
  shiny::tagList(
    shiny::selectInput("cluster_target", "聚类对象与输入类型",
                       c("Q 型 · 按行聚类" = "Q", "R 型 · 按指标聚类（原始数据）" = "R", "R 型 · 按指标聚类（相关矩阵）" = "corr"),
                       selected = if (is_corr) "corr" else "Q"),
    shiny::conditionalPanel("input.cluster_target == 'Q'",
      shiny::selectInput("cluster_distance", "行与行之间的距离", choices(.cl_distance)),
      shiny::conditionalPanel("['euclidean','manhattan','maximum','minkowski'].includes(input.cluster_distance)",
        shiny::checkboxInput("cluster_standardize", "按列作 Z 标准化", !use_scores),
        if (use_scores) shiny::helpText("当前已选入上一步生成的得分列。不重新标准化可保留各轴方差差异，勾选标准化则使各轴方差相等。")),
      shiny::conditionalPanel("input.cluster_distance == 'minkowski'",
        shiny::numericInput("cluster_power", "明氏距离阶数", 3, min = 1)),
      shiny::conditionalPanel("['canberra','canberra_mean'].includes(input.cluster_distance)",
        shiny::helpText("兰氏距离仅适用于原始正值。求和口径与 R 默认一致，平均口径对应课件第 8 页。")),
      shiny::conditionalPanel("['binary','matching','gower'].includes(input.cluster_distance)",
        shiny::helpText("双方同为 0 不代表相似时用 Jaccard 距离，全部为无序分类指标时用配合距离。")),
      shiny::conditionalPanel("input.cluster_distance == 'gower'",
        shiny::selectizeInput("cluster_nominal", "数字编码的名义指标（按是否同类计距）", vars, multiple = TRUE)),
      shiny::tags$details(
        shiny::tags$summary("复算两行之间的距离"),
        shiny::textInput("cluster_pair", "输入两个行号，留空时取前两行完整数据", placeholder = "如 1,2"))
    ),
    shiny::conditionalPanel("input.cluster_target == 'R'",
      shiny::selectInput("cluster_similarity", "变量间相似系数 c", choices(.cl_similarity))),
    shiny::conditionalPanel("input.cluster_target != 'Q'",
      shiny::selectInput("cluster_transform", "相似系数转距离", choices(.cl_transforms)),
      shiny::helpText("只有 1 − c 区分正负相关方向，其余变换只看相关强弱。输入相关阵时请将行名列设为 ID。")),
    shiny::conditionalPanel(allow_km,
      shiny::selectInput("cluster_strategy", "分析策略",
                         c("系统聚类 + K 均值" = "both", "仅系统聚类" = "hierarchy", "仅 K 均值" = "kmeans"),
                         selected = if (ear || nrow(df) > .cl_pair_limit) "kmeans" else if (nrow(df) <= 2) "hierarchy" else "both")),
    shiny::numericInput("cluster_k", "类别数 K", default_k, min = 2, step = 1),
    shiny::conditionalPanel(use_tree,
      shiny::conditionalPanel(geometric,
        shiny::selectInput("cluster_linkage", "类间距离", choices(.cl_linkage), selected = "ward.D2")),
      shiny::conditionalPanel(paste0("!(", geometric, ")"),
        shiny::selectInput("cluster_general", "类间距离", choices(.cl_linkage[.cl_general]), selected = "average")),
      shiny::conditionalPanel("input.cluster_linkage == 'flexible' || input.cluster_general == 'flexible'",
        shiny::numericInput("cluster_beta", "可变类平均参数 β", -.25, max = .99, step = .05)),
      shiny::checkboxInput("cluster_compare", "对照最短、最长、类平均及适用时的 Ward 法", TRUE),
      shiny::conditionalPanel(paste0("!(", use_km, ")"),
        shiny::checkboxInput("cluster_by_height", "按主方法的高度切树，替代指定 K", FALSE),
        shiny::conditionalPanel("input.cluster_by_height",
          shiny::numericInput("cluster_height", "切树高度", 1.8, min = 0, step = .1)))
    ),
    shiny::conditionalPanel(use_km,
      shiny::selectInput("cluster_init", "K 均值初始中心", choices(.cl_initial)),
      shiny::conditionalPanel("input.cluster_init == 'rows'",
        shiny::textInput("cluster_rows", "指定 K 个行号，逗号分隔", "1,4")),
      shiny::conditionalPanel("input.cluster_init == 'manual'",
        shiny::textAreaInput("cluster_centers", "原尺度初始中心，每行一个，逗号分隔", rows = 3),
        shiny::helpText("列顺序须与上方所选指标一致。勾选标准化时，输入的原尺度中心会自动换算到标准化尺度。")),
      shiny::conditionalPanel("input.cluster_init == 'group'",
        shiny::selectInput("cluster_init_col", "预分组列（请从指标中移除）", c("请选择" = "", names(df)))),
      shiny::conditionalPanel("input.cluster_init == 'density'",
        shiny::numericInput("cluster_radius", "邻域半径（按分析尺度）", 1, min = 0, step = .1)),
      shiny::selectInput("cluster_algorithm", "中心更新算法",
                         c("Hartigan-Wong" = "Hartigan-Wong", "按批 Lloyd / Forgy" = "Lloyd", "逐个 MacQueen" = "MacQueen")),
      shiny::conditionalPanel("input.cluster_init != 'random' && input.cluster_algorithm == 'Lloyd'",
        shiny::helpText("可逐轮查看每行数据到各中心的距离平方及所属类别。")),
      shiny::tags$details(
        shiny::tags$summary("随机初值、肘部图与敏感性分析"),
        shiny::numericInput("cluster_nstart", "随机起点数", if (province) 50L else 25L, min = 1, step = 1),
        shiny::numericInput("cluster_seed", "随机种子", 2026, min = 0, step = 1),
        shiny::numericInput("cluster_iter", "最大迭代次数", 100, min = 1, step = 1),
        shiny::numericInput("cluster_max_k", "肘部图最大 K（须小于有效行数）", 8, min = 2, step = 1),
        shiny::textInput("cluster_omit", "暂时排除的行号（可留空）", "",
                         placeholder = if (province) paste0("西藏为第 ", match("西藏", df[["地区"]]), " 行") else "如 2,7"),
        shiny::helpText("行号按当前数据表的原始位置填写。排除这些行后，仍在原分析尺度上以随机多起点重做 K 均值聚类。")
      )
    )
  )
}

.cl_parse_rows <- function(text) {
  if (!length(text) || !nzchar(trimws(text))) return(NULL)
  values <- suppressWarnings(as.numeric(strsplit(trimws(text), "[,，[:space:]]+")[[1L]]))
  if (any(!is.finite(values))) stop("行号请用逗号分隔。")
  values
}

cluster_args <- function(input) {
  target <- input$cluster_target
  distance <- if (target == "Q") input$cluster_distance else "euclidean"
  strategy <- if (target == "Q" && distance == "euclidean") input$cluster_strategy else "hierarchy"
  args <- list(target = target, strategy = strategy, k = input$cluster_k)
  if (target == "Q") {
    args$distance <- distance
    args$standardize <- isTRUE(input$cluster_standardize)
    if (distance == "minkowski") args$power <- input$cluster_power
    if (distance == "gower") args$nominal <- input$cluster_nominal
    args$pair_rows <- .cl_parse_rows(input$cluster_pair)
  } else {
    if (target == "R") args$similarity <- input$cluster_similarity
    args$transform <- input$cluster_transform
  }
  if (strategy != "kmeans") {
    geo <- target == "Q" && distance %in% c("euclidean", "mahalanobis")
    args$linkage <- if (geo) input$cluster_linkage else input$cluster_general
    args$compare <- isTRUE(input$cluster_compare)
    if (identical(args$linkage, "flexible")) args$beta <- input$cluster_beta
    if (strategy == "hierarchy" && isTRUE(input$cluster_by_height)) args$cut_height <- input$cluster_height
  }
  if (strategy != "hierarchy") {
    args$init <- input$cluster_init
    if (identical(args$init, "rows")) args$seed_rows <- .cl_parse_rows(input$cluster_rows)
    if (identical(args$init, "manual")) args$initial_centers <- input$cluster_centers
    if (identical(args$init, "group")) args$init_col <- input$cluster_init_col
    if (identical(args$init, "density")) args$radius <- input$cluster_radius
    args$algorithm <- input$cluster_algorithm
    args$nstart <- input$cluster_nstart
    args$seed <- input$cluster_seed
    args$iter_max <- input$cluster_iter
    args$max_k <- input$cluster_max_k
    args$sensitivity_rows <- .cl_parse_rows(input$cluster_omit)
  }
  args
}
