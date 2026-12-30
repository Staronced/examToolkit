## 判别分析 · 现行课件第 7–39 页
## 组序沿用分组变量的因子水平（数值按数值排序）。所有混淆表均为行真实、列判定。
## Fisher 用样本构成加权的组间离差阵；另设归类界值，不与 Bayes 先验混用。

.da_names <- c(
  pooled = "距离 · 合并协方差", separate = "距离 · 各类协方差",
  fisher = "Fisher 典则", lda = "Bayes 线性 LDA", qda = "Bayes 二次 QDA"
)

# 仅在值标签完整对应旧例时预填，以免把对照组当作阳性。
da_default_order <- function(df, group) {
  key <- attr(df, "exam_values")[[group]]
  if (!setequal(names(key), c("心梗组", "对照组"))) return("")
  labels <- c("对照组", "心梗组")
  values <- if (is.factor(df[[group]])) labels else key[labels]
  paste(values, collapse = ",")
}

da_controls <- function(df, vars) {
  shiny::tagList(
    shiny::selectInput("da_method", "重点解读的规则（同时计算其余规则）",
                       stats::setNames(names(.da_names), .da_names), selected = "lda"),
    shiny::selectInput("da_prior", "Bayes 先验", c("训练样本构成" = "sample", "各类相等" = "equal",
                                                "自定比例或概率" = "custom")),
    shiny::conditionalPanel("input.da_prior == 'custom'",
      shiny::textInput("da_prior_values", "按组序填入正数，逗号分隔", placeholder = "如 94,46 或 0.99,0.01")
    ),
    shiny::selectInput("da_validation", "回代之外的考核",
      c("留一法（刀切）" = "loo", "随机留出" = "split", "按列指定组外样本" = "external",
        "只做回代" = "none")),
    shiny::conditionalPanel("input.da_validation == 'split'",
      shiny::numericInput("da_train_fraction", "训练比例", .7, .05, .95, step = .05),
      shiny::numericInput("da_seed", "随机种子", 2024, min = 0, step = 1)
    ),
    shiny::conditionalPanel("input.da_validation == 'external'",
      shiny::selectInput("da_test_col", "训练和考核标记列", c("请选择" = "", names(df))),
      shiny::textInput("da_test_value", "考核组的值（其余非缺失值作训练）", "test")
    ),
    shiny::selectInput("da_selection", "变量进入方法",
      c("全部进入" = "all", "逐步偏 F（有进有出）" = "stepwise", "向前偏 F（只进）" = "forward")),
    shiny::conditionalPanel("input.da_selection != 'all'",
      shiny::numericInput("da_f_in", "进入 F 界值", 3.84, min = 0, step = .01),
      shiny::conditionalPanel("input.da_selection == 'stepwise'",
        shiny::numericInput("da_f_out", "剔除 F 界值", 2.71, min = 0, step = .01)
      ),
      shiny::selectizeInput("da_keep", "强制保留", choices = vars, multiple = TRUE),
      shiny::selectizeInput("da_compare", "另选一组指标与筛选后 LDA 对照", choices = vars, multiple = TRUE),
      shiny::conditionalPanel("input.da_validation == 'loo'",
        shiny::checkboxInput("da_nested", "每折重新筛选并估计样本先验（较慢）", FALSE)
      )
    ),
    shiny::tags$details(
      shiny::tags$summary("待判数据与个案复算"),
      shiny::helpText("分组列为空的记录会自动作为待判对象。若数据用 0、99 或 ? 等特殊编码表示待判，请在下方填写。"),
      shiny::textInput("da_unknown", "额外待判编码（逗号分隔）", ""),
      shiny::textAreaInput("da_new", "新增待判记录（每行一条，按所选指标的顺序填写原始数值）",
                           placeholder = "例如 0, 100, 175, 0.19, 0.18", rows = 3),
      shiny::helpText(shiny::textOutput("da_variable_order", inline = TRUE)),
      shiny::numericInput("da_case", "复算行号（填 0 优先复算第一条待判记录）", 0, min = 0, step = 1)
    ),
    shiny::tags$details(
      shiny::tags$summary("组序、误判代价与判别轴"),
      shiny::textInput("da_order", "指定组序（逗号分隔，留空按因子水平）", da_default_order(df, "group")),
      shiny::helpText("二分类中默认第二组为阳性。误判代价只影响 Bayes 判别的决策边界，默认两者相等。"),
      shiny::numericInput("da_fn", "漏判阳性的代价", 1, min = .001),
      shiny::numericInput("da_fp", "误判为阳性的代价", 1, min = .001),
      shiny::selectInput("da_cut", "两类 Fisher 分界",
        c("两重心中点" = "midpoint", "按组样本量加权（课件第 19 页）" = "weighted",
          "自定原始得分界值" = "custom")),
      shiny::conditionalPanel("input.da_cut == 'custom'",
        shiny::numericInput("da_cut_value", "未中心化第一轴分界", 0)),
      shiny::numericInput("da_axes", "Fisher 使用前几轴（0 为全部非零轴）", 0, min = 0, step = 1),
      shiny::numericInput("da_alpha", "检验水准", .05, min = .001, max = .99, step = .01),
      shiny::selectizeInput("da_transform", "需变换的指标（先检查偏态和异常值）", vars, multiple = TRUE),
      shiny::numericInput("da_power", "Box-Cox 幂（0 取自然对数，原值须为正）", 0, step = .1)
    )
  )
}

.da_split <- function(s) {
  if (is.null(s) || !nzchar(trimws(s))) return(character())
  trimws(strsplit(s, "[,，]", perl = TRUE)[[1L]])
}

da_args <- function(input) {
  prior <- input$da_prior
  if (prior == "custom") prior <- suppressWarnings(as.numeric(.da_split(input$da_prior_values)))
  list(method = input$da_method, prior = prior, validation = input$da_validation,
       train_fraction = input$da_train_fraction, seed = input$da_seed,
       test_col = input$da_test_col, test_value = input$da_test_value,
       selection = input$da_selection, f_in = input$da_f_in, f_out = input$da_f_out,
       keep = input$da_keep, compare_vars = input$da_compare, nested = isTRUE(input$da_nested),
       unknown = .da_split(input$da_unknown), new_cases = input$da_new, case = input$da_case,
       group_order = .da_split(input$da_order), fn_cost = input$da_fn, fp_cost = input$da_fp,
       fisher_cut = input$da_cut, cut_value = input$da_cut_value, axes = input$da_axes,
       alpha = input$da_alpha, transform_vars = input$da_transform, power = input$da_power)
}

## 分组列可含 NA 或专门的待判码。新增记录按原始候选变量的顺序输入。
.da_new_matrix <- function(new_cases, vars) {
  if (is.null(new_cases) || (is.character(new_cases) && !nzchar(trimws(new_cases[1])))) return(NULL)
  if (is.character(new_cases)) {
    lines <- trimws(strsplit(new_cases, "[\r\n;；]+")[[1L]])
    new_cases <- strsplit(lines[nzchar(lines)], "[,，[:space:]]+")
    if (!length(new_cases) || any(lengths(new_cases) != length(vars))) {
      stop("每行新增待判记录的数值个数必须等于候选指标数，顺序为 ", paste(vars, collapse = "、"), "。")
    }
    new_cases <- do.call(rbind, new_cases)
  }
  if (is.null(dim(new_cases))) new_cases <- rbind(new_cases)
  if (all(vars %in% colnames(new_cases))) new_cases <- new_cases[, vars, drop = FALSE]
  if (ncol(new_cases) != length(vars)) stop("新增待判数据的列数与所选指标数不符。")
  x <- suppressWarnings(matrix(as.numeric(as.matrix(new_cases)), ncol = length(vars)))
  if (any(!is.finite(x))) stop("手动输入的待判指标必须全部为有限数值。")
  colnames(x) <- vars
  x
}

.da_random_train <- function(index, fraction, seed) {
  if (!is.finite(fraction) || fraction <= 0 || fraction >= 1) stop("训练集比例必须严格在 0 与 1 之间。")
  if (!is.finite(seed) || seed < 0 || seed > .Machine$integer.max) stop("请填写非负整数作为随机种子。")
  had_seed <- exists(".Random.seed", .GlobalEnv, inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", .GlobalEnv)
  on.exit(if (had_seed) assign(".Random.seed", old_seed, .GlobalEnv) else rm(".Random.seed", envir = .GlobalEnv))
  set.seed(seed)
  index[sample.int(length(index), round(fraction * length(index)))]
}

.da_data <- function(data, vars, id_col, group, cfg) {
  if (length(group) != 1L || !length(vars) || anyDuplicated(vars) || !all(c(vars, group, id_col) %in% names(data))) {
    stop("请选定 1 个分组列及至少 1 个数值指标，且指标不能重复。")
  }
  if (any(c(group, id_col) %in% vars)) stop("分组列与编号列不能同时作为判别指标。")
  if (!all(vapply(data[vars], is.numeric, logical(1)))) stop("所有判别指标都必须为数值列。")
  x <- as.matrix(data.frame(lapply(data[vars], as.numeric), check.names = FALSE))
  id <- if (length(id_col)) as.character(data[[id_col]]) else as.character(exam_file_rows(data))
  g <- data[[group]]
  label <- trimws(as.character(g))
  label[is.na(g) | label %in% c("", cfg$unknown)] <- NA_character_
  group_order <- cfg$group_order
  if (!length(group_order)) group_order <- intersect(trimws(levels(factor(g))), label)
  group_order <- as.character(group_order)
  if (anyDuplicated(group_order) || !setequal(stats::na.omit(label), group_order)) {
    stop("手工指定的组序须完整列出所有已知组别且每组仅出现一次，请核对组名及待判编码。")
  }

  extra <- .da_new_matrix(cfg$new_cases, vars)
  rows <- seq_len(nrow(data))
  if (length(extra)) {
    x <- rbind(x, extra)
    rows <- c(rows, rep(NA_integer_, nrow(extra)))
    id <- c(id, paste0("新增记录", seq_len(nrow(extra))))
    label <- c(label, rep(NA_character_, nrow(extra)))
  }
  if (length(cfg$transform_vars)) {
    cols <- cfg$transform_vars
    if (!all(cols %in% vars) || !is.finite(cfg$power)) stop("请核对需变换的指标名称及 Box-Cox 幂次。")
    a <- x[, cols, drop = FALSE]
    if (any(a <= 0, na.rm = TRUE)) stop("Box-Cox 变换要求原始取值全部为正数，请检查 ", paste(cols, collapse = "、"), "。")
    x[, cols] <- if (cfg$power == 0) log(a) else expm1(cfg$power * log(a)) / cfg$power
  }
  good <- rowSums(!is.finite(x)) == 0
  y <- factor(label, levels = group_order)
  known <- which(good & !is.na(y))
  train <- known
  if (cfg$validation == "split") train <- .da_random_train(known, cfg$train_fraction, cfg$seed)
  if (cfg$validation == "external") {
    if (!length(cfg$test_col) || !cfg$test_col %in% names(data) || cfg$test_col %in% c(vars, group)) {
      stop("请选择独立于分组列和判别指标之外的考核标记列。")
    }
    mark <- as.character(data[[cfg$test_col]][known])
    if (anyNA(mark) || any(!nzchar(trimws(mark)))) stop("部分已知组别的记录缺少考核标记，请补齐标记或先排除这些行。")
    train <- known[mark != cfg$test_value]
  }
  test <- setdiff(known, train)
  if (cfg$validation %in% c("external", "split") && !length(test)) stop("考核集为空，请检查考核组标记值或留出比例。")
  if (nlevels(y) < 2 || any(table(y[train]) < 2)) {
    stop("训练集至少需要两个组别，且每组至少包含 2 条完整记录。请核对分组列、待判编码或留出比例。")
  }
  role <- rep("待判", nrow(x))
  role[!good] <- "缺失或非有限"
  role[train] <- "训练"
  role[test] <- "考核"
  info <- data.frame(行号 = rows, 编号 = id, 用途 = role, 实际 = label)
  list(x = x, y = y, train = train, test = test, info = info, good = which(good))
}

## T、W、B 分别为总、组内和组间离差积和矩阵。样本协方差按自由度作分母。
.da_scatter <- function(x, y) {
  n <- nrow(x)
  counts <- as.numeric(table(y))
  k <- length(counts)
  if (any(counts < 2)) stop("训练集中有组别的完整记录不足两条。")
  idx <- split(seq_len(n), y)
  means <- rowsum(x, as.integer(y), reorder = TRUE) / counts
  rownames(means) <- levels(y)
  residual <- x - means[as.integer(y), , drop = FALSE]
  W <- crossprod(residual)
  B <- crossprod(sqrt(counts) * sweep(means, 2L, colMeans(x)))
  covariance <- lapply(idx, function(i) crossprod(residual[i, , drop = FALSE]) / (length(i) - 1L))
  list(n = n, k = k, counts = counts, groups = levels(y), means = means, W = W, B = B,
       T = W + B, covariance = covariance, pooled = W / (n - k))
}

## 对每个候选变量同时计算控制已选变量后的残余离差。
## Schur 补给出扩充前后行列式之比，避免直接计算两个极大行列式。
.da_residual_ss <- function(s, base) {
  if (!length(base)) return(diag(s))
  a <- s[base, , drop = FALSE]
  z <- forwardsolve(t(chol(a[, base, drop = FALSE])), a)
  diag(s) - colSums(z^2)
}

.da_partial <- function(sc, base, candidates) {
  w <- .da_residual_ss(sc$W, base)[candidates]
  t <- .da_residual_ss(sc$T, base)[candidates]
  valid <- w > 1e-10 * diag(sc$W)[candidates] & t > 0
  lambda <- ifelse(valid, pmin(1, w / t), NA_real_)
  df1 <- sc$k - 1L
  df2 <- sc$n - sc$k - length(base)
  f <- (1 - lambda) / lambda * df2 / df1
  data.frame(指标 = candidates, 偏Λ = unname(lambda), 偏F = unname(f), 分子自由度 = df1,
             分母自由度 = df2, P值 = unname(stats::pf(f, df1, df2, lower.tail = FALSE)))
}

.da_logdet <- function(s) as.numeric(determinant(s, logarithm = TRUE)$modulus)

.da_select <- function(sc, cfg, record = TRUE) {
  vars <- colnames(sc$W)
  if (cfg$selection == "all") return(list(vars = vars))
  selected <- cfg$keep
  if (!all(selected %in% vars) || anyDuplicated(selected)) stop("强制保留的指标必须全部在候选指标之内，且不能重复。")
  if (length(selected) && !.da_invertible(sc$W[selected, selected, drop = FALSE])) {
    stop("强制保留的指标存在组内常数或完全共线，无法参与判别。")
  }
  steps <- list()
  examined <- list()
  repeat {
    remaining <- setdiff(vars, selected)
    if (!length(remaining) || sc$n - sc$k <= length(selected)) break
    checks <- .da_partial(sc, selected, remaining)
    if (record) examined[[length(examined) + 1L]] <- data.frame(轮次 = length(examined) + 1L,
      已进入 = paste(selected, collapse = "、"), checks)
    best <- which.max(checks$偏F)
    if (!length(best) || checks$偏F[best] <= cfg$f_in) break
    selected <- c(selected, checks$指标[best])
    if (record) steps[[length(steps) + 1L]] <- .da_step(sc, selected, "引入", checks[best, ])
    if (cfg$selection == "forward") next
    repeat {
      removable <- setdiff(selected, cfg$keep)
      if (!length(removable)) break
      test_drop <- function(j) .da_partial(sc, setdiff(selected, j), j)
      checks <- do.call(rbind, lapply(removable, test_drop))
      worst <- which.min(checks$偏F)
      if (!length(worst) || checks$偏F[worst] >= cfg$f_out) break
      selected <- setdiff(selected, checks$指标[worst])
      if (record) steps[[length(steps) + 1L]] <- .da_step(sc, selected, "剔除", checks[worst, ])
    }
  }
  final_checks <- NULL
  if (record && length(selected)) {
    final_checks <- do.call(rbind, lapply(selected, function(j) .da_partial(sc, setdiff(selected, j), j)))
    final_checks$强制保留 <- final_checks$指标 %in% cfg$keep
  }
  list(vars = selected, steps = do.call(rbind, steps), examined = do.call(rbind, examined),
       final = final_checks)
}

.da_step <- function(sc, selected, action, check) {
  log_ratio <- .da_logdet(sc$W[selected, selected, drop = FALSE]) -
    .da_logdet(sc$T[selected, selected, drop = FALSE])
  data.frame(操作 = action, check, 模型Λ = exp(log_ratio), 已选 = paste(selected, collapse = "、"))
}

.da_invertible <- function(s) {
  all(diag(s) > 0) && min(eigen(stats::cov2cor(s), symmetric = TRUE, only.values = TRUE)$values) > 1e-10
}

.da_box <- function(sc, separate_ok) {
  p <- ncol(sc$W)
  df <- (sc$k - 1L) * p * (p + 1) / 2
  correction <- (2*p^2 + 3*p - 1) / (6*(p+1)*(sc$k-1)) *
    (sum(1 / (sc$counts - 1)) - 1 / (sc$n - sc$k))
  m <- NA_real_
  if (separate_ok) {
    m <- (sc$n - sc$k) * .da_logdet(sc$pooled) -
      sum((sc$counts - 1) * vapply(sc$covariance, .da_logdet, numeric(1)))
  }
  chisq <- if (correction < 1) max(0, m * (1 - correction)) else NA_real_
  data.frame(Box_M = m, 校正系数 = correction, 近似卡方 = chisq, 自由度 = df,
             P值 = stats::pchisq(chisq, df, lower.tail = FALSE))
}

## 组内归一化的典则轴在投影空间中使用欧氏距离。二分类固定第二组得分更高，
## 避免交叉验证中特征向量变号改变手工设定的判界。
.da_fisher <- function(x, y, sc, cfg) {
  within_sd <- sqrt(diag(sc$pooled))
  if (max(abs(sc$B)) == 0) return(NULL)
  scaled <- sweep(x, 2L, within_sd, "/")
  fit <- MASS::lda(scaled, y)
  e <- sweep(fit$scaling, 1L, within_sd, "/")
  centres <- sc$means %*% e
  if (sc$k == 2 && centres[1, 1] > centres[2, 1]) {
    e <- -e
    centres <- -centres
  }
  axes <- if (cfg$axes > 0) min(cfg$axes, ncol(e)) else ncol(e)
  cut <- NULL
  if (sc$k == 2L) {
    cut <- switch(cfg$fisher_cut, midpoint = mean(centres),
                  weighted = stats::weighted.mean(centres[, 1], sc$counts),
                  custom = cfg$cut_value)
  }
  roots <- fit$svd^2 * (sc$k - 1) / (sc$n - sc$k)
  list(e = e, centres = centres, roots = roots, axes = axes, cut = cut,
       centre = drop(colMeans(x) %*% e))
}

.da_priors <- function(sc, prior) {
  priors <- list(sample = sc$counts / sc$n, equal = rep(1 / sc$k, sc$k))
  if (is.numeric(prior)) {
    if (length(prior) != sc$k || any(!is.finite(prior)) || any(prior <= 0)) {
      stop("自定义先验须为每组提供一个正数，当前组序为 ", paste(sc$groups, collapse = "、"), "。")
    }
    if (!is.null(names(prior))) {
      if (!setequal(names(prior), sc$groups)) stop("自定义先验的组名与实际组别不符，请核对。")
      prior <- prior[sc$groups]
    }
    priors$custom <- prior / sum(prior)
  } else if (!prior %in% names(priors)) stop("先验概率设置应选择样本构成、各类相等或自定义各组比例。")
  priors
}

.da_fit <- function(x, y, cfg, priors = NULL) {
  sc <- .da_scatter(x, y)
  if (!.da_invertible(sc$pooled)) stop("合并协方差矩阵奇异，无法求逆。请剔除组内常数或完全共线指标，或开启逐步偏 F 筛选。")
  if (is.null(priors)) priors <- .da_priors(sc, cfg$prior)
  valid <- vapply(sc$covariance, .da_invertible, logical(1))
  inv <- if (all(valid)) lapply(sc$covariance, function(s) chol2inv(chol(s)))
  list(sc = sc, pooled_inv = chol2inv(chol(sc$pooled)), inv = inv, valid = valid, priors = priors,
       log_det = if (all(valid)) vapply(sc$covariance, .da_logdet, numeric(1)),
       fisher = .da_fisher(x, y, sc, cfg))
}

.da_squared_dist <- function(x, means, inv = NULL) {
  d <- matrix(0, nrow(x), nrow(means), dimnames = list(NULL, rownames(means)))
  for (j in seq_len(nrow(means))) {
    residual <- sweep(x, 2L, means[j, ])
    weight <- if (is.list(inv)) inv[[j]] else inv
    adjusted <- if (is.null(weight)) residual else residual %*% weight
    d[, j] <- rowSums(adjusted * residual)
  }
  d
}

## 并列最优记 0（暂不归类），无法估计记 NA。避免 max.col 默认随机破 ties。
.da_winner <- function(scores) {
  if (is.null(scores)) return(NULL)
  choice <- max.col(scores, ties.method = "first")
  best <- scores[cbind(seq_len(nrow(scores)), choice)]
  ties <- rowSums(abs(scores - best) <= 1e-11 * pmax(1, abs(best))) > 1L
  choice[ties] <- 0L
  choice
}

.da_bayes <- function(score, cfg) {
  maximum <- score[cbind(seq_len(nrow(score)), max.col(score, ties.method = "first"))]
  prob <- exp(score - maximum)
  prob <- prob / rowSums(prob)
  utility <- prob
  if (ncol(prob) == 2) utility <- sweep(prob, 2L, c(cfg$fp_cost, cfg$fn_cost), "*")
  list(posterior = prob, choice = .da_winner(utility))
}

.da_predict <- function(fit, x, cfg) {
  sc <- fit$sc
  f <- fit$fisher
  empty <- matrix(NA_real_, nrow(x), sc$k, dimnames = list(NULL, sc$groups))
  pooled <- .da_squared_dist(x, sc$means, fit$pooled_inv)
  separate <- if (length(fit$inv)) .da_squared_dist(x, sc$means, fit$inv) else empty
  pred <- list(pooled = .da_winner(-pooled), separate = .da_winner(-separate))
  z <- NULL
  projected <- empty
  if (!is.null(f)) {
    z <- x %*% f$e
    ix <- seq_len(f$axes)
    projected <- .da_squared_dist(z[, ix, drop = FALSE], f$centres[, ix, drop = FALSE])
    pred$fisher <- if (sc$k == 2) .da_winner(cbind(f$cut - z[, 1], z[, 1] - f$cut)) else .da_winner(-projected)
  } else pred$fisher <- rep(NA_integer_, nrow(x))

  prior_id <- if (is.numeric(cfg$prior)) "custom" else cfg$prior
  selected_prior <- fit$priors[[prior_id]]
  post <- list()
  for (prior_name in names(fit$priors)) {
    log_prior <- log(fit$priors[[prior_name]])
    # 消去每类共有的二次项后，LDA 与按合并马氏距离计分给出相同后验。
    lda <- .da_bayes(sweep(-pooled / 2, 2L, log_prior, "+"), cfg)
    qda <- if (length(fit$inv)) {
      .da_bayes(sweep(-separate / 2, 2L, log_prior - fit$log_det / 2, "+"), cfg)
    } else list(posterior = empty, choice = rep(NA_integer_, nrow(x)))
    pred[[paste0("lda_", prior_name)]] <- lda$choice
    pred[[paste0("qda_", prior_name)]] <- qda$choice
    if (prior_name == prior_id) post <- list(lda = lda$posterior, qda = qda$posterior)
  }
  beta <- sc$means %*% fit$pooled_inv
  intercept <- log(selected_prior) - rowSums(beta * sc$means) / 2
  lda_score <- sweep(tcrossprod(x, beta), 2L, intercept, "+")
  qda_score <- if (length(fit$inv)) sweep(-separate / 2, 2L, log(selected_prior) - fit$log_det / 2, "+") else empty
  list(choice = do.call(cbind, pred), z = z, projected = projected, pooled = pooled,
       separate = separate, post = post, lda_score = lda_score, qda_score = qda_score)
}

.da_labels <- function(names) {
  labels <- .da_names[sub("_.*", "", names)]
  suffix <- c(sample = "样本先验", equal = "等先验", custom = "自定先验")
  bayes <- grepl("_", names)
  labels[bayes] <- paste(labels[bayes], suffix[sub("^.*_", "", names[bayes])])
  unname(labels)
}

.da_class <- function(index, groups) c("暂不归类", groups)[index + 1L]

## 默认与 MASS 的 CV=TRUE 一致，固定先验与已定指标；嵌套方式在每个训练折重做筛选。
.da_validate <- function(d, fit, predictions, cfg) {
  if (cfg$validation == "none") return(NULL)
  if (cfg$validation != "loo") {
    which_test <- match(d$test, d$good)
    label <- if (cfg$validation == "external") "组外" else "随机留出"
    return(list(index = d$test, choice = predictions$choice[which_test, , drop = FALSE], label = label))
  }
  cv <- predictions$choice[match(d$train, d$good), , drop = FALSE]
  cv[] <- NA_integer_
  errors <- rep("", length(d$train))
  chosen <- character(length(d$train))
  for (i in seq_along(d$train)) {
    train <- d$train[-i]
    y <- d$y[train]
    test <- d$train[i]
    result <- tryCatch({
      vars <- colnames(fit$sc$W)
      if (cfg$nested) {
        if (min(table(y)) < 2) stop("留一后至少有一组的记录不足两条")
        vars <- .da_select(.da_scatter(d$x[train, , drop = FALSE], y), cfg, record = FALSE)$vars
        if (!length(vars)) stop("此折无指标达到筛选要求")
      }
      chosen[i] <- paste(vars, collapse = "、")
      model <- .da_fit(d$x[train, vars, drop = FALSE], y, cfg, if (!cfg$nested) fit$priors)
      .da_predict(model, d$x[test, vars, drop = FALSE], cfg)$choice
    }, error = function(e) conditionMessage(e))
    if (is.character(result)) {
      errors[i] <- result
    } else {
      cv[i, ] <- result[1, colnames(cv)]
      if (is.na(cv[i, "separate"])) errors[i] <- "组内协方差不可逆，组别距离与 QDA 未估计"
    }
  }
  list(index = d$train, choice = cv, label = if (cfg$nested) "嵌套留一" else "留一",
       errors = errors, chosen = chosen)
}

## 考核表把未判、失败单列。总错判率以已归类的数量为分母，另报覆盖率。
.da_evaluate <- function(pred, y, label, cfg) {
  truth <- as.integer(y)
  groups <- levels(y)
  summary <- list()
  details <- list()
  for (j in seq_len(ncol(pred))) {
    method <- .da_labels(colnames(pred)[j])
    choice <- pred[, j]
    missed <- is.na(choice)
    tied <- !missed & choice == 0L
    classified <- !(missed | tied)
    n <- sum(classified)
    wrong <- sum(choice[classified] != truth[classified])
    cm <- table(真实 = y, 判定 = factor(choice, levels = seq_along(groups), labels = groups))
    per_class <- rowSums(cm)
    sensitivity <- diag(cm) / pmax(1L, per_class)
    sensitivity[per_class == 0] <- NA_real_
    results <- data.frame(考核 = label, 方法 = method, 样本 = length(y), 已判 = n,
      未判 = sum(tied), 失败 = sum(missed), 错判 = wrong,
      覆盖率 = n / length(y), 错判率 = if (n) wrong / n else NA_real_, 正确率 = if (n) 1 - wrong / n else NA_real_,
      平衡正确率 = mean(sensitivity))
    if (length(groups) == 2L) {
      results$漏判 <- unname(cm[2, 1])
      results$误报 <- unname(cm[1, 2])
      results$灵敏度 <- sensitivity[2]
      results$特异度 <- sensitivity[1]
      results$平均损失 <- if (n) (cm[2, 1]*cfg$fn_cost + cm[1, 2]*cfg$fp_cost) / n else NA_real_
    }
    summary[[j]] <- results
    colnames(cm) <- paste0("判为_", groups)
    details[[j]] <- data.frame(考核 = label, 方法 = method, 实际 = groups,
       as.data.frame.matrix(cm), 已判 = per_class, 错判 = per_class - diag(cm),
       错判率 = 1 - sensitivity, 未判 = tabulate(truth[tied], length(groups)),
       失败 = tabulate(truth[missed], length(groups)), row.names = NULL, check.names = FALSE)
  }
  list(summary = do.call(rbind, summary), details = do.call(rbind, details))
}

## 分组均值检验和重心距离在共同协方差假定下解释，协方差不齐时作参考。
.da_manova <- function(x, y, sc) {
  if (ncol(x) == 1L) {
    test <- .da_partial(sc, NULL, colnames(x))
    return(data.frame(检验 = "单因素方差分析", Wilks_Λ = test$偏Λ, F值 = test$偏F,
                      分子自由度 = test$分子自由度, 分母自由度 = test$分母自由度, P值 = test$P值))
  }
  test <- summary(stats::manova(x ~ y), test = "Wilks")$stats[1, ]
  data.frame(检验 = "多元方差分析", Wilks_Λ = test[2], F值 = test[3], 分子自由度 = test[4],
             分母自由度 = test[5], P值 = test[6], row.names = NULL)
}

.da_pairs <- function(fit) {
  sc <- fit$sc
  d2 <- .da_squared_dist(sc$means, sc$means, fit$pooled_inv)
  pairs <- which(upper.tri(d2), arr.ind = TRUE)
  i <- pairs[, 1]
  j <- pairs[, 2]
  p <- ncol(sc$W)
  df <- sc$n - sc$k - p + 1
  hotelling <- d2[pairs] / (1/sc$counts[i] + 1/sc$counts[j])
  f <- hotelling * df / (p * (sc$n - sc$k))
  pv <- stats::pf(f, p, df, lower.tail = FALSE)
  data.frame(组一 = sc$groups[i], 组二 = sc$groups[j], 合并马氏距离平方 = d2[pairs],
             F值 = f, 分子自由度 = p, 分母自由度 = df, P值 = pv, Holm校正P = stats::p.adjust(pv, "holm"))
}

.da_diagnostics <- function(x, y, sc) {
  info <- list()
  for (j in seq_len(sc$k)) {
    sample <- x[as.integer(y) == j, , drop = FALSE]
    sd <- sqrt(diag(sc$covariance[[j]]))
    scaled <- sweep(sweep(sample, 2L, colMeans(sample)), 2L, sd, "/")
    # 只标记供核查，不删除记录。三倍组内标准差为描述性提示线。
    info[[j]] <- data.frame(分组 = sc$groups[j], 指标 = colnames(x), 样本数 = nrow(sample),
      均值 = colMeans(sample), 标准差 = sd, 最小值 = apply(sample, 2, min), 最大值 = apply(sample, 2, max),
      偏度矩系数 = colMeans(scaled^3) * (nrow(sample)/(nrow(sample) - 1))^1.5,
      超过三倍标准差 = colSums(abs(scaled) > 3), row.names = NULL)
  }
  out <- do.call(rbind, info)
  out$最大最小组方差比 <- stats::ave(out$标准差^2, out$指标,
                                 FUN = function(v) if (min(v) == 0) NA_real_ else max(v)/min(v))
  out
}

.da_matrix_rows <- function(matrices) {
  rows <- lapply(names(matrices), function(k) {
    m <- matrices[[k]]
    data.frame(矩阵 = k, 行变量 = rownames(m), m, row.names = NULL, check.names = FALSE)
  })
  do.call(rbind, rows)
}

.da_fisher_tables <- function(fit, pred, d) {
  f <- fit$fisher
  if (is.null(f)) return(NULL)
  sc <- fit$sc
  roots <- f$roots
  share <- roots / sum(roots)
  residual_df <- (ncol(sc$W) - seq_along(roots) + 1L) * (sc$k - seq_along(roots))
  lambda <- rev(cumprod(rev(1 / (1 + roots))))
  chisq <- -(sc$n - 1 - (ncol(sc$W) + sc$k)/2) * log(lambda)
  power <- data.frame(判别轴 = colnames(f$e), 离差特征根 = roots,
    均方特征根 = roots * (sc$n - sc$k)/(sc$k - 1), 典型相关 = sqrt(roots/(1 + roots)),
    判别贡献率 = share, 累计贡献率 = cumsum(share), 本轴起Wilks_Λ = lambda,
    近似卡方 = chisq, 自由度 = residual_df, P值 = stats::pchisq(chisq, residual_df, lower.tail = FALSE),
    用于归类 = seq_along(roots) <= f$axes, 中心化减数 = f$centre, row.names = NULL)
  sd <- sqrt(diag(sc$pooled))
  standardized <- f$e * sd
  structure <- (sc$pooled %*% f$e) / sd
  coef <- .da_matrix_rows(list(原始系数 = f$e, 组内标准化系数 = standardized, 组内结构相关 = structure))
  variance <- t(vapply(sc$covariance, function(s) diag(crossprod(f$e, s %*% f$e)), numeric(ncol(f$e))))
  if (ncol(f$e) == 1) variance <- t(variance)
  colnames(variance) <- paste0("方差_", colnames(f$e))
  centres <- data.frame(分组 = sc$groups, f$centres, variance, row.names = NULL)
  if (sc$k == 2L) {
    centres$实际分界 <- f$cut
    centres$重心中点 <- mean(f$centres)
    centres$样本量加权界值 <- stats::weighted.mean(f$centres[, 1], sc$counts)
  }
  centered <- sweep(pred$z, 2L, f$centre)
  colnames(centered) <- paste0("中心化_", colnames(f$e))
  list(典则判别力与序贯检验 = power, 典则系数与结构相关 = coef, 典则重心及判界 = centres,
       典则得分 = data.frame(d$info[d$good, ], pred$z, centered))
}

.da_coef_tables <- function(fit, cfg) {
  sc <- fit$sc
  q <- fit$priors[[if (is.numeric(cfg$prior)) "custom" else cfg$prior]]
  lda <- sc$means %*% fit$pooled_inv
  dimnames(lda) <- dimnames(sc$means)
  lda0 <- log(q) - rowSums(lda * sc$means)/2
  linear <- data.frame(分组 = sc$groups, 常数 = lda0, lda, row.names = NULL, check.names = FALSE)
  distance <- NULL
  if (sc$k == 2) {
    difference <- lda[2, ] - lda[1, ]
    distance <- data.frame(常数 = -sum(colMeans(sc$means) * difference),
                           matrix(difference, nrow = 1L, dimnames = list(NULL, colnames(lda))),
                           check.names = FALSE)
  }
  quad <- quadratic <- NULL
  if (length(fit$inv)) {
    a <- lda
    for (j in seq_len(sc$k)) a[j, ] <- sc$means[j, ] %*% fit$inv[[j]]
    constants <- log(q) - fit$log_det / 2 - rowSums(a * sc$means)/2
    quad <- data.frame(分组 = sc$groups, 常数 = constants, a, row.names = NULL, check.names = FALSE)
    matrices <- lapply(fit$inv, function(m) {
      dimnames(m) <- dimnames(sc$W)
      -m / 2
    })
    quadratic <- .da_matrix_rows(matrices)
  }
  list(两组距离差函数 = distance, LDA判别函数 = linear, QDA常数与一次项 = quad, QDA二次型矩阵 = quadratic)
}

.da_cases <- function(d, fit, pred, validation, primary, cfg) {
  groups <- fit$sc$groups
  table <- d$info
  index <- d$good
  table$判定 <- NA_character_
  table$判定[index] <- .da_class(pred$choice[, primary], groups)
  table$最大后验概率 <- NA_real_
  table$LD1 <- NA_real_
  table$验证判定 <- NA_character_
  if (!is.null(pred$z)) table$LD1[index] <- pred$z[, 1]
  if (!is.null(pred$post[[cfg$method]])) {
    table$最大后验概率[index] <- apply(pred$post[[cfg$method]], 1L, max)
  }
  if (length(validation)) {
    table$验证判定[validation$index] <- .da_class(validation$choice[, primary], groups)
    if (length(validation$chosen)) {
      table$留一入模 <- table$留一失败原因 <- NA_character_
      table$留一入模[validation$index] <- validation$chosen
      table$留一失败原因[validation$index] <- validation$errors
    }
  }
  choice <- pred$choice
  colnames(choice) <- .da_labels(colnames(choice))
  classes <- as.data.frame(choice, check.names = FALSE)
  classes[] <- lapply(classes, .da_class, groups = groups)
  all_classes <- data.frame(d$info[index, ], classes, check.names = FALSE)
  case_ix <- if (cfg$case == 0) {
    first_unknown <- which(table$用途 == "待判")
    if (length(first_unknown)) first_unknown[1] else index[1]
  } else cfg$case
  j <- match(case_ix, index)
  if (is.na(j)) stop("复算行号超出数据范围，或该行存在指标缺失。")
  case <- data.frame(编号 = table$编号[case_ix], 组别 = groups, 合并距离平方 = pred$pooled[j, ],
    各组距离平方 = pred$separate[j, ], 典则距离平方 = pred$projected[j, ],
    LDA分值 = pred$lda_score[j, ], LDA后验 = pred$post$lda[j, ],
    QDA分值 = pred$qda_score[j, ], QDA后验 = pred$post$qda[j, ],
    QDA广义距离平方 = -2 * pred$qda_score[j, ], row.names = NULL)
  q <- fit$priors[[if (is.numeric(cfg$prior)) "custom" else cfg$prior]]
  case$先验 <- q
  case$合并对数密度 <- -(ncol(fit$sc$W)*log(2*pi) + .da_logdet(fit$sc$pooled) + case$合并距离平方)/2
  case$各组对数密度 <- case$QDA分值 - log(q) - ncol(fit$sc$W)*log(2*pi)/2
  if (length(groups) == 2L) {
    case$LDA条件损失 <- rev(case$LDA后验) * c(cfg$fn_cost, cfg$fp_cost)
    case$QDA条件损失 <- rev(case$QDA后验) * c(cfg$fn_cost, cfg$fp_cost)
  }
  blocks <- list(合并距离平方 = pred$pooled, 各组距离平方 = pred$separate,
    典则距离平方 = pred$projected, LDA得分 = pred$lda_score, LDA后验 = pred$post$lda,
    QDA得分 = pred$qda_score, QDA后验 = pred$post$qda)
  for (nm in names(blocks)) colnames(blocks[[nm]]) <- paste0(nm, "_", groups)
  values <- data.frame(d$info[index, ], do.call(cbind, blocks), check.names = FALSE)
  if (length(groups) == 2L) values$合并距离差半值 <- (pred$pooled[, 1] - pred$pooled[, 2])/2
  list(table = table, classes = all_classes, values = values, case = case, case_ix = case_ix)
}

.da_selection_tables <- function(sc, selected) {
  single <- .da_partial(sc, NULL, colnames(sc$W))
  single$是否入选 <- single$指标 %in% selected$vars
  list(单指标组间检验 = single, 逐步进出记录 = selected$steps,
       各轮入选候选检验 = selected$examined, 最终模型剔除检验 = selected$final)
}

## 用同一训练/考核划分比较预先给定的模型与筛选后模型。课堂的固定指标留一法
## 用完整训练集确定指标清单；嵌套留一时，不把首个入选指标当成预先指定的变量。
.da_compare_sets <- function(d, cfg, selected, evaluation) {
  if (cfg$selection == "all") return(NULL)
  if (!all(cfg$compare_vars %in% cfg$vars)) stop("对照指标必须全部来自候选指标列表。")
  candidates <- list(全部候选 = cfg$vars)
  if (!cfg$nested && length(selected) > 1 && !length(cfg$keep)) candidates$首项 <- selected[1]
  if (length(cfg$compare_vars)) candidates$指定对照 <- cfg$compare_vars
  prior <- if (is.numeric(cfg$prior)) "custom" else cfg$prior
  key <- paste0("lda_", prior)
  selected_rates <- evaluation$summary[evaluation$summary$方法 == .da_labels(key), ]
  cols <- intersect(c("考核", "已判", "错判", "错判率", "漏判", "误报", "失败"), names(selected_rates))
  output <- list(data.frame(方案 = "筛选后", 指标 = paste(selected, collapse = "、"), selected_rates[, cols]))
  cfg$nested <- FALSE
  for (label in names(candidates)) {
    vars <- candidates[[label]]
    if (setequal(vars, selected)) next
    x <- d$x[, vars, drop = FALSE]
    y <- d$y[d$train]
    rows <- selected_rates[, cols]
    rows[, -1] <- NA
    rows$失败 <- selected_rates$样本
    if (.da_invertible(.da_scatter(x[d$train, , drop = FALSE], y)$pooled)) {
      fit <- .da_fit(x[d$train, , drop = FALSE], y, cfg)
      pred <- .da_predict(fit, x[d$good, , drop = FALSE], cfg)
      train <- pred$choice[match(d$train, d$good), key, drop = FALSE]
      rows <- .da_evaluate(train, y, "回代", cfg)$summary[, cols]
      check <- .da_validate(d, fit, pred, cfg)
      if (length(check)) {
        val <- .da_evaluate(check$choice[, key, drop = FALSE], d$y[check$index], check$label, cfg)
        rows <- rbind(rows, val$summary[, cols])
      }
    }
    output[[label]] <- data.frame(方案 = label, 指标 = paste(vars, collapse = "、"), rows)
  }
  do.call(rbind, output)
}

.da_tables <- function(d, fit, pred, cases, evaluation, cfg) {
  sc <- fit$sc
  x <- d$x[d$train, colnames(sc$W), drop = FALSE]
  y <- d$y[d$train]
  determinants <- vapply(sc$covariance, .da_logdet, numeric(1))
  determinants[!fit$valid] <- NA_real_
  groups <- data.frame(分组 = sc$groups, 训练数 = sc$counts, 样本构成 = fit$priors$sample,
    使用先验 = fit$priors[[if (is.numeric(cfg$prior)) "custom" else cfg$prior]],
    可逆 = unname(fit$valid), 对数行列式 = determinants,
    sc$means, row.names = NULL, check.names = FALSE)
  covariances <- stats::setNames(sc$covariance, paste0("组_", sc$groups))
  moments <- c(list(合并协方差 = sc$pooled), covariances, list(组内W = sc$W, 组间B = sc$B, 总离差T = sc$T))
  unknown <- cases$table$用途 == "待判"
  list(各法考核 = evaluation$summary, 实际与判定交叉表 = evaluation$details,
       组重心与先验 = groups, 协方差齐性 = .da_box(sc, all(fit$valid)),
       均值向量检验 = .da_manova(x, y, sc), 重心间距离检验 = .da_pairs(fit),
       指定个案复算 = cases$case, 待判样品结果 = if (any(unknown)) cases$table[unknown, ],
       个案判别 = cases$table, 各法个案归类 = cases$classes, 距离及后验明细 = cases$values,
       组内分布诊断 = .da_diagnostics(x, y, sc), 协方差与离差矩阵 = .da_matrix_rows(moments))
}

.da_formula <- function(b, vars) {
  signs <- ifelse(b >= 0, "+", "−")
  paste(sprintf("%s %.5g × %s", signs, abs(b), vars), collapse = " ")
}

# 用原始编码索引，解读时优先采用数据字典中的组名。
.da_group_labels <- function(groups, value_labels = NULL) {
  labels <- groups
  translated <- names(value_labels)[match(groups, as.character(value_labels))]
  if (length(translated) && !anyNA(translated) && all(nzchar(translated)) && !anyDuplicated(translated)) {
    labels <- translated
  }
  suffix <- ifelse(grepl("[组类]$", labels), "", ifelse(grepl("[A-Za-z0-9]$", labels), " 组", "组"))
  display <- paste0(labels, suffix)
  if (anyDuplicated(display)) display <- labels
  stats::setNames(display, groups)
}

# 待判数较少时逐条写结论，较多时按判别结果汇总。
.da_pending_text <- function(references, decisions, labels, subject, unresolved = "因模型无法估计而暂不归类") {
  chosen <- labels[decisions]
  result <- paste0("判为", ifelse(is.na(chosen), "", .space_before_label(chosen)))
  result[decisions %in% "暂不归类"] <- "位于判别边界上，暂不归类"
  result[is.na(decisions)] <- unresolved
  if (length(decisions) <= 5L) return(paste0(references, result, "。", collapse = ""))
  counts <- table(result)
  detail <- paste0(exam_count(as.numeric(counts), subject, full = FALSE), names(counts), collapse = "，")
  paste0("在待判的 ", exam_count(length(decisions), subject), "中，", detail, "。")
}

.da_method_title <- function(method) {
  switch(method, lda = "线性判别（LDA）", qda = "二次判别（QDA）",
         fisher = " Fisher 判别", pooled = "合并距离判别", separate = "分组距离判别")
}

.da_report_design <- function(fit, cfg, tables, group, vars) {
  sc <- fit$sc
  display <- cfg$group_labels
  freq <- paste(display, exam_count(sc$counts, cfg$subject, full = FALSE), collapse = "，")
  section <- sprintf("按 %s 分组，训练集共 %s（%s），用 %d 项指标进行%s。",
                     group, exam_count(sc$n, cfg$subject), freq, ncol(sc$W), .da_method_title(cfg$method))
  counts <- table(tables$个案判别$用途)
  others <- character()
  for (type in intersect(c("考核", "待判", "缺失或非有限"), names(counts))) {
    purpose <- switch(type, 考核 = "用于考核", 待判 = "待判", "因指标缺失或含非有限值被排除")
    others <- c(others, paste0(exam_count(counts[[type]], cfg$subject), purpose))
  }
  if (length(others)) section <- paste0(section, "另有 ", paste(others, collapse = "，"), "。")
  if (length(cfg$transform_vars)) {
    section <- paste0(section, "对 ", paste(cfg$transform_vars, collapse = "、"), " 作 ",
                      if (cfg$power == 0) "自然对数" else paste0("幂为 ", cfg$power, " 的 Box-Cox"),
                      "变换，以下系数均对应变换后的指标。")
  }
  if (cfg$selection != "all") {
    rule <- if (cfg$selection == "stepwise") paste0("，剔除阈值 F < ", cfg$f_out) else "，只进不出"
    selection <- sprintf("按偏 F 检验逐项考察引入指标后 Wilks Λ 的下降幅度（进入阈值 F > %g%s），从 %d 项候选指标中保留 %d 项，即 %s。",
      cfg$f_in, rule, length(vars), ncol(sc$W), paste(colnames(sc$W), collapse = "、"))
    if (length(cfg$keep)) selection <- paste0(selection, "按题意强制保留 ", paste(cfg$keep, collapse = "、"), "。")
    single <- tables$单指标组间检验
    omitted <- single$指标[which(!single$是否入选 & single$P值 < cfg$alpha)]
    if (length(omitted)) selection <- paste0(selection, paste(omitted, collapse = "、"),
      " 虽然单独检验存在组间差异，但在控制已入选指标后未达到继续引入的标准。")
    section <- c(section, selection)
  }
  test <- tables$均值向量检验
  test_note <- if (!is.finite(test$P值)) "无法检验组间均值差异" else if (test$P值 >= cfg$alpha) {
    "组间均值差异未达显著水平"
  } else if (sc$k == 2L) "两组均值差异显著" else "至少有两组的均值差异显著"
  means <- sprintf("%s结果显示 Wilks Λ = %.4f，F(%g, %g) = %.3f，%s，%s。",
    test$检验, test$Wilks_Λ, test$分子自由度, test$分母自由度, test$F值, p_phrase(test$P值), test_note)
  if (sc$k > 2) {
    pairs <- tables$重心间距离检验
    closest <- pairs[which.min(pairs$合并马氏距离平方), ]
    g1 <- display[closest$组一]
    g2 <- display[closest$组二]
    sp1 <- if (grepl("[A-Za-z0-9]$", g1)) " " else ""
    sp2 <- if (grepl("[A-Za-z0-9]$", g2)) " " else ""
    means <- paste0(means, sprintf("按合并协方差计算，%s%s与%s%s的重心最接近，马氏距离平方为 %.3f。",
      g1, sp1, .space_before_label(g2), sp2, closest$合并马氏距离平方))
  }
  box <- tables$协方差齐性
  if (!all(fit$valid)) {
    note <- paste0(paste(display[!fit$valid], collapse = "、"),
      " 的组内协方差矩阵不可逆，因此 Box M 检验、分组马氏距离及 QDA 均无法估计。")
  } else if (is.na(box$P值)) {
    note <- "各组样本量不足以满足 Box M 检验的卡方近似条件，协方差齐性未能判定。"
  } else {
    note <- sprintf("Box M 检验的近似 χ² = %.4f，自由度为 %d，%s（检验水准 α = %g）。",
      box$近似卡方, box$自由度, p_phrase(box$P值), cfg$alpha)
    note <- paste0(note, if (box$P值 < cfg$alpha)
      "各组协方差矩阵存在显著差异，二次判别（QDA）可刻画各组不同的离散程度和相关结构。" else
      "未见各组协方差矩阵存在显著差异，采用合并协方差阵较为合理。")
    parameters <- ncol(sc$W) * (ncol(sc$W) + 1)/2
    note <- paste0(note, sprintf("另外，QDA 每组需单独估计 %d 个协方差参数，当前样本量最小的一组有 %s。",
                                parameters, exam_count(min(sc$counts), cfg$subject)))
  }
  c(section, means, note)
}

.da_report_rules <- function(fit, cfg, tables) {
  sc <- fit$sc
  f <- fit$fisher
  display <- cfg$group_labels
  distance <- "距离判别法按到各组重心的马氏距离平方最小原则归类。若各组分别使用自己的协方差矩阵，散布更宽的组对应更小的标准化距离，因而更容易占优。"
  if (sc$k == 2) {
    w <- tables$两组距离差函数
    distance <- paste0(distance, sprintf("使用合并协方差时，令 W 为到第一组与第二组马氏距离平方之差的一半，即 W = %.5g %s。当 W < 0 时判为%s，W > 0 时判为%s，W = 0 时暂不归类。",
      w$常数, .da_formula(unlist(w[-1]), colnames(sc$W)), .space_before_label(display[1]), .space_before_label(display[2])))
  }
  fisher <- "各组重心完全相同，无法构造有效的典则判别轴。"
  if (length(f)) {
    power <- tables$典则判别力与序贯检验
    strongest <- which.max(abs(f$e[, 1] * sqrt(diag(sc$pooled))))
    fisher <- sprintf("Fisher 判别求得 %d 条非零典则判别轴，第一轴的特征根（组间与组内离差之比）为 %.4f，贡献了 %.2f%% 的判别信息。按组内标准化系数绝对值排序，对第一轴贡献最大的指标是 %s。未中心化的第一轴得分为 LD1 = %s，中心化后为 LD1 %s %.5g。",
      ncol(f$e), f$roots[1], 100*power$判别贡献率[1], colnames(sc$W)[strongest],
      sub("^\\+ ", "", .da_formula(f$e[, 1], colnames(sc$W))),
      if (f$centre[1] < 0) "+" else "−", abs(f$centre[1]))
    if (sc$k == 2) {
      cut <- switch(cfg$fisher_cut, midpoint = "两组重心中点", weighted = "样本量加权重心", custom = "自定义界值")
      fisher <- paste0(fisher, sprintf("两组在第一轴上的原始得分重心分别为 %.4f 和 %.4f，按%s %.4f 分界，低于界值判为%s，高于界值判为%s。",
        f$centres[1, 1], f$centres[2, 1], cut, f$cut, .space_before_label(display[1]), .space_before_label(display[2])))
    } else {
      fisher <- paste0(fisher, sprintf("各典则轴的合并组内方差已归一为 1，按前 %d 轴投影点到各组重心的欧氏距离最近原则归类，保留了 %.2f%% 的判别信息。",
        f$axes, 100*power$累计贡献率[f$axes]))
    }
  }
  prior <- paste(sprintf("%s %.4g", display, tables$组重心与先验$使用先验), collapse = "，")
  source <- if (identical(cfg$prior, "sample")) "以训练集中各组的比例作为先验概率，即" else "采用指定的先验概率，即"
  bayes <- paste0("正态 Bayes 判别", source, .space_before_label(prior),
    "。其中 LDA 假定各组共用同一协方差矩阵，QDA 则分别估计各组协方差矩阵，并在判别得分中减去各组协方差矩阵对数行列式的一半，以反映各组散布范围的差异。")
  if (sc$k == 2) {
    bayes <- paste0(bayes, sprintf("以%s为阳性组，漏判与误报代价分别为 %g 和 %g，当阳性后验概率大于 %.5g 时判为阳性，恰好等于界值时暂不归类。",
      .space_before_label(display[2]), cfg$fn_cost, cfg$fp_cost, cfg$fp_cost/(cfg$fn_cost + cfg$fp_cost)))
  } else bayes <- paste0(bayes, "将对象归入后验概率最大的组，若最高概率并列则暂不归类。")
  c(distance, fisher, bayes)
}

.da_report_case <- function(cases, cfg, concise = FALSE) {
  row <- cases$table[cases$case_ix, ]
  reference <- cfg$references[cases$case_ix]
  if (is.na(row$判定)) return(paste0("由于所选判别函数无法估计，", reference, "暂不归类。"))
  values <- cases$case
  score <- switch(cfg$method, pooled = values$合并距离平方, separate = values$各组距离平方,
                  fisher = values$典则距离平方, lda = values$LDA后验, qda = values$QDA后验)
  bayes <- cfg$method %in% c("lda", "qda")
  if (cfg$method == "fisher" && nrow(values) == 2L) {
    detail <- sprintf("%s的第一典则得分为 %.5g", reference, row$LD1)
  } else {
    quantities <- paste(sprintf("%.5g", score), collapse = "、")
    groups <- paste(cfg$group_labels, collapse = if (length(score) == 2L) "和" else "、")
    if (length(score) == 2L && grepl("^[A-Za-z0-9]", cfg$group_labels[2])) {
      groups <- paste0(cfg$group_labels[1], "和 ", cfg$group_labels[2])
    }
    if (bayes) {
      detail <- sprintf("%s属于%s的后验概率分别为 %s", reference, .space_before_label(groups), quantities)
    } else {
      distance <- if (cfg$method == "fisher") "投影距离" else "马氏距离"
      detail <- sprintf("%s到%s重心的%s平方分别为 %s", reference, .space_before_label(groups), distance, quantities)
    }
  }
  result <- if (row$判定 == "暂不归类") "恰好位于判别边界上，暂不归类" else
    paste0("判为", .space_before_label(cfg$group_labels[row$判定]))
  note <- paste0(detail, "，", result, "。")
  if (bayes && !concise) {
    if (nrow(values) == 2) {
      margin <- abs(score[2] - cfg$fp_cost/(cfg$fn_cost + cfg$fp_cost))
      note <- paste0(note, sprintf("其阳性后验概率距离判别界值相差 %.2f 个百分点。", margin*100))
    } else {
      margin <- -diff(sort(score, decreasing = TRUE)[1:2])
      note <- paste0(note, sprintf("最高与次高后验概率相差 %.2f 个百分点。", margin*100))
    }
  }
  note
}

# 二组判别的探索性界值对照。只用训练集，相同分数不可拆开。
# 候选判界取相邻不同分数的中点。各组错误率按该组样本数计算。
.da_cut_comparison <- function(prob, y, cfg) {
  if (any(!is.finite(prob)) || length(unique(prob)) < 2L) return(NULL)
  idx <- order(prob)
  sorted <- prob[idx]
  positive <- as.integer(y[idx]) == 2L
  left <- which(diff(sorted) > 0)
  mid <- sorted[left] + (sorted[left + 1L] - sorted[left]) / 2
  # 极端后验可能只差一个浮点单位，这时中点本身会落在某个观测上。
  valid <- mid > sorted[left] & mid < sorted[left + 1L]
  if (!any(valid)) return(NULL)
  left <- left[valid]
  fn <- cumsum(positive)[left]
  fp <- sum(!positive) - cumsum(!positive)[left]
  fnr <- fn / sum(positive)
  fpr <- fp / sum(!positive)
  loss <- (cfg$fn_cost * fn + cfg$fp_cost * fp) / length(y)
  worst <- pmax(fnr, fpr)
  data.frame(阳性后验界值 = mid[valid], 漏判 = fn, 误报 = fp, 漏判率 = fnr, 误报率 = fpr,
             平均损失 = loss, 最大组内错判率 = worst, 最小平均损失 = loss == min(loss),
             最小最大错判率 = worst == min(worst))
}

.da_rate_sentence <- function(summary, subject = "记录") {
  count <- function(n) exam_count(n, subject, full = FALSE)
  if (summary$已判) {
    text <- sprintf("%s错判 %d/%d（%.2f%%），正确率 %.2f%%", summary$考核, summary$错判, summary$已判,
                    100*summary$错判率, 100*summary$正确率)
    if (!is.null(summary$漏判) && summary$错判) {
      text <- paste0(text, "，其中漏判 ", count(summary$漏判), "、误报 ", count(summary$误报))
    }
  } else text <- paste0(summary$考核, "时均未归类，无法计算错判率")
  excluded <- c(if (summary$未判) paste0(count(summary$未判), "位于判别边界上"),
                if (summary$失败) paste0(count(summary$失败), "无法估计"))
  if (length(excluded)) {
    text <- paste0(text, "。", paste(excluded, collapse = "，"), if (summary$已判) "，不计入错判率的分母")
  }
  paste0(text, "。")
}

.da_report_validation <- function(tables, cfg, validation) {
  summary <- tables$各法考核
  main <- summary[summary$方法 == .da_labels(cfg$primary), ]
  count <- function(n) exam_count(n, cfg$subject, full = FALSE)
  note <- paste(vapply(seq_len(nrow(main)), function(i) .da_rate_sentence(main[i, ], cfg$subject), character(1)), collapse = "")
  note <- paste0(note, if (is.null(validation)) "回代错判率反映判别函数在建模训练集上的拟合表现。" else
    switch(cfg$validation,
      loo = if (cfg$nested) {
        if (identical(cfg$prior, "sample")) "留一交叉验证时每折均重新筛选指标并拟合模型，样本先验随训练折同步更新。" else
          "留一交叉验证时每折均重新筛选指标并拟合模型，指定先验保持不变。"
      } else if (cfg$selection == "all") {
        "留一法固定先验概率，每次留出 1 条记录，用其余数据重新拟合判别函数并对其进行预测。"
      } else "留一法沿用完整训练集选出的指标与先验，每次留出 1 条记录重新拟合判别函数。",
      split = sprintf("按随机种子 %d 抽取 %.1f%% 的已知样本作为训练集，其余作为独立考核集。", cfg$seed, 100*cfg$train_fraction),
      external = "先在训练集上筛选指标并估计参数，再在外部考核集上检验判别效果。"))
  if (!is.null(validation) && all(main$覆盖率 == 1)) {
    diff <- 100 * (main$错判率[2] - main$错判率[1])
    note <- paste0(note, if (diff == 0) "本次考核错判率与回代错判率相同。" else
      sprintf("考核错判率较回代%s %.2f 个百分点。", if (diff > 0) "高" else "低", abs(diff)))
  }
  comparison_sets <- tables$不同指标组合LDA
  if (length(comparison_sets)) {
    rows <- if (is.null(validation)) comparison_sets$考核 == "回代" else comparison_sets$考核 != "回代"
    subset <- comparison_sets[rows, ]
    plan_name <- ifelse(subset$方案 == "首项", "仅用首项入选指标", subset$方案)
    snippets <- ifelse(is.na(subset$错判率), paste0(plan_name, "方案未能估计"),
      sprintf("%s方案%s错判 %d/%d", plan_name, subset$考核, subset$错判, subset$已判))
    note <- c(note, paste0("在同一批数据上比较不同指标组合的 LDA 错判率，", paste(snippets, collapse = "，"), "。"))
  }
  section <- summary[summary$考核 == utils::tail(summary$考核, 1), ]
  prior <- if (is.numeric(cfg$prior)) "custom" else cfg$prior
  pair <- section[match(.da_labels(paste0(c("lda_", "qda_"), prior)), section$方法), ]
  if (any(pair$已判 < pair$样本)) return(c(note, "部分记录未能归类，LDA 与 QDA 分别按各自已判总数计算错判率。"))
  comparison <- sprintf("采用相同先验时，LDA 与 QDA 的%s错判率分别为 %.2f%% 和 %.2f%%。",
    pair$考核[1], 100*pair$错判率[1], 100*pair$错判率[2])
  if (pair$错判[1] == pair$错判[2]) comparison <- paste0(comparison, "两法错判数相同，但 LDA 需估计的参数更少。")
  if (!is.null(pair$漏判)) {
    q <- section[match(.da_labels(c("qda_sample", "qda_equal")), section$方法), ]
    missed <- if (pair$漏判[1] == pair$漏判[2]) {
      paste0("两法均漏判 ", count(pair$漏判[1]), "。")
    } else sprintf("LDA 漏判 %s，QDA 漏判 %s。", count(pair$漏判[1]), count(pair$漏判[2]))
    comparison <- paste0(comparison, missed)
    if (all(q$已判 == q$样本) && diff(range(tables$组重心与先验$样本构成)) > 0) {
      change <- if (q$漏判[1] == q$漏判[2] && q$误报[1] == q$误报[2]) {
        sprintf("QDA 采用样本先验与等先验时两类错误数相同，均漏判 %s、误报 %s。", count(q$漏判[1]), count(q$误报[1]))
      } else sprintf("QDA 采用样本先验时漏判 %s、误报 %s，改用等先验后漏判 %s、误报 %s。",
                     count(q$漏判[1]), count(q$误报[1]), count(q$漏判[2]), count(q$误报[2]))
      comparison <- paste0(comparison, change)
    }
  }
  c(note, comparison)
}

# 手抄稿使用已拟合的主规则、考核表和个案判定，不重新拟合或筛选。
.da_brief_rule <- function(fit, cfg, tables, groups) {
  method <- cfg$method
  if (method %in% c("separate", "qda") && !all(fit$valid)) return(NULL)
  if (method %in% c("lda", "qda")) {
    prior <- if (is.numeric(cfg$prior)) "自定义先验" else if (cfg$prior == "sample") "样本先验" else "等先验"
    prob <- paste(sprintf("%.4g", tables$组重心与先验$使用先验), collapse = "、")
    rule <- if (length(groups) == 2L) {
      cost_note <- if (cfg$fn_cost == cfg$fp_cost) "漏判与误报代价相等" else
        sprintf("漏判与误报代价分别为 %g 和 %g", cfg$fn_cost, cfg$fp_cost)
      sprintf("%s，%s的后验概率超过 %.5g 时判入该组。",
              cost_note, groups[2], cfg$fp_cost / (cfg$fp_cost + cfg$fn_cost))
    } else "按最大后验概率归类。"
    priors <- tables$组重心与先验$使用先验
    setting <- if (diff(range(priors)) < 1e-10) sprintf("各组先验概率均为 %.4g", priors[1]) else paste0(prior, "依次为 ", prob)
    return(paste0(setting, "，", rule))
  }
  if (method != "fisher") {
    covariance <- if (method == "pooled") "合并" else "各组的"
    return(paste0("用", covariance, "协方差矩阵计算马氏距离，判入距离最小的组。"))
  }
  f <- fit$fisher
  if (!length(f)) return("各组重心相同，无有效典则轴，无法用 Fisher 法归类。")
  if (length(groups) == 2L) {
    return(sprintf("两组在第一典则轴上的原始得分重心为 %.4g、%.4g，得分低于 %.5g 判入%s，高于该值判入%s。",
                   f$centres[1, 1], f$centres[2, 1], f$cut, .space_before_label(groups[1]), .space_before_label(groups[2])))
  }
  power <- tables$典则判别力与序贯检验
  sprintf("前 %d 条典则轴累计贡献率为 %.2f%%，按投影后欧氏距离最近的组重心归类。",
          f$axes, 100 * power$累计贡献率[f$axes])
}

.da_brief_performance <- function(main, groups, tables, cfg, display) {
  count <- function(n) exam_count(n, cfg$subject, full = FALSE)
  rates <- character(nrow(main))
  for (i in seq_len(nrow(main))) {
    row <- main[i, ]
    label <- row$考核
    if (label == "留一" && cfg$selection != "all") label <- "固定入选指标后留一"
    result <- c(if (row$已判) sprintf("错判 %d/%d（%.2f%%）", row$错判, row$已判, 100 * row$错判率),
                if (row$未判) paste0(count(row$未判), "位于判别边界上，暂不归类"),
                if (row$失败) paste0(count(row$失败), "无法估计"))
    rates[i] <- paste0(label, if (!row$已判) "时有 ", paste(result, collapse = "，"))
  }
  text <- paste0(paste(rates, collapse = "，"), "。")
  if (!row$错判) return(text)
  if (length(groups) == 2L) {
    directions <- c(if (row$漏判) paste0(display[2], "误判为 ", display[1], "的有 ", count(row$漏判)),
                    if (row$误报) paste0(display[1], "误判为 ", display[2], "的有 ", count(row$误报)))
    return(paste0(text, row$考核, "时，", paste(directions, collapse = "，"), "。"))
  }
  cross <- tables$实际与判定交叉表
  cm <- as.matrix(cross[cross$方法 == row$方法 & cross$考核 == row$考核, paste0("判为_", groups)])
  diag(cm) <- 0
  index <- arrayInd(which.max(cm), dim(cm))
  paste0(text, sprintf("%s时，最常见的错误是把 %s 判为 %s（%s）。", row$考核,
                       display[index[1]], display[index[2]], count(cm[index])))
}

.da_brief <- function(fit, cfg, tables, main, cases, derived) {
  sc <- fit$sc
  groups <- sc$groups
  display <- cfg$group_labels
  freq <- paste(display, exam_count(sc$counts, cfg$subject, full = FALSE), collapse = "，")
  method <- .da_method_title(cfg$method)
  indicators <- paste0("用 ", ncol(sc$W), " 项指标")
  if (cfg$selection != "all") {
    keep <- paste(colnames(sc$W), collapse = "、")
    chosen <- if (nchar(keep) <= 32L) keep else paste0(ncol(sc$W), " 项指标")
    indicators <- paste0("用", if (cfg$selection == "forward") "向前法" else "逐步法", "选出 ", chosen, "，")
  }
  transform <- if (length(cfg$transform_vars)) {
    paste0("对 ", paste(cfg$transform_vars, collapse = "、"), if (cfg$power == 0) " 取自然对数后，" else
      paste0(" 作 Box-Cox 变换（幂为 ", cfg$power, "）后，"))
  } else ""
  design <- sprintf("训练集共 %s（%s）。%s%s进行%s。", exam_count(sc$n, cfg$subject), freq, transform, indicators, method)
  test <- tables$均值向量检验
  box <- tables$协方差齐性
  means <- if (is.finite(test$P值)) {
    sprintf("%sF = %.3f，%s，组间均值差异%s。", if (ncol(sc$W) > 1) sprintf("Wilks Λ = %.4f，", test$Wilks_Λ) else "",
            test$F值, p_phrase(test$P值), if (test$P值 < cfg$alpha) "显著" else "未达显著水平")
  } else "组间均值检验无法计算。"
  covariance <- if (!all(fit$valid)) {
    paste0(paste(display[!fit$valid], collapse = "、"), "的协方差矩阵奇异，无法计算分组距离和 QDA。")
  } else if (is.finite(box$P值)) {
    sprintf("Box M 检验 χ² = %.3f，%s，%s。", box$近似卡方, p_phrase(box$P值),
            if (box$P值 < cfg$alpha) "协方差差异显著" else "未见协方差显著差异")
  } else "样本不足，无法用 Box M 近似检验协方差齐性。"

  brief <- c(样本与方法 = design, 组间检验 = paste0(means, covariance))
  single <- tables$单指标组间检验
  selected <- single[single$是否入选, ]
  best <- which.max(selected$偏F)
  if (length(best) && selected$偏F[best] > 0 && sc$k <= 5L) {
    item <- selected$指标[best]
    means <- paste(sprintf("%.4g", sc$means[, item]), collapse = "、")
    detail <- if (nrow(selected) > 1L) sprintf(" 的单项 F 值最大（%.2f），", selected$偏F[best]) else " 的"
    brief["各组特征"] <- paste0(item, detail, "各组均值依次为 ", means, "。")
  }
  rule <- .da_brief_rule(fit, cfg, tables, display)
  if (length(rule)) brief["判别规则"] <- rule
  brief[if (derived) "分组复现程度" else "判别效果"] <- .da_brief_performance(main, groups, tables, cfg, display)
  pending <- tables$待判样品结果
  selected_pending <- cases$table$用途[cases$case_ix] == "待判"
  if (NROW(pending) == 1L && selected_pending) {
    brief["待判结果"] <- .da_report_case(cases, cfg, concise = TRUE)
  } else {
    if (NROW(pending)) {
      references <- cfg$references[cases$table$用途 == "待判"]
      brief["待判结果"] <- .da_pending_text(references, pending$判定, display, cfg$subject)
    }
    if (cfg$case > 0) brief["指定个案"] <- .da_report_case(cases, cfg, concise = TRUE)
  }
  brief
}

.da_projection_plot <- function(fit, d, colours, display) {
  x <- d$x[d$train, colnames(fit$sc$W), drop = FALSE]
  direction <- fit$fisher$e[, 1]
  direction <- direction / sqrt(sum(direction^2))
  origin <- colMeans(x)
  centred <- sweep(x, 2L, origin)
  feet <- sweep((centred %*% direction) %*% t(direction), 2L, origin, "+")
  colour <- colours[as.integer(d$y[d$train])]
  exam_plot(function() {
    graphics::par(mar = c(4.3, 4.5, 3, 1), bty = "l")
    graphics::plot(x[, 1], x[, 2], xlab = colnames(x)[1], ylab = colnames(x)[2],
      xlim = range(x[, 1], feet[, 1]), ylim = range(x[, 2], feet[, 2]), asp = 1,
      type = "n", main = "原始指标在第一典则轴上的投影")
    limits <- range(drop(centred %*% direction))
    endpoints <- sweep(outer(limits, direction), 2L, origin, "+")
    graphics::lines(endpoints, lwd = 1.5, col = .toolkit_palette$grey)
    graphics::segments(x[, 1], x[, 2], feet[, 1], feet[, 2], col = grDevices::adjustcolor(colour, .24))
    graphics::points(feet, pch = 16, col = colour, cex = .45)
    graphics::points(x, col = colour, cex = .7)
    graphics::legend("topright", display, col = colours, pch = 1, bty = "n", horiz = TRUE)
  }, hint = "空心点是原始观测，实心点是投影。沿典则轴看两组投影的重叠程度。")
}

# 按考核方式保留主规则的计数。各面板共用列顺序，未判和失败只在出现时显示。
.da_confusion_plot <- function(details, method, display) {
  main <- details[details$方法 == method, , drop = FALSE]
  columns <- c(paste0("判为_", names(display)), if (any(main$未判 > 0)) "未判", if (any(main$失败 > 0)) "失败")
  evaluation <- factor(main$考核, levels = unique(main$考核))
  panels <- lapply(split(main, evaluation), function(rows) as.matrix(rows[columns]))
  .classification_matrix_plot(panels, display, method)
}

# 横纵轴显示同一组短名。长标签保留编号，避免共同前缀掩盖组别差异。
.classification_labels <- function(display, width, cex) {
  labels <- gsub("[[:space:]]+", " ", unname(display))
  long <- graphics::strwidth(labels, cex = cex) > width
  for (i in which(long)) {
    prefix <- paste0(i, "·")
    value <- strtrim(labels[i], 60L)
    while (nzchar(value) && graphics::strwidth(paste0(prefix, value, "…"), cex = cex) > width) {
      value <- substr(value, 1L, nchar(value) - 1L)
    }
    labels[i] <- if (nzchar(value)) paste0(prefix, value, "…") else as.character(i)
  }
  labels
}

# 每行的比例以真实组总数为分母。标题的错判率与统计表一致，仅以成功归类的记录为分母。
.draw_classification_matrix <- function(counts, display, evaluation) {
  palette <- .toolkit_palette
  k <- nrow(counts)
  columns <- ncol(counts)
  assigned <- sum(counts[, seq_len(k)])
  wrong <- assigned - sum(diag(counts))
  status <- if (assigned) sprintf("错判 %d/%d（%.2f%%）", wrong, assigned, 100 * wrong / assigned) else "均未归类"

  graphics::plot.new()
  graphics::plot.window(xlim = c(-1.15, columns), ylim = c(0, k + 1.2), xaxs = "i", yaxs = "i")
  cell <- min(graphics::par("pin") / c(columns + 1.15, k + 1.2))
  scale <- min(1, cell / .56)
  labels <- .classification_labels(display, .94, .9 * scale)
  headings <- c(labels, colnames(counts)[seq_len(columns) > k])
  title <- paste(evaluation, status, sep = "   ·   ")
  graphics::text((columns - 1.15) / 2, k + .85, title, font = 2,
                 cex = min(1.15, (columns + 1) / graphics::strwidth(title, font = 2)))
  graphics::text(-.58, k + .3, "实际＼判为", col = palette$grey, cex = .8 * scale)
  graphics::text(seq_len(columns) - .5, k + .3, headings, cex = .9 * scale)
  centres <- k - seq_len(k) + .5
  totals <- rowSums(counts)
  graphics::text(-.58, centres + .12, labels, cex = .9 * scale)
  graphics::text(-.58, centres - .14, paste0("n = ", totals), cex = .8 * scale, col = palette$grey)

  share <- counts / totals
  colour <- ifelse(col(counts) > k, palette$grey,
                   ifelse(row(counts) == col(counts), palette$teal, palette$red))
  strength <- ifelse(counts > 0, .15 + .8 * share, .045)
  fills <- grDevices::rgb(t(grDevices::col2rgb(colour)), alpha = 255 * strength, maxColorValue = 255)
  ink <- ifelse(counts > 0, colour, palette$grey)
  ink[strength > .23] <- "black"
  ink[strength > .75] <- "white"
  x <- col(counts) - .5
  y <- k - row(counts) + .5
  graphics::rect(x - .49, y - .49, x + .49, y + .49, col = fills, border = NA)
  graphics::text(x, y + .12, counts, col = ink, font = 2, cex = 1.22 * scale)
  percentages <- ifelse(is.finite(share), sprintf("%.1f%%", 100 * share), "—")
  graphics::text(x, y - .15, percentages, col = ink, cex = .84 * scale)
}

# 有未归类记录时说明分母，其余情况以最后一项考核中数量最多的错判方向为例。
.classification_matrix_hint <- function(panels, display, method) {
  evaluation <- names(panels)[length(panels)]
  counts <- panels[[evaluation]]
  guide <- paste0("按行看", .space_before_label(method), "的结果，绿格表示判对，红格表示错判，百分比按各行总数计算。")
  if (ncol(counts) > nrow(counts)) {
    return(paste0(guide, "灰格是未归类的记录，计算错判率时不计入分母。"))
  }
  wrong <- counts
  diag(wrong) <- 0
  if (!any(wrong > 0)) return(paste0(guide, evaluation, "考核中，", sum(counts), " 条记录全部判对。"))
  cell <- arrayInd(which.max(wrong), dim(wrong))
  actual <- cell[1]
  predicted <- cell[2]
  example <- sprintf("%s时，%s的 %d 条记录中有 %d 条被判为%s。",
                     evaluation, display[actual], sum(counts[actual, ]), counts[actual, predicted],
                     .space_before_label(display[predicted]))
  paste0(guide, example)
}

# 每个面板前 k 列按 display 的顺序对应判定组别，其余列为未归类原因。
.classification_matrix_plot <- function(panels, display, method) {
  k <- length(display)
  columns <- ncol(panels[[1L]])
  compare <- length(panels) > 1L
  stack <- compare && columns > 3L
  hint <- .classification_matrix_hint(panels, display, method)
  exam_plot(function() {
    layout <- if (stack) c(length(panels), 1L) else c(1L, length(panels))
    graphics::par(mfrow = layout, mar = c(.6, .6, .3, .6), bg = "white")
    for (label in names(panels)) .draw_classification_matrix(panels[[label]], display, label)
  }, width = if (compare && !stack) 9.4 else 7.6,
     height = if (stack) min(15, 3 + 1.25 * k) else max(3.8, min(9, 1.7 + .85 * k)), hint = hint)
}

.da_plots <- function(fit, pred, d, summary, display) {
  plots <- list()
  sc <- fit$sc
  f <- fit$fisher
  colours <- if (sc$k <= 4) unlist(.toolkit_palette[c("blue", "amber", "teal", "red")])[seq_len(sc$k)] else
    grDevices::hcl.colors(sc$k, "Dark 3")
  ix <- match(d$train, d$good)
  y <- as.integer(d$y[d$train])
  if (length(f)) {
    if (sc$k == 2L && nrow(f$e) == 2L) {
      plots$原指标投影 <- .da_projection_plot(fit, d, colours, display)
    }
    plots$典则得分与重心 <- exam_plot(function() {
      graphics::par(mar = c(4, 5, 3, 1), bty = "l")
      z <- pred$z[ix, , drop = FALSE]
      unknown <- which(d$info$用途[d$good] == "待判")
      if (f$axes == 1L) {
        graphics::plot(z[, 1], y, col = grDevices::adjustcolor(colours[y], .55), yaxt = "n",
          xlim = range(pred$z[, 1], f$cut), ylim = c(.6, sc$k + .5), xlab = "LD1（未中心化）", ylab = "",
          main = "训练集的典则得分与组重心", pch = 16)
        graphics::axis(2, at = seq_len(sc$k), labels = display, las = 1)
        graphics::points(f$centres[, 1], seq_len(sc$k), pch = 23, bg = colours, cex = 1.6)
        if (!is.null(f$cut)) graphics::abline(v = f$cut, lty = 2)
        if (length(unknown)) graphics::rug(pred$z[unknown, 1], side = 3, lwd = 2)
      } else {
        graphics::plot(z[, 1], z[, 2], xlab = "LD1", ylab = "LD2", main = "前两条典则轴与组重心",
          xlim = range(pred$z[, 1]), ylim = range(pred$z[, 2]), pch = 16, asp = 1,
          col = grDevices::adjustcolor(colours[y], .65))
        graphics::points(f$centres[, 1], f$centres[, 2], pch = 23, bg = colours, cex = 1.6)
        if (length(unknown) == 1) {
          graphics::segments(pred$z[unknown, 1], pred$z[unknown, 2], f$centres[, 1], f$centres[, 2],
                             lty = 2, col = colours)
        }
        if (length(unknown)) graphics::points(pred$z[unknown, 1], pred$z[unknown, 2], pch = 4, lwd = 2)
        graphics::legend("topright", legend = display, pch = 16, col = colours, bty = "n")
      }
    }, hint = "菱形表示各组的重心。比较组间距离和各组内部得分的分散程度，判断哪些组更容易区分。")
  }
  if (any(is.finite(summary$错判率))) {
    plots$错判率比较 <- exam_plot(function() {
      models <- unique(summary$方法)
      rates <- matrix(100 * summary$错判率, nrow = length(models))
      graphics::par(mar = c(4.2, 12, 3, 1), bty = "l", las = 1)
      limit <- max(1, max(rates, na.rm = TRUE) * 1.1)
      graphics::plot(NA, xlim = c(0, limit), ylim = c(.5, length(models) + 1.2), xlab = "错判率（占已判总数的百分比）",
                     ylab = "", yaxt = "n", main = "各判别方法的错判率")
      graphics::axis(2, at = seq_along(models), labels = models, tick = FALSE, cex.axis = .88)
      for (i in seq_len(ncol(rates))) {
        graphics::points(rates[, i], seq_along(models), pch = c(16, 1)[i],
                         col = c(.toolkit_palette$blue, .toolkit_palette$amber)[i], cex = c(1, 1.7)[i])
      }
      graphics::legend("topright", unique(summary$考核), pch = c(16, 1)[seq_len(ncol(rates))],
                       col = c(.toolkit_palette$blue, .toolkit_palette$amber)[seq_len(ncol(rates))], bty = "n", horiz = TRUE)
    }, hint = "同一种考核方式下，点越靠左，错判率越低。比较不同方法时也要看各自有多少条记录未能归类。")
  }
  plots
}

.da_check <- function(cfg) {
  if (cfg$selection != "all" && (!is.finite(cfg$f_in) || cfg$f_in < 0)) stop("进入 F 界值必须为非负数。")
  if (cfg$selection == "stepwise" && (!is.finite(cfg$f_out) || cfg$f_in < cfg$f_out || cfg$f_out < 0)) {
    stop("F 界值须满足进入值不小于剔除值，且均为非负数。")
  }
  if (!is.finite(cfg$alpha) || cfg$alpha <= 0 || cfg$alpha >= 1) stop("检验水准 α 必须严格在 0 与 1 之间。")
  if (any(!is.finite(c(cfg$fn_cost, cfg$fp_cost))) || min(cfg$fn_cost, cfg$fp_cost) <= 0) stop("漏判和误报代价必须为正数。")
  if (cfg$fisher_cut == "custom" && !is.finite(cfg$cut_value)) stop("请填写有效的 Fisher 原始得分界值。")
  if (!is.finite(cfg$axes) || cfg$axes < 0 || cfg$axes %% 1 != 0) stop("判别轴数应为非负整数。")
  if (!is.finite(cfg$case) || cfg$case < 0 || cfg$case %% 1 != 0) stop("复算个案行号应为非负整数。")
}

#' 对已知分组 group 的数值指标 vars 比较距离、Fisher 及正态 Bayes 判别。
#' id_col 用于标识原始记录。prior 可取 sample、equal 或各组正权重，group_order 指定顺序。
#' 二组中第二组为阳性，fn_cost、fp_cost 分别为漏判和误报损失。unknown 为额外待判编码。
#' new_cases 传数据框、矩阵或多行数值文本。外部考核集按 test_col == test_value 留出。
#' selection 取 all、stepwise 或 forward，nested 控制留一时是否重新选变量。
#' 返回 exam_res，含逐例结果、判别函数及诊断表，models$fit 保存训练参数。
run_da <- function(data, vars, id_col = NULL, group,
                   method = c("lda", "qda", "pooled", "separate", "fisher"), prior = "sample",
                   validation = c("loo", "split", "external", "none"),
                   train_fraction = .7, seed = 2024, test_col = NULL, test_value = "test",
                   selection = c("all", "stepwise", "forward"), f_in = 3.84, f_out = 2.71,
                   keep = NULL, compare_vars = NULL, nested = FALSE, unknown = NULL, new_cases = NULL, case = 0,
                   group_order = NULL, fn_cost = 1, fp_cost = 1,
                   fisher_cut = c("midpoint", "weighted", "custom"), cut_value = 0, axes = 0,
                   alpha = .05, transform_vars = NULL, power = 0) {
  method <- match.arg(method)
  validation <- match.arg(validation)
  selection <- match.arg(selection)
  fisher_cut <- match.arg(fisher_cut)
  arg_names <- setdiff(names(formals(run_da)), "data")
  cfg <- mget(arg_names, envir = environment())
  code <- mv_call_code("run_da", cfg)
  cfg$nested <- isTRUE(nested) && selection != "all"
  cfg$primary <- if (method %in% c("lda", "qda")) {
    paste0(method, "_", if (is.numeric(prior)) "custom" else prior)
  } else method
  .da_check(cfg)
  d <- .da_data(data, vars, id_col, group, cfg)
  y <- d$y[d$train]
  cfg$subject <- exam_subject(data)
  cfg$group_labels <- .da_group_labels(levels(y), attr(data, "exam_values")[[group]])
  cfg$references <- exam_ref(data, id_col)
  added <- nrow(d$info) - nrow(data)
  if (added > 0L) {
    cfg$references <- c(cfg$references, sprintf("新增的第 %d 条记录", seq_len(added)))
  }
  if (nlevels(y) > 2 && (fn_cost != 1 || fp_cost != 1)) stop("漏判和误报代价仅适用于两组判别。")
  full <- .da_scatter(d$x[d$train, , drop = FALSE], y)
  selected <- .da_select(full, cfg)
  sel_tables <- .da_selection_tables(full, selected)
  meta <- list(n = full$n, k = full$k, p = length(selected$vars), error = NA_real_,
               validation_error = NA_real_, vars = selected$vars, subject = cfg$subject,
               references = cfg$references, group_labels = cfg$group_labels,
               transform_vars = transform_vars, power = power)
  if (!length(selected$vars)) {
    single <- sel_tables$单指标组间检验
    best <- which.max(single$偏F)
    lead <- if (length(best)) sprintf("候选指标中 %s 的偏 F 值最大，为 %.3f（%s）。",
      single$指标[best], single$偏F[best], p_phrase(single$P值[best])) else "各候选指标的偏 F 值均无法估计。"
    meta$brief <- c(分析方法 = sprintf("训练集共 %s，分为 %d 组，按偏 F 筛选 %d 项指标。",
                                      exam_count(full$n, cfg$subject), full$k, length(vars)),
                    筛选结果 = paste0(lead, "无指标超过进入界值 ", f_in, "，因此未建立判别函数。"))
    note <- paste(meta$brief, collapse = "\n\n")
    return(new_exam_res("da", "判别分析 · 无指标入选", code, sel_tables, report_text = note, meta = meta))
  }

  x <- d$x[, selected$vars, drop = FALSE]
  fit <- .da_fit(x[d$train, , drop = FALSE], y, cfg)
  pred <- .da_predict(fit, x[d$good, , drop = FALSE], cfg)
  check <- .da_validate(d, fit, pred, cfg)
  evaluation <- .da_evaluate(pred$choice[match(d$train, d$good), , drop = FALSE], y, "回代", cfg)
  if (length(check)) {
    test <- .da_evaluate(check$choice, d$y[check$index], check$label, cfg)
    evaluation <- Map(rbind, evaluation, test)
  }
  rates <- evaluation$summary
  main <- rates[rates$方法 == .da_labels(cfg$primary), ]
  meta$error <- main$错判率[1]
  meta$validation_error <- main$错判率[2]
  cases <- .da_cases(d, fit, pred, check, cfg$primary, cfg)
  tables <- c(.da_tables(d, fit, pred, cases, evaluation, cfg), sel_tables,
              .da_fisher_tables(fit, pred, d), .da_coef_tables(fit, cfg))
  tables$不同指标组合LDA <- .da_compare_sets(d, cfg, selected$vars, evaluation)
  notes <- c(.da_report_design(fit, cfg, tables, group, vars), .da_report_rules(fit, cfg, tables),
             .da_report_case(cases, cfg), .da_report_validation(tables, cfg, check))
  if (full$k == 2L && method %in% c("lda", "qda")) {
    probability <- pred$post[[method]][match(d$train, d$good), 2]
    tables$训练集界值对照 <- .da_cut_comparison(probability, y, cfg)
  }
  dictionary <- exam_dictionary(data)
  key <- dictionary$值标签[dictionary$变量 == group]
  if (nzchar(key)) notes <- c(paste0("分组编码对应关系为", .space_before_label(key), "。"), notes)
  if (group %in% attr(data, "exam_derived")) {
    notes <- c(notes, "当前分组由前一步分析生成，此处的错判率仅衡量判别函数对该分组的复现程度。")
  }
  if (any(vars %in% attr(data, "exam_scores")) && validation != "none") {
    notes <- c(notes, "考核过程沿用了前一步已算出的得分，仅重新拟合判别函数。若需严格验证全流程，应在训练集内重新估计降维方向，再将考核集投影过去。")
  }
  meta$brief <- .da_brief(fit, cfg, tables, main, cases, group %in% attr(data, "exam_derived"))
  plots <- .da_plots(fit, pred, d, rates, cfg$group_labels)
  plots$混淆矩阵 <- .da_confusion_plot(evaluation$details, .da_labels(cfg$primary), cfg$group_labels)
  new_exam_res("da", paste("判别分析 ·", .da_labels(cfg$primary)), code, tables, plots,
               paste(notes, collapse = "\n\n"), meta, list(fit = fit, validation = check))
}
