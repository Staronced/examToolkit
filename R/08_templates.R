# 题型索引。左列给出触发条件，右列给出写法，和随实际结果变化的正文分开展示。
exam_guides <- list(
  pca = list("主成分分析 · 第 4–34 页",
    "题目要求用少量综合指标概括变异。选入原指标，排除编号。回归题另选结局，分组作图另选组别。",
    c("给了相关阵或协方差阵" = "切换输入类型，按矩阵顺序选列。给出原样本量才能做依赖样本量的检验。只有矩阵时无法恢复个体分数。",
      "量纲或离散程度不同" = "基于相关阵，对每列减去均值再除以样本标准差。同量纲且需保留原始变异大小时选协方差阵，只中心化。",
      "KMO 低或 Bartlett 不显著" = "球形检验考察总体相关阵是否为单位阵。再查单项取样适切性及偏相关，说明降维收益有限，必要时比较删项前后结果。",
      "几个保留标准不同" = "分别写明特征值、累计贡献率、碎石图拐点支持的个数。按题设或可解释性确定保留数，报告损失的变异比例。",
      "载荷方向相反" = "同号反映共同变化，异号反映两组指标间的对比。轴可整体反号，系数、得分和解释要同步。综合排名先确定高分代表什么。",
      "给出得分或排名" = "用得分系数乘中心化或标准化指标。相关载荷描述原指标与成分间的相关程度。对比轴分别展示，避免直接把贡献率当作评价权重。",
      "要做主成分回归" = "在自变量上提取成分，再回归结局。将系数还原到原量纲，比较不同保留数、普通回归与岭回归的系数稳定性和拟合损失。解释率高不保证预测好。")),
  fa = list("因子分析 · 第 8–34 页",
    "题目要求解释原指标间的共同变异。先确认输入和因子数，再选估计方法、旋转和评分。九项测验选 x1 至 x9，六门成绩可试两个因子。",
    c("比较三种提取方法" = "主成分法分解含特殊变异的完整相关阵。主因子法以估计共同度替换对角元并迭代。极大似然法在分布假设下还能检验模型拟合。",
      "检验因子个数" = "极大似然模型有正自由度时，显著提示当前因子数或模型限制不足以重现相关阵。未显著表示缺乏拒绝证据，仍查残差与可解释性。",
      "简单结构不清" = "先看绝对载荷大的指标，再查交叉载荷和低共同度。因子命名需结合题干和指标含义。斜交时分别报告模式系数、结构相关与因子间相关。",
      "旋转后贡献率变化" = "正交旋转重新分配各因子的解释量，各指标共同度和总解释量保持不变。斜交时不能直接相加各列平方和。",
      "共同度越界或不收敛" = "标出具体指标和迭代状态，暂缓命名和排名。检查重复指标、因子数、样本量和初值，重估后比较。",
      "要求个案得分" = "明确评分方法和标准化方式。因子得分是潜变量的估计值，评分系数与载荷的用途不同。")),
  cluster = list("聚类分析 · 第 4–27 页",
    "无已知类别时，按对象分组用 Q 型，按指标归并用 R 型。输入已经算好的相关阵时单独选方阵模式。",
    c("量纲或相关性影响距离" = "数值指标先检查单位和极端值。标准化消除尺度差异，马氏距离进一步考虑线性相关，但需要可稳定求逆的协方差阵。",
      "二值或混合资料" = "共同阴性（两者均为 0）也算相似时用简单配合。只关心共同出现时用 Jaccard。无序类别的数字码不表示远近，混合指标可选 Gower。",
      "变量负相关很强" = "按冗余程度归并可用 1−|r|，其中 r 表示相关系数。要求同向变化时选 1−r，明确负相关如何处理。",
      "系统聚类的几种结果不同" = "最短法容易串联，最长法强调最大距离，类平均法用跨类平均距离，Ward 法选组内平方和增量最小的合并。结合合并高度突跃及成员构成定类数。",
      "K 均值重复结果不同" = "报告标准化、类别数、种子、初始中心和随机起点数。相同数据与类别数下比较组内平方和，再看轮廓、各类人数和原尺度中心。",
      "有单例或离群省份" = "核对原始数据，保留全样本主结果，另排除该行重算。按成员对应各类，不能直接比较两次运行的类别编号。")),
  da = list("判别分析 · 第 7–39 页",
    "用已知分组的数据建立判别规则，再给组别未知的对象归类。先核对组别顺序和协方差假设，再按题意选择先验概率和验证方法。",
    c("两组或多组距离判别" = "比较到各组重心的马氏距离平方，最小者胜出。协方差齐时用合并阵，差异明显时考察各组阵。样本过少会使逐组估计不稳。",
      "Fisher 判别" = "投影方向使组间相对组内离差最大。报告判别轴、组重心与归类准则。两组中点和按样本量加权界值可能不同，多组需注明保留轴数。",
      "协方差齐性被拒绝" = "对照线性与二次判别的验证错判率。各组协方差不同时，二次 Bayes 还含对数行列式项，等先验也未必和逐组距离判别同解。",
      "先验由样本构成改成等概率" = "其余不变时，提高某组先验会提高其后验优势。逐项报告漏判和误判数的变化，并说明采用的阳性组。先验应与目标人群相符。",
      "要评价错判" = "逐行读实际类别，逐列读预测类别。错判率的分母是已归类的总数，漏判率的分母是已归类的实际阳性数。回代偏乐观，优先引用留一或组外结果，另列未决与失败数。",
      "指定逐步判别" = "报告进出门槛、每步偏 F 和 Wilks Λ、保留指标及验证结果。若全样本先筛选后留一，误差仍可能偏乐观，选每折重筛可核对。",
      "筛查先验从 1% 改成 50%" = "后验比等于似然比乘先验比。保持似然比不变，先验比从 1/99 增至 1，后验比扩大 99 倍。后验概率的变化幅度取决于该组观测值的似然比。",
      "五项压成一条 Fisher 轴" = "两类均值之差只张成一个判别方向。其余方向仍可保留组内变异。两类协方差相等且服从正态时，这一投影保留线性判别所需信息，协方差不同时可能漏掉散布差异。",
      "第 36 页 WDBC 练习" = "先用默认三指标，比较两种模型、先验及漏判数。再选全部 30 项并开启逐步法，比较相同考核方式的结果。M 为阳性。")),
  classify = list("判别分析 · 第 38 页预告的补充练习",
    "分类指标可按条件概率归类。二组结局还可以拟合 Logistic 回归，选定阳性组和概率界值。",
    c("出现频数为零" = "检查训练集中是否缺少某水平，明确是否加平滑常数。所有组都无法给出有效分数时保留未决。",
      "改变阳性界值" = "对同一批数据降低判别界值，判为阳性的数量只会增加或保持不变。按混淆矩阵分别比较两类错误。",
      "完全分离" = "某指标组合能完全区分两组时，常规极大似然估计可能发散。检查列联表及收敛，不依据极大系数的 Wald 检验直接下结论。")),
  hw1 = list("多重线性回归 · 模型解释、筛选与预测",
    "结局选连续变量。填写一组自变量取值可同时得到总体均值置信区间和个体预测区间。",
    c("整体显著，个别偏回归不显著" = "模型至少有一个非零斜率，但该变量在控制其他变量后独立关联证据不足。查共线性及区间宽度。",
      "粗系数与调整后方向不同" = "列出方向和幅度，检查其他协变量的相关性、混杂与模型形式。粗系数近零时不强调相对变化率。",
      "不同筛选法保留项不同" = "明确题定阈值和准则，分别列出入选项。全模型与候选模型应在相同样本上比较。预测用途另做验证。",
      "区间选择" = "估计相同条件下一群人的平均结局时用均值区间，预测一个新个体时用更宽的个体区间。超出样本范围时说明外推。")),
  hw2 = list("回归诊断 · 假设、异常和敏感性分析",
    "先看诊断图和假设检验，再看影响点明细。可按行复算，也可比较稳健标准误和岭回归。",
    c("残差有弧形或漏斗形" = "弧形先查均值函数和交互，漏斗形考虑异方差稳健标准误或有依据的权重。稳健标准误不能修复遗漏的非线性。",
      "高杠杆但残差不大" = "说明其自变量组合特殊，结合 Cook 距离和删点后斜率变化判断影响。核对录入和目标人群后再决定是否排除。",
      "显著性改变" = "并报全样本与敏感性结果，说明由哪一行或哪几行驱动，并比较估计值、区间和方向。",
      "岭参数落在上界" = "扩大搜索范围，结合岭迹和拟合损失判断。单次样本中的符号变化不能证明某一方向正确。")),
  hw3 = list("一般线性模型 · 分组、区组、析因与协方差",
    "一因子做组间比较，另选区组或连续协变量可调整。两因子做析因设计。比较连续与分组形式时切换分析类型。",
    c("交互显著" = "各水平下效应不同。报告各格均值和分层简单效应，说明方向是否反转，明确多次检验的范围。",
      "交互不显著" = "目前缺乏效应随另一因素变化的证据。结合主效应、边际均值及置信区间解释。",
      "组间总检验显著" = "至少一对总体均值不同，依据题意做校正后的两两或对照比较。报告方向、差值和调整后 P 值。",
      "分组模型拟合更好" = "在同一批观测上比较 AIC，检查是否存在非线性。切点应有专业依据，避免只按最小 P 值定界。")),
  hw4_ancova = list("协方差分析 · 终点、差值与基线校正",
    "输入基线、同量纲终点和分组列。先检验交互，再解释共同斜率模型或分层结果。",
    c("斜率不平行" = "报告各组斜率。在共同基线范围内选有意义的取值，用交互模型比较各组预计终点。单一共同斜率下的均值差只作对照。",
      "交互证据不足" = "结合散点与拟合线判断。共同斜率模型下报告基线固定值、校正均值、组间差和置信区间。",
      "多组比较" = "先报总体检验。所有组两两比较用 Tukey，只和参照组比较可用 Dunnett，少量计划比较可用 Bonferroni。")),
  hw4_rm = list("重复测量 · 单组或多组、宽表或长表",
    "宽表按时间顺序选列，长表每人每时点一行。核对纳入的完整受试者数和时点顺序。",
    c("只有两个时点" = "只有一个差值，不需球形检验。两组设计的交互检验比较两组平均变化量。",
      "球形性被拒绝" = "时间及时间与组别交互按校正自由度和 P 值解释。组间主效应沿用受试者间误差。",
      "时间与组别交互显著" = "优先描述各组轨迹，分别列组内时点差和同时点组间差，说明多重比较范围。",
      "交互不显著" = "缺乏两组变化规律不同的证据。分别解读时间平均后的组别差和跨组的时间变化。"))
)

exam_guide_ui <- function(module) {
  guide <- exam_guides[[module]]
  choices <- guide[[3]]
  shiny::div(class = "guide-panel", shiny::h5(guide[[1]]), shiny::p(guide[[2]]),
    lapply(names(choices), function(key) {
      shiny::tags$details(shiny::tags$summary(key), shiny::p(choices[[key]]))
    }))
}

# 按符号连接各项，保留未舍入系数直到显示时。手写时可逐项对照正负号。
exam_equation <- function(intercept, coefs, vars = names(coefs)) {
  terms <- sprintf("%+.5g×%s", as.numeric(coefs), vars)
  if (length(intercept)) terms <- c(sprintf("%.5g", intercept), terms)
  sub("^\\+", "", paste(terms, collapse = " "))
}

# 以统计表采用的原始得分表示各判别函数，判界与先验均来自同一次拟合。
exam_da_equations <- function(res) {
  tab <- res$tables
  lda <- tab$LDA判别函数
  if (is.null(lda)) return(character())
  group_name <- function(x) res$meta$group_labels[as.character(x)]
  labels <- res$meta$vars
  transformed <- labels %in% res$meta$transform_vars
  if (any(transformed)) {
    power <- res$meta$power
    labels[transformed] <- if (power == 0) paste0("ln(", labels[transformed], ")") else
      sprintf("[(%s)^(%g)−1]/(%g)", labels[transformed], power, power)
  }
  parts <- character()
  w <- tab$两组距离差函数
  if (!is.null(w)) {
    parts["合并协方差的距离判别"] <- sprintf("记 W 为两组马氏距离平方之差的一半。W = %s。W < 0 判为 %s，W > 0 判为 %s。",
       exam_equation(w[[1]], unlist(w[-1]), labels), group_name(lda[[1]][1]), group_name(lda[[1]][2]))
  }
  fisher <- tab$典则系数与结构相关
  if (!is.null(fisher)) {
    raw <- fisher[fisher$矩阵 == "原始系数", -(1:2), drop = FALSE]
    lines <- vapply(names(raw), function(axis) {
      paste0(axis, " = ", exam_equation(NULL, raw[[axis]], labels))
    }, character(1))
    parts["Fisher 原始得分"] <- paste(lines, collapse = "\n")
    centres <- tab$典则重心及判界
    if (nrow(centres) == 2L) {
      parts["Fisher 判界"] <- sprintf("两组重心为 %.5g 和 %.5g。LD1 低于 %.5g 判为 %s，高于该值判为 %s。",
        centres$LD1[1], centres$LD1[2], centres$实际分界[1], group_name(centres$分组[1]), group_name(centres$分组[2]))
    }
  }
  lines <- vapply(seq_len(nrow(lda)), function(i) {
    rhs <- exam_equation(lda[[2]][i], unlist(lda[i, -(1:2)]), labels)
    paste0(group_name(lda[[1]][i]), "的线性判别分值 = ", rhs)
  }, character(1))
  parts["LDA 判别函数（含先验）"] <- paste(lines, collapse = "\n")
  qda <- tab$QDA常数与一次项
  if (!is.null(qda)) {
    parts["QDA 判别函数"] <- paste0("记 x 为按 ", paste(labels, collapse = "、"),
      " 排列的列向量。各组分值为常数与一次项之和加上 xᵀAx，A 取统计表「QDA二次型矩阵」中该组的矩阵。")
    terms <- vapply(seq_len(nrow(qda)), function(i) {
      rhs <- exam_equation(qda[[2]][i], unlist(qda[i, -(1:2)]), labels)
      paste0(group_name(qda[[1]][i]), "的常数与一次项之和 = ", rhs)
    }, character(1))
    parts["QDA 常数与一次项"] <- paste(terms, collapse = "\n")
  }
  parts
}

#' 返回按名称分段的公式、成员和判别明细，供卷面答案和控制台查看。
exam_fragments <- function(res) {
  tab <- res$tables
  parts <- character()
  if (!is.null(tab$得分方程)) {
    score <- tab$得分方程
    coefficients <- tab$得分系数
    vars <- coefficients[[1]]
    terms <- paste0("Z", seq_along(vars))
    scale <- if (grepl("中心化(", score[[2]][1], fixed = TRUE)) "减去各自均值" else "减去各自均值并除以各自的样本标准差"
    parts["记号"] <- sprintf("记 Z1 至 Z%d 依次为 %s %s后的值。", length(vars), paste(vars, collapse = "、"), scale)
    retained <- as.matrix(coefficients[, score[[1]], drop = FALSE])
    parts["各轴得分公式"] <- paste(score[[1]], dr_equations(retained, terms), sep = " = ", collapse = "\n")
  }
  if (!is.null(tab$原量纲回归对照)) {
    row <- tab$原量纲回归对照[res$meta$k, , drop = FALSE]
    slopes <- unlist(row[3:(ncol(row) - 1)])
    parts["主成分回归的原量纲方程"] <- paste0(res$meta$y, " 的预测值 = ", exam_equation(row[[2]], slopes))
  }
  if (!is.null(tab$因子方程) && isTRUE(res$meta$valid)) {
    model <- tab$因子方程
    parts["标准化变量的因子模型"] <- paste0("标准化(", model[[1]], ") = ", model[[2]], collapse = "\n")
  }
  if (!is.null(tab$综合权重)) {
    weights <- tab$综合权重
    formula <- paste(sprintf("%.5g×%s", weights$归一化权重, weights$主成分), collapse = " + ")
    parts["贡献率加权公式"] <- paste0("按所保留主成分的贡献率归一加权，综合分 = ", formula, "。")
  }
  if (!is.null(tab$分类结果)) {
    groups <- split(res$meta$references, tab$分类结果$类别)
    members <- vapply(names(groups), function(g) {
      labels <- groups[[g]]
      blocks <- split(labels, ceiling(seq_along(labels) / 15L))
      chunks <- vapply(blocks, exam_ref_list, character(1))
      rest <- sprintf("\n第 %s 类（续）", g)
      sprintf("第 %s 类（%s）包括%s。", g, exam_count(length(labels), res$meta$subject, full = FALSE), paste(chunks, collapse = rest))
    }, character(1))
    parts["各类成员名单"] <- paste(members, collapse = "\n")
  }
  if (!is.null(tab$指定样品距离)) {
    pair <- tab$指定样品距离
    parts["指定对象间的距离"] <- sprintf("%s与%s之间的%s为 %.5g，距离平方为 %.5g。",
      res$meta$pair_refs[1], res$meta$pair_refs[2], pair$度量, pair$距离, pair$距离平方)
  }
  if (res$module == "da") parts <- c(parts, exam_da_equations(res))
  if (!is.null(tab$各法考核)) {
    for (kind in unique(tab$各法考核$考核)) {
      rows <- tab$各法考核[tab$各法考核$考核 == kind, ]
      lines <- vapply(seq_len(nrow(rows)), function(i) {
        paste0(rows$方法[i], "，", .da_rate_sentence(rows[i, ], res$meta$subject))
      }, character(1))
      parts[paste(kind, "各判别规则逐项比较")] <- paste(lines, collapse = "\n")
    }
  }
  if (!is.null(tab$训练集界值对照)) {
    thresholds <- tab$训练集界值对照
    cost <- thresholds[which.min(thresholds$平均损失), ]
    worst <- thresholds[which.min(thresholds$最大组内错判率), ]
    parts["最小平均损失与最小最大错判率"] <- sprintf(
      paste0("以训练集中相邻不同阳性后验概率的中点为候选，超过界值判为阳性。",
             "按给定代价，界值 %.6g 的回代平均损失最小（%.4g）。",
             "若优先控制两组中较高的错判率，可取 %.6g，漏判率 %.2f%%，误报率 %.2f%%。",
             "并列时取较低界值。"),
      cost$阳性后验界值, cost$平均损失, worst$阳性后验界值, 100 * worst$漏判率, 100 * worst$误报率)
  }
  if (!is.null(tab$待判样品结果)) {
    cases <- tab$个案判别
    pending <- which(cases$用途 == "待判")
    lines <- vapply(pending, function(i) {
      .da_pending_text(res$meta$references[i], cases$判定[i], res$meta$group_labels, res$meta$subject)
    }, character(1))
    parts["待判样品逐例结论"] <- paste(lines, collapse = "\n")
  }
  if (!is.null(tab$Logistic回归) && isTRUE(res$meta$stable)) {
    b <- stats::coef(res$models$fit)
    parts["Logistic 方程"] <- sprintf("令 p 为属于%s的预测概率，ln[p/(1−p)] = %s。",
      res$meta$group_labels[res$meta$positive], exam_equation(b[1], b[-1]))
  }
  if (!is.null(tab$组别权重)) {
    weights <- tab$组别权重
    parts["各组权重"] <- paste0("各组计算权重为",
      paste(sprintf("%s %.4f", res$meta$group_labels[as.character(weights$组别)], weights$权重), collapse = "、"), "。")
  }
  if (res$module %in% c("hw1", "hw2")) {
    fit <- if (res$module == "hw1") res$models$full else res$models$ols
    b <- stats::coef(fit)
    parts["原量纲回归方程"] <- sprintf("按模型矩阵的编码，%s 的估计均值 = %s。",
                                       deparse(stats::formula(fit)[[2]]), exam_equation(b[1], b[-1]))
  }
  parts
}
