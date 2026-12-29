# 问答只从本次计算的结果取值。简答和汇总表分别列出允许自动附送的内容，
# 避免新增的分析结果、个体排名、待判记录或拟合对象随版本更新被自动发送。
.qa_brief_fields <- list(
  pca = c("适用性", "保留个数", "成分含义", "主轴方向", "主成分回归"),
  fa = c("适用性", "提取与旋转", "因子含义", "共同度与归属", "估计情况", "模型拟合"),
  cluster = c("分析方法", "系统聚类", "聚类结果"),
  da = c("分析方法", "筛选结果", "样本与方法", "组间检验", "判别规则", "判别效果", "分组复现程度"),
  classify = c("样本与方法", "判别规则", "回代效果"),
  hw1 = c("整体拟合", "方程", "筛选"),
  hw2 = c("模型假设", "方差与自相关", "敏感性", "共线性", "稳健估计"),
  hw3_group = c("描述", "方法", "组间差", "结论", "组间检验", "区组", "单因素方差分析"),
  hw3_factorial = c("设计", "交互作用", "主效应"),
  hw3_cut = c("连续模型", "选择"),
  hw3_glm_ancova = c("平行性", "交互作用", "协方差分析", "比较范围"),
  hw4_ancova = c("平行性", "交互作用", "协方差分析", "比较范围"),
  hw4_rm_anova = c("设计", "方法", "交互作用", "主效应", "结论", "首末比较")
)

.qa_table_fields <- list(
  pca = c("特征值与贡献率", "相关载荷", "综合权重", "得分系数", "原量纲回归对照",
          "成分回归", "适用性检验", "单项适用性", "描述统计"),
  fa = c("方差贡献", "最终载荷", "共同度与归属", "适用性检验", "极大似然拟合检验",
         "平行分析", "原相关阵特征值", "因子相关阵", "得分系数"),
  cluster = c("方法对照", "K均值类数比较", "K均值各类损失", "各类原始均值", "相似系数"),
  da = c("各法考核", "组重心与先验", "均值向量检验", "协方差齐性", "单指标组间检验",
         "逐步进出记录", "典则判别力与序贯检验", "典则重心及判界", "LDA判别函数"),
  classify = c("回代混淆矩阵", "Logistic回归", "组别权重", "条件概率"),
  hw1 = c("model_fit", "coefficients", "drop1_partial_F", "crude_vs_adjusted",
          "prediction_CI_vs_PI", "selection_summary", "model_comparison"),
  hw2 = c("thresholds_summary", "collinearity_vif", "robust_HC3_vs_OLS", "ridge_comparison", "wls_coefficients"),
  hw3_group = c("group_summary", "anova_table", "ttest_glm_equivalence", "tukey_hsd", "block_vs_noblock"),
  hw3_factorial = c("typeI_vs_typeIII", "cell_means", "simple_effects", "treatment_contrast_coefs"),
  hw3_cut = c("cut_vs_continuous", "continuous_coefficients", "cut_oneway_anova", "cut_group_summary"),
  hw3_glm_ancova = c("parallelism_test", "group_slopes", "协变量分层组间差", "交互模型系数",
                     "type3_anova", "adjusted_means", "adjusted_tukey_pairwise", "ancova_model_fit"),
  hw4_ancova = c("parallelism_test", "group_slopes", "协变量分层组间差", "交互模型系数",
                 "type1_vs_drop1_comparison", "adjusted_means", "adjusted_pairwise_diff", "group_descriptive"),
  hw4_rm_anova = c("sphericity_test", "rm_anova_table", "descriptive_stats",
                   "simple_effects_time_by_group", "simple_effects_group_by_time")
)

# 聚类表中的单例和代表对象会暴露标识。单独成类时，类均值也就是原始记录。
.qa_summary_table <- function(res, key) {
  tab <- res$tables[[key]]
  if (key == "方法对照") {
    keep <- c("方法", "各类例数", "平均轮廓系数", "负轮廓数", "与主结果的调整兰德指数", "类内平方和")
    tab <- tab[intersect(keep, names(tab))]
  }
  if (key == "各类原始均值") {
    # 表尾固定为代表对象，原始指标与此列重名时 make.unique() 会改写列名。
    tab <- tab[tab$例数 > 1L, -ncol(tab), drop = FALSE]
  }
  tab
}

# 用制表符分隔单元格，保留界面显示的表题、列名和比较方向，不输出数据框行名。
# 按整行截取，避免把小数或科学计数法截断成另一个数。
.qa_table_text <- function(tab, key, limit, attached = FALSE) {
  if (!is.data.frame(tab) || !nrow(tab) || !ncol(tab)) return(NULL)
  title <- if (key %in% names(.table_cn_labels)) .table_cn_labels[[key]] else exam_table_titles(key)
  if (!attached && key == "各类原始均值") title <- paste0(title, "（仅含至少两个对象的类）")
  rows <- min(nrow(tab), if (attached) 60L else 18L)
  cols <- min(ncol(tab), if (attached) 24L else 16L)
  shown <- format_display_table(tab[seq_len(rows), seq_len(cols), drop = FALSE])
  cell <- function(x) {
    if (is.numeric(x)) x <- signif(x, 6L)
    x <- gsub("[\t\r\n]+", " ", as.character(x))
    x[is.na(x)] <- "NA"
    x
  }
  headers <- cell(names(shown))
  values <- lapply(shown, cell)
  lines <- do.call(paste, c(unname(values), list(sep = "\t")))
  header <- paste(headers, collapse = "\t")
  budget <- limit - nchar(header) - nchar(title) - 80L
  visible <- sum(cumsum(nchar(lines) + 1) <= budget)
  if (!visible) return(sprintf("【%s】表头或首行过长，未附表内数值。", title))
  extent <- if (visible < nrow(tab) || cols < ncol(tab)) {
    sprintf("（共 %d 行、%d 列，仅列前 %d 行、前 %d 列）", nrow(tab), ncol(tab), visible, cols)
  }
  paste(c(paste0("【", title, "】", extent), header, lines[seq_len(visible)]), collapse = "\n")
}

# 返回预览与实际发送共用的单个字符串。table 是用户主动附加的一张结果表的内部键。
# 指定表前置并单独分配预算，避免被自动汇总挤掉，最多约 12,000 个字符。
.qa_context <- function(res, table = NULL) {
  if (identical(table, "")) table <- NULL
  summary_limit <- 6000L
  attachment_limit <- 6000L
  brief <- exam_brief(res)
  fields <- .qa_brief_fields[[res$module]]
  selected <- brief[intersect(fields, names(brief))]
  level <- if (length(res$meta$alpha)) sprintf("检验水准 α = %g", res$meta$alpha)
  intro <- c(res$title, level, unname(selected))
  keep <- cumsum(nchar(intro) + 1) <= 1500L
  if (!all(keep)) intro <- c(intro[keep], "（摘要过长，部分内容已省略）")
  intro <- paste(intro, collapse = "\n")

  extra <- NULL
  if (!is.null(table)) {
    if (!is.character(table) || length(table) != 1L || !table %in% names(res$tables)) {
      stop("请从本次分析的结果中重新选择附表。", call. = FALSE)
    }
    content <- .qa_table_text(res$tables[[table]], table, attachment_limit, attached = TRUE)
    if (is.null(content)) stop("所选统计表没有可用记录，请重新选择。", call. = FALSE)
    extra <- paste("本次指定的附表", content, sep = "\n")
  }

  keys <- intersect(.qa_table_fields[[res$module]], names(res$tables))
  remaining <- summary_limit - nchar(intro) - 80L
  summary <- character()
  for (key in setdiff(keys, table)) {
    if (remaining < 350L) {
      summary <- c(summary, "（其余汇总表已省略）")
      break
    }
    tab <- .qa_summary_table(res, key)
    part <- .qa_table_text(tab, key, min(remaining, 1800L))
    if (is.null(part)) next
    summary <- c(summary, part)
    remaining <- remaining - nchar(part) - 2L
  }
  enc2utf8(paste(c(intro, extra, summary), collapse = "\n\n"))
}

# 供问答页预填的两道题。根据实际模型和检验结果区分不同问法。
.qa_questions <- function(res) {
  switch(res$module,
    pca = c("为什么保留这几个主成分？",
            if (is.null(res$meta$y)) "怎么根据载荷解释各主成分？" else "如何写出原量纲的主成分回归方程？"),
    fa = c("提取几个公因子合适？",
           if (isTRUE(res$meta$valid)) "怎样根据载荷给因子命名？" else "这次因子解有什么问题？怎么调整？"),
    cluster = c("分成这几类的依据是什么？", "如何评价这次聚类的效果？"),
    da = if (res$meta$p == 0L) c("为什么没有指标入选？", "接下来怎么调整筛选条件？") else
      c("这次判别规则怎么写？", "如何根据错判率评价判别效果？"),
    classify = c(if (is.null(res$tables$Logistic回归)) "怎么用条件概率判断组别？" else "怎样解释各项优势比？",
                 "怎样从混淆矩阵算错判率？"),
    hw1 = c("回归方程和系数怎么解释？", "均值的置信区间和个体预测区间怎么选？"),
    hw2 = c("残差检验提示哪些问题？", "如何判断共线性并处理？"),
    hw3_group = c("组间均值差异显著吗？", "怎样解释各组的比较结果？"),
    hw3_factorial = c("交互作用怎么解释？", "应该报告主效应还是简单效应？"),
    hw3_cut = c("连续变量要不要分组？", "如何用 AIC 比较这些模型？"),
    hw3_glm_ancova = , hw4_ancova = c("各组斜率能视为平行吗？",
      if (isTRUE(res$meta$nonparallel)) "各组斜率不同时怎么比较？" else "校正后的组间差怎么解释？"),
    hw4_rm_anova = c("这次需要做球形校正吗？",
      if (is.null(res$tables$simple_effects_group_by_time)) "怎样描述各时点的变化？" else "组别与时间的交互作用怎么解释？"),
    c("主要结论是什么？", "怎样写成简洁的卷面答案？")
  )
}
