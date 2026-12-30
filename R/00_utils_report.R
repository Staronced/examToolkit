## ======================================================================
## 00_utils_report.R — 共享函数、交互图形和控制台解读
## ======================================================================

.toolkit_palette <- list(
  bg    = "#FFFFFF",
  blue  = "#2B5B84",
  amber = "#C87A19",
  teal  = "#2E7D6B",
  red   = "#B03A2E",
  grey  = "#595959",
  font  = switch(Sys.info()[["sysname"]], Darwin = "PingFang SC", Windows = "Microsoft YaHei", "sans")
)

#' Load all toolkit modules from a directory
load_exam_toolkit <- function(root_dir = ".") {
  r_dir <- file.path(root_dir, "R")
  if (!dir.exists(r_dir)) stop("Cannot find R/ directory under: ", root_dir)
  local_lib <- file.path(root_dir, "rlib")
  if (dir.exists(local_lib)) .libPaths(c(normalizePath(local_lib), .libPaths()))
  files <- sort(list.files(r_dir, pattern = "\\.R$", full.names = TRUE))
  for (f in files) {
    if (basename(f) != "00_utils_report.R") source(f, encoding = "UTF-8")
  }
  invisible(TRUE)
}

#' Backtick-quote a variable name safely for R formulas
bt <- function(v) {
  vapply(v, function(x) {
    if (identical(x, make.names(x)) && x != ".") return(x)
    if (grepl("`", x, fixed = TRUE)) stop("请先去掉变量名中的反引号。")
    paste0("`", x, "`")
  }, character(1), USE.NAMES = FALSE)
}

#' Build a formula safely from lhs and rhs character vectors
make_formula <- function(lhs, rhs, env = parent.frame()) {
  stats::as.formula(paste(bt(lhs), "~", paste(rhs, collapse = " + ")), env = env)
}

#' Coerce variable to factor and set reference level if valid
prepare_factor <- function(x, ref = NULL) {
  f <- factor(x)
  if (!is.null(ref) && nzchar(as.character(ref))) {
    if (!as.character(ref) %in% levels(f)) {
      stop("参考组不存在。可选值为 ", paste(levels(f), collapse = "、"))
    }
    f <- stats::relevel(f, ref = as.character(ref))
  }
  f
}

# 中文与字母、数字开头的组名或指标名之间留空格。
.space_before_label <- function(s) {
  s <- as.character(s)
  ifelse(grepl("^[A-Za-z0-9]", s), paste0(" ", s), s)
}

#' Format P-value cleanly for Chinese statistical reporting
fmt_p <- function(p) {
  if (is.null(p) || length(p) == 0) return("NA")
  vapply(p, function(val) {
    if (is.na(val)) return("NA")
    if (val < 0.0001) return("< 0.0001")
    if (val < 0.001) return(sprintf("%.4f", val))
    sprintf("%.4f", val)
  }, character(1), USE.NAMES = FALSE)
}

fmt_n <- function(x, digits = 3) {
  ifelse(is.na(x), "NA", sprintf(paste0("%.", digits, "f"), x))
}

#' Format "P = 0.0123" or "P < 0.0001" cleanly without "P = < 0.0001"
p_phrase <- function(p) {
  pf <- if (is.numeric(p)) fmt_p(p) else as.character(p)
  ifelse(grepl("^<", pf), paste("P", pf), paste("P =", pf))
}

#' Extract tidy coefficient table with 95% CI from lm or coeftest
tidy_lm_coefs <- function(fit, vcov_mat = NULL) {
  sm <- summary(fit)
  cf <- sm$coefficients
  if (!is.null(vcov_mat)) {
    se <- sqrt(diag(vcov_mat))
    est <- stats::coef(fit)
    tval <- est / se
    pval <- 2 * stats::pt(-abs(tval), df = stats::df.residual(fit))
  } else {
    est <- cf[, "Estimate"]
    se <- cf[, "Std. Error"]
    tval <- cf[, "t value"]
    pval <- cf[, "Pr(>|t|)"]
  }
  crit <- stats::qt(0.975, df = stats::df.residual(fit))
  data.frame(
    Term     = names(est),
    Estimate = round(est, 4),
    SE       = round(se, 4),
    CI_low   = round(est - crit * se, 4),
    CI_high  = round(est + crit * se, 4),
    t_value  = round(tval, 3),
    P_value  = signif(pval, 4),
    P_fmt    = fmt_p(pval),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}

#' 保存绘图函数和建议宽高比，控制台与 Shiny 在各自的 R 设备上按需绘制。
exam_plot <- function(draw, width = 8.4, height = 5.6, hint = NULL) {
  attr(draw, "size") <- c(width, height)
  attr(draw, "hint") <- hint
  draw
}

#' which 可用图名或序号。绘制结束后恢复已有图形参数。
plot.exam_res <- function(x, which = 1L, ...) {
  if (!length(x$plots)) stop("本次分析没有图形。")
  if (is.character(which)) which <- match(which, names(x$plots))
  if (length(which) != 1L || !which %in% seq_along(x$plots)) {
    stop("请选择图名或序号，可用 names(res$plots) 查看。")
  }
  previous <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(previous))
  graphics::par(bg = .toolkit_palette$bg, family = .toolkit_palette$font)
  x$plots[[which]]()
  invisible(x)
}

#' Build a standardized exam_res result object
new_exam_res <- function(module, title, call_code = "", tables = list(),
                         plots = list(), report_text = "", meta = list(),
                         models = list()) {
  structure(
    list(
      module      = module,
      title       = title,
      call_code   = call_code,
      tables      = Filter(Negate(is.null), tables),
      plots       = plots,
      report_text = report_text,
      meta        = meta,
      models      = models
    ),
    class = "exam_res"
  )
}

.col_cn_map <- c(
  样品一 = "对象一", 样品二 = "对象二", 代表样品 = "代表对象",
  各类例数 = "各类规模", 最小类例数 = "最小类规模", 例数 = "数量", 训练例数 = "训练集大小",
  Term = "模型项",
  Variable = "变量 (Variable)",
  Estimate = "估计值 (Estimate)",
  SE = "标准误 (SE)",
  CI_low = "95% CI 下限 (Lower)",
  CI_high = "95% CI 上限 (Upper)",
  CI_95 = "95% 置信区间 (95% CI)",
  t_value = "t 统计量 (t)",
  F_value = "F 统计量 (F)",
  F_stat = "整体 F 值 (F)",
  P_value = "原始 P 值 (P)",
  P_fmt = "P 值",
  Df = "自由度 (df)",
  df = "自由度 (df)",
  Df1 = "分子自由度 (df1)",
  Df2 = "分母自由度 (df2)",
  df1 = "分子自由度 (df1)",
  df2 = "分母自由度 (df2)",
  Sum_Sq = "平方和 (SS)",
  Mean_Sq = "均方 (MS)",
  RSS = "残差平方和 (RSS)",
  AIC = "AIC",
  N = "样本量 (N)",
  Dropped_NA = "因缺失排除的行数",
  R2 = "决定系数 (R²)",
  Adj_R2 = "调整 R²",
  Residual_SD = "残差标准误 (s)",
  Overall_P = "模型整体 P 值 (Overall P)",
  Std_Beta = "标准化系数 (Std β*)",
  Partial_r = "偏相关系数 (Partial r)",
  Crude_b = "单因素回归系数",
  Crude_P = "单因素回归 P 值",
  Adj_b = "调整后系数 (Adj b)",
  Adj_P = "调整后 P 值 (Adj P)",
  Pct_Change = "系数变化率（%）",
  Note = "说明",
  Interval_Type = "区间类型",
  Fit = "点预测值",
  Lower = "区间下限",
  Upper = "区间上限",
  Width = "区间宽度",
  Width_Ratio_PI_CI = "宽度比（预测区间 / 置信区间）",
  Mean = "均数 (Mean)",
  SD = "标准差 (SD)",
  Median = "中位数 (Median)",
  Min = "最小值 (Min)",
  Max = "最大值 (Max)",
  Step = "步骤 (Step)",
  Removed = "剔除变量 (Removed)",
  AIC_after = "剔除后 AIC (AIC After)",
  Model = "候选模型 (Model)",
  Formula = "模型公式 (Formula)",
  Row_Idx = "行号 (Row)",
  Obs_ID = "观测编号 (ID)",
  Y_obs = "实测值 (Y)",
  Fitted = "拟合值 (Ŷ)",
  Residual = "原始残差 (Residual)",
  Std_Resid = "内部学生化残差 (rstandard)",
  Rstudent = "外部学生化残差 (rstudent)",
  Leverage = "杠杆值 (Leverage h_ii)",
  Cooks_D = "Cook 距离 (Cook's D)",
  DFFITS = "拟合影响量 (DFFITS)",
  Flag_Rstudent = "离群标记 (|t|>2)",
  Flag_Leverage = "高杠杆标记 (h>2(p+1)/n)",
  Flag_Cook = "强影响标记 (D>4/(n-p-1))",
  Diagnosis = "综合诊断结论 (Diagnosis)",
  Assumption = "回归假设 (Assumption)",
  Test = "检验方法 (Test)",
  Statistic = "统计量 (Statistic)",
  Verdict = "诊断结论 (Verdict)",
  Metric = "诊断指标 (Metric)",
  Formula_Ref = "参考公式 (Formula)",
  Cutoff = "当前界值 (Cutoff)",
  Exceed_Count = "超标数 (Exceed)",
  Scenario = "删点方案",
  N_used = "保留样本量 (N)",
  Max_Beta_Pct_Change = "系数最大相对变化（%）",
  Sig_Flip_Vars = "显著性改变的变量",
  VIF_or_GVIF = "方差膨胀因子 (VIF/GVIF)",
  Adj_GVIF_Sq = "等效 VIF (Adj GVIF²)",
  Tolerance = "容忍度 (Tolerance)",
  Status = "共线性评级 (Status)",
  OLS_SE = "常规标准误 (OLS SE)",
  OLS_P = "常规 P 值 (OLS P)",
  HC_SE = "稳健标准误 (HC SE)",
  HC_P = "稳健 P 值 (HC P)",
  SE_Ratio_HC_OLS = "标准误比值 (HC/OLS)",
  OLS_Std_Coef = "OLS 标准化系数 (OLS b*)",
  Ridge_Best_Std_Coef = "最优岭回归系数 (Ridge b*)",
  Best_Lambda_GCV = "GCV 最优 λ (Best λ)",
  HKB_Lambda = "HKB λ (参考)",
  LW_Lambda = "L-W λ (参考)",
  Pct_Shrink = "压缩幅度 % (% Shrink)",
  Group = "分组 (Group)",
  Method = "比较方法 (Method)",
  Criterion = "筛选准则 (Criterion)",
  Selected = "入选变量 (Selected)",
  N_Vars = "变量个数",
  BIC = "BIC",
  Action = "操作 (Action)",
  Model_After = "本步筛选后的模型",
  Size = "子集大小",
  Variables = "变量组合",
  Cp = "Mallows Cp",
  Cp_Target = "Cp 参照值 (p+1)",
  Best_By = "取最优值的指标",
  X_Mean = "x̄ (协变量组均值)",
  Y_Mean = "ȳ (结局组均值)",
  Lxx = "组内 Lxx = Σ(x−x̄)²",
  Lxy = "组内 Lxy = Σ(x−x̄)(y−ȳ)",
  Group_Slope = "斜率 b_i = Lxy/Lxx",
  Common_Slope = "共同斜率 b",
  Common_Intercept = "截距 a_i = ȳ_i − b·x̄_i",
  Scheme = "分组方案",
  Source = "变异来源 (Source)",
  Df_Model = "模型自由度",
  Stat = "统计量 (Stat)",
  Diff_or_Effect = "差值/效应 (Diff)",
  Intercept = "截距 (Intercept)",
  Slope = "斜率 (Slope)",
  Slope_SE = "斜率标准误 (Slope SE)",
  Res_Df = "残差自由度 (Res df)",
  Crude_Diff = "调整前组间差",
  Crude_SE = "调整前标准误",
  Adj_SE = "调整后标准误",
  Diff_Change_Pct = "差值变化 %",
  SE_Change_Pct = "SE 变化 %",
  Cut_Diff = "分组调整后的组间差",
  Cut_SE = "分组调整后的标准误",
  Cut_minus_Cont = "分组调整值 − 连续调整值",
  Adj_Shift = "调整量（调整后 − 调整前）",
  Slope_P = "斜率 P 值 (Slope P)",
  Order_or_Type = "顺序/平方和类型 (Order/Type)",
  Grand_Mean_Base = "所有组的基线总均值",
  Adj_Mean = "校正均值 (Adj Mean)",
  Adj_Diff = "调整后组间差",
  Contrast = "比较方向",
  Tukey_P = "Tukey HSD P 值 (Tukey P)",
  Tukey_HSD_P = "Tukey HSD P 值 (Tukey P)",
  Sidak_P = "Šidák P 值",
  Scheffe_P = "Scheffé P 值",
  Dunnett_P = "Dunnett P 值 (vs 参考组)",
  Tamhane_T2_P = "Tamhane T2 P 值 (方差不齐, 近似)",
  Bonferroni_P = "Bonferroni P 值 (Bonf P)",
  Raw_P = "未校正 P 值 (Raw P)",
  Base_Mean = "基线均值 (Base Mean)",
  Base_SD = "基线 SD (Base SD)",
  Post_Mean = "终点均值 (Post Mean)",
  Post_SD = "终点 SD (Post SD)",
  Diff_Mean = "差值均值 (Diff Mean)",
  Diff_SD = "差值 SD (Diff SD)",
  Time = "时点 (Time)",
  Within_Factor = "重复测量因素 (Within)",
  Time_Levels = "时点数 (k)",
  Mauchly_W = "Mauchly 统计量 (W)",
  Mauchly_P = "球形检验 P 值 (Mauchly P)",
  GG_epsilon = "GG 校正系数 (ε_GG)",
  HF_epsilon = "HF 校正系数 (ε_HF)",
  Decision = "球形性检验结论",
  Stratum = "方差层次 (Stratum)",
  Effect = "效应项 (Effect)",
  P_uncorr = "未校正 P 值 (Uncorr P)",
  P_GG = "GG 校正 P 值 (GG P)",
  P_HF = "HF 校正 P 值 (HF P)",
  Partial_Eta2 = "偏 η² (Partial η²)",
  Time_Contrast = "比较的时点",
  Mean_Diff = "均值差 (Mean Diff)",
  Pooled_SE = "合并标准误 (Pooled SE)",
  Paired_SE = "配对标准误 (Paired SE)",
  Paired_t = "配对 t 值 (Paired t)",
  Paired_P_Bonf = "配对检验 P 值（Bonferroni 校正）",
  Pooled_RM_SE = "重复测量模型的合并标准误",
  Pooled_t = "重复测量模型的 t 值",
  Pooled_P_Bonf = "模型检验 P 值（Bonferroni 校正）",
  Comparison = "组间对比 (Comparison)",
  Satterthwaite_SE = "Satterthwaite SE",
  df_Sat = "Satterthwaite 自由度 (df)",
  CI_95_Sat = "均值差的 95% 置信区间",
  Pooled_P = "合并检验 P 值 (Pooled P)",
  CrossSectional_t = "该时点的组间检验统计量（t 或 F）",
  CrossSectional_P = "该时点的组间检验 P 值",
  Type_I_SS = "I型平方和 (Type I SS)",
  Type_I_F = "I型 F 值 (Type I F)",
  Type_I_P = "I型 P 值 (Type I P)",
  Type_III_SS = "III型平方和 (Type III SS)",
  Type_III_F = "III型 F 值 (Type III F)",
  Type_III_P = "III型 P 值 (Type III P)",
  Raw_Mean_Y = "原始结局均值 (Raw Mean)",
  Raw_SD_Y = "原始结局 SD (Raw SD)",
  Mean_Covar = "协变量均值 (Covar Mean)",
  Covar_At = "协变量固定值 (Covar At)",
  Group_Obs = "观测分组 (Group)",
  Direction = "简单效应方向 (Direction)",
  Treatment_F = "处理 F 值 (Treat F)",
  Treatment_P = "处理 P 值 (Treat P)",
  diff = "均值差 (Diff)",
  lwr = "95% CI 下限 (Lower)",
  upr = "95% CI 上限 (Upper)",
  p.adj = "Tukey 校正 P 值 (Adj P)",
  Interaction_F = "交互检验 F 值 (Int F)"
)

#' Translate data.frame column names to bilingual "中文 (English)" display headers
format_display_table <- function(df) {
  if (is.null(df) || !is.data.frame(df)) return(df)
  out <- df
  nms <- names(out)
  mapped <- vapply(nms, function(nm) {
    if (nm %in% names(.col_cn_map)) .col_cn_map[[nm]] else nm
  }, character(1), USE.NAMES = FALSE)
  # 同一张时点比较表，两组给均值差的置信区间，三组及以上给总体 F 检验。
  if (all(c("CI_95_Sat", "df_Sat", "CrossSectional_t") %in% nms) &&
      nrow(df) > 0L && all(startsWith(as.character(df$CI_95_Sat), "F=") %in% TRUE)) {
    mapped[nms == "CI_95_Sat"] <- "组间检验 F 值"
    mapped[nms == "df_Sat"] <- "组间自由度"
  }
  names(out) <- mapped
  out
}

#' Return course-slide reference threshold footnote for a given result table
get_table_footnote <- function(tbl_name, res = NULL) {
  if (tbl_name %in% c("flagged_points", "top_influential", "all_obs_diagnostics", "thresholds_summary")) {
    cut_df <- if (!is.null(res) && !is.null(res$meta$cutoffs)) res$meta$cutoffs else NULL
    if (is.null(cut_df)) return("先看学生化残差和杠杆值，再用 Cook 距离判断哪些点对回归结果影响较大。")
    return(sprintf(
      paste0("外学生化残差的绝对值超过 2 时，检查该点的因变量是否异常，超过 3 时尤其值得关注。",
             "杠杆值超过 %.4f 表示自变量的取值组合较特殊，超过 %.4f 时要重点检查。",
             "Cook 距离大于 %.4f 或 DFFITS 的绝对值大于 %.4f 时，比较保留和剔除该点后的回归系数及显著性。"),
      cut_df$Cutoff[3], cut_df$Cutoff[4], cut_df$Cutoff[5], cut_df$Cutoff[6]
    ))
  }
  if (tbl_name %in% c("sphericity_test", "rm_anova_table")) {
    if (isTRUE(res$tables$sphericity_test$Time_Levels == 2)) {
      return("两个时点只有一个差值，无需检验球形性。时间效应及其与组别的交互作用都看未校正的 P 值。")
    }
    if (isTRUE(res$meta$use_gg)) {
      return("Mauchly 球形检验显著。时间效应和时间与组别的交互作用看 Greenhouse–Geisser（GG）校正后的 P 值，组别主效应看未校正的 P 值。")
    }
    return("Mauchly 球形检验不显著，直接看方差分析表中未校正的 P 值。")
  }
  if (tbl_name %in% c("group_slopes", "ancova_effect_compare") && isTRUE(res$meta$nonparallel)) {
    return("各组斜率差异显著，组间差会随协变量取值而变化。在各组都有数据的范围内，选择相同的协变量取值比较各组。")
  }
  notes <- c(
    collinearity_vif = "按课堂标准，方差膨胀因子（VIF）小于 5 表示共线性较弱，达到 5 但小于 10 表示中等，达到 10 表示较强。多自由度项看换算后的等效值。",
    assumption_tests = "先看残差图是否有弯曲趋势、漏斗形或连续同向的偏离，再核对相应检验。数据按时间等有意义的顺序排列时，可用 Durbin–Watson 检验判断相邻误差是否相关。",
    crude_vs_adjusted = "比较同一变量单独入模和调整其他变量后的系数。单因素系数远离 0 时，相对变化达到 10% 可作为存在混杂的线索。",
    typeI_vs_typeIII = "Ⅰ 型平方和衡量依次加入各项时解释的变异，结果与加入顺序有关。Ⅲ 型平方和衡量控制其他各项后该项解释的变异。交互作用显著时，继续看简单效应。",
    group_slopes = "每组的斜率等于组内离差乘积和除以自变量的组内离差平方和。求共同斜率时，把各组的分子相加，再除以各组分母的总和。",
    ancova_effect_compare = "先比较调整前后的组间差，看差异扩大还是缩小。再看标准误，标准误越小，估计越精确。若把协变量分组，还可比较分组调整和连续调整的结果。",
    parallelism_test = "检验组别与协变量的交互作用。若显著，各组斜率不同，需说明组间差如何随协变量变化。若不显著，可用共同斜率模型比较调整后均值。",
    得分系数 = "每列对应一个得分。先按所选方法对各项指标做标准化或中心化，再将处理后的数值与这一列系数逐项相乘并求和。",
    相关载荷 = "载荷表示原指标与主成分得分的相关程度。看绝对值较大的指标来解释主成分的含义，计算得分时用“得分系数”表。",
    原量纲回归对照 = "各行系数都已换回原始单位，可把同一组原始数据分别代入各模型，比较预测结果。决定系数 R² 表示模型解释了样本中多大比例的变异。",
    共同度与归属 = "共同度表示所保留的公因子能解释某项指标多少比例的方差。一个指标在至少两个因子上的载荷绝对值都达到设定标准时，称为交叉载荷。",
    极大似然拟合检验 = "原假设是当前因子数足以解释指标间的相关性。检验显著时，可查残差相关阵，找出模型未能解释的相关性，再尝试增加因子数。",
    分类结果 = "类别编号只表示分组。轮廓系数越接近 1，说明该对象与本类更相似。若为负值，它与其他某一类的平均距离更小。",
    各法考核 = "用错判数除以已归类数得到错判率，用已归类数除以应考核数得到覆盖率。比较错判率时也要看各方法是否都给出了判定。",
    实际与判定交叉表 = "先选定考核方式和判别方法，再按实际组别找行，按判定组别找列。两组判别时，第二组为阳性。实际阳性却判为阴性的是漏判，实际阴性却判为阳性的是误报。",
    训练集界值对照 = "若题目给出漏判和误报的代价，找平均损失最小的那一行。若要控制两组中较高的错判率，找最大组内错判率最小的那一行。表中各界值均在训练集上比较。"
  )
  if (tbl_name %in% names(notes)) return(notes[[tbl_name]])
  ""
}

# 保留原表键供脚本索引，菜单和表题使用统一的显示名称。
exam_table_titles <- function(keys) {
  titles <- c(指定样品距离 = "指定对象间的距离", 待判样品结果 = "待判结果")
  selected <- keys %in% names(titles)
  keys[selected] <- titles[keys[selected]]
  keys
}

#' Pretty console print method for exam_res
print.exam_res <- function(x, ...) {
  cat("======================================================================\n")
  cat(sprintf("[%s] %s\n", x$module, x$title))
  cat("======================================================================\n\n")
  if (length(x$tables) > 0) {
    for (nm in names(x$tables)) {
      tbl <- x$tables[[nm]]
      if (!is.null(tbl) && is.data.frame(tbl) && nrow(tbl) > 0) {
        cat(sprintf("--- %s ---\n", exam_table_titles(nm)))
        show_df <- if (nrow(tbl) > 25) utils::head(tbl, 15) else tbl
        print(format_display_table(show_df), row.names = FALSE)
        if (nrow(tbl) > 25) cat(sprintf("... (共 %d 行，可用 View() 查看完整结果)\n", nrow(tbl)))
        fn <- get_table_footnote(nm, x)
        if (nzchar(fn)) cat(paste0("备注：", fn, "\n"))
        cat("\n")
      }
    }
  }
  if (nzchar(x$report_text)) {
    cat("--- 自动统计解读 ---\n")
    cat(x$report_text, "\n\n")
  }
  if (length(x$plots) > 0) {
    cat("--- 可用 plot(结果对象, 序号) 查看图形 ---\n")
    cat(sprintf("  %d  %s\n", seq_along(x$plots), names(x$plots)), sep = "")
  }
  invisible(x)
}

#' 在 R 控制台按序号查看解读、表格或图。退出菜单时原样返回分析对象。
exam_view <- function(res) {
  if (!interactive()) stop("请在交互式 R 会话中使用 exam_view()。")
  repeat {
    actions <- c("卷面简答", "完整解读", "查看统计表", if (length(res$plots)) "绘图")
    action <- utils::menu(actions, title = res$title)
    if (action == 0L) break
    if (action == 1L) {
      brief <- exam_brief(res)
      writeLines(paste0(seq_along(brief), ". ", names(brief), "\n", brief, "\n"))
      next
    }
    if (action == 2L) {
      cat(res$report_text, "\n")
      next
    }
    entries <- if (action == 3L) res$tables else res$plots
    titles <- exam_table_titles(names(entries))
    item <- utils::menu(titles, title = actions[action])
    if (item == 0L) next
    if (action == 3L) {
      utils::View(format_display_table(entries[[item]]), title = titles[item])
    } else {
      plot(res, which = item)
    }
  }
  invisible(res)
}
