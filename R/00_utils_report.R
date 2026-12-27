## ======================================================================
## 00_utils_report.R — 共享函数、交互图形和控制台解读
## ======================================================================

.toolkit_palette <- list(
  bg    = "#FCF8F2",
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
exam_plot <- function(draw, width = 8.4, height = 5.6) {
  attr(draw, "size") <- c(width, height)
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
  Term = "变量项 (Term)",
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
  P_fmt = "P 值 (P-value)",
  Df = "自由度 (df)",
  df = "自由度 (df)",
  Df1 = "分子自由度 (df1)",
  Df2 = "分母自由度 (df2)",
  df1 = "分子自由度 (df1)",
  df2 = "分母自由度 (df2)",
  Sum_Sq = "平方和 (SS)",
  Mean_Sq = "均方 (MS)",
  RSS = "残差平方和 (RSS)",
  AIC = "AIC 准则 (AIC)",
  N = "样本量 (N)",
  Dropped_NA = "缺失剔除 (Dropped)",
  R2 = "决定系数 (R²)",
  Adj_R2 = "校正决定系数 (Adj R²)",
  Residual_SD = "残差标准误 (s)",
  Overall_P = "模型整体 P 值 (Overall P)",
  Std_Beta = "标准化系数 (Std β*)",
  Partial_r = "偏相关系数 (Partial r)",
  Crude_b = "粗回归系数 (Crude b)",
  Crude_P = "粗回归 P 值 (Crude P)",
  Adj_b = "调整后系数 (Adj b)",
  Adj_P = "调整后 P 值 (Adj P)",
  Pct_Change = "变化率 % (% Change)",
  Note = "混杂判读提示 (Note)",
  Interval_Type = "区间类型 (Interval Type)",
  Fit = "点预测值 (Fit)",
  Lower = "区间下限 (Lower)",
  Upper = "区间上限 (Upper)",
  Width = "区间宽度 (Width)",
  Width_Ratio_PI_CI = "宽度比 (PI/CI Ratio)",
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
  Scenario = "敏感性情景 (Scenario)",
  N_used = "保留样本量 (N)",
  Max_Beta_Pct_Change = "系数最大变化 % (Max %Δβ)",
  Sig_Flip_Vars = "显著性反转变量 (Sig Flip)",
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
  Model_After = "该步后模型",
  Size = "子集大小",
  Variables = "变量组合",
  Cp = "Mallows Cp",
  Cp_Target = "Cp 参照值 (p+1)",
  Best_By = "该准则下最优",
  X_Mean = "x̄ (协变量组均值)",
  Y_Mean = "ȳ (结局组均值)",
  Lxx = "组内 Lxx = Σ(x−x̄)²",
  Lxy = "组内 Lxy = Σ(x−x̄)(y−ȳ)",
  Group_Slope = "斜率 b_i = Lxy/Lxx",
  Common_Slope = "共同斜率 b",
  Common_Intercept = "截距 a_i = ȳ_i − b·x̄_i",
  Scheme = "切分方案",
  Source = "变异来源 (Source)",
  Df_Model = "模型自由度",
  Stat = "统计量 (Stat)",
  Diff_or_Effect = "差值/效应 (Diff)",
  Intercept = "截距 (Intercept)",
  Slope = "斜率 (Slope)",
  Slope_SE = "斜率标准误 (Slope SE)",
  Res_Df = "残差自由度 (Res df)",
  Crude_Diff = "粗差 (Crude)",
  Crude_SE = "粗差 SE",
  Adj_SE = "调整差 SE",
  Diff_Change_Pct = "差值变化 %",
  SE_Change_Pct = "SE 变化 %",
  Cut_Diff = "切组调整差",
  Cut_SE = "切组调整差 SE",
  Cut_minus_Cont = "切组 − 连续",
  Adj_Shift = "调整量 (调整 − 粗)",
  Slope_P = "斜率 P 值 (Slope P)",
  Order_or_Type = "顺序/平方和类型 (Order/Type)",
  Grand_Mean_Base = "总基线均值 (Grand Base)",
  Adj_Mean = "校正均值 (Adj Mean)",
  Adj_Diff = "校正差值 (Adj Diff)",
  Contrast = "对比组 (Contrast)",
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
  Decision = "球形假定结论 (Decision)",
  Stratum = "方差层次 (Stratum)",
  Effect = "效应项 (Effect)",
  P_uncorr = "未校正 P 值 (Uncorr P)",
  P_GG = "GG 校正 P 值 (GG P)",
  P_HF = "HF 校正 P 值 (HF P)",
  Partial_Eta2 = "偏 η² (Partial η²)",
  Time_Contrast = "时点对比 (Time Contrast)",
  Mean_Diff = "均值差 (Mean Diff)",
  Pooled_SE = "合并标准误 (Pooled SE)",
  Paired_SE = "配对标准误 (Paired SE)",
  Paired_t = "配对 t 值 (Paired t)",
  Paired_P_Bonf = "配对 Bonf P (Paired Bonf P)",
  Pooled_RM_SE = "RM合并标准误 (RM SE)",
  Pooled_t = "RM合并 t 值 (RM t)",
  Pooled_P_Bonf = "RM Bonf P (RM Bonf P)",
  Comparison = "组间对比 (Comparison)",
  Satterthwaite_SE = "Satterthwaite SE",
  df_Sat = "Satterthwaite 自由度 (df)",
  CI_95_Sat = "合并 95% CI (Sat CI)",
  Pooled_P = "合并检验 P 值 (Pooled P)",
  CrossSectional_t = "横断面检验量 (Cross t/F)",
  CrossSectional_P = "横断面 P 值 (Cross P)",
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
  names(out) <- mapped
  out
}

#' Return course-slide reference threshold footnote for a given result table
get_table_footnote <- function(tbl_name, res = NULL) {
  if (tbl_name %in% c("flagged_points", "top_influential", "all_obs_diagnostics", "thresholds_summary")) {
    cut_df <- if (!is.null(res) && !is.null(res$meta$cutoffs)) res$meta$cutoffs else NULL
    if (!is.null(cut_df)) {
      return(sprintf(
        "参考界值（按课件标准，结合当前样本动态计算）：① 杠杆值 h_ii > 2(p+1)/n = %.4f 为初步提示线、> 3(p+1)/n = %.4f 为高杠杆警戒线（平均杠杆 (p+1)/n）；② 外部学生化残差 |rstudent| > 2 提示离群、> 3 为强异常（内部学生化残差 rstandard 标准相同）；③ Cook 距离 D_i > 4/(n-p-1) = %.4f 为初步筛选门槛、D_i > 1 为高度警戒（部分教材亦参考 > 0.5）；④ |DFFITS| > %.4f (= 2*sqrt((p+1)/n))。注：界值只用于标出可疑观测并做敏感性分析，不可仅凭阈值机械删点。",
        cut_df$Cutoff[3], cut_df$Cutoff[4], cut_df$Cutoff[5], cut_df$Cutoff[6]
      ))
    }
    return("参考界值（按课件标准）：杠杆值 > 2(p+1)/n（提示）或 > 3(p+1)/n（警戒）；内/外学生化残差 |r| > 2（提示）或 > 3（强异常）；Cook 距离 > 4/(n-p-1)（筛选）或 > 1（高度警戒）；|DFFITS| > 2*sqrt((p+1)/n)。")
  }
  if (tbl_name %in% c("sphericity_test", "rm_anova_table")) {
    if (isTRUE(res$tables$sphericity_test$Time_Levels == 2)) {
      return("两时点只有一个差值，无需检验球形性。直接读时间及其交互项的未校正检验。")
    }
    return("Mauchly 球形检验显著时，时间和时间与组别的交互采用 Greenhouse–Geisser 校正。该校正不作用于组间主效应。")
  }
  if (tbl_name %in% c("group_slopes", "ancova_effect_compare") && isTRUE(res$meta$nonparallel)) {
    return("斜率平行性检验显著。共同斜率结果只作对照，实际组间差请查看含交互项的模型及共同取值范围。")
  }
  notes <- c(
    collinearity_vif = "方差膨胀因子低于 5、介于 5 和 10、达到 10，依次为课堂参考的低、中、高三档。多自由度项查看表中按自由度换算的等效值。",
    assumption_tests = "各检验分别针对模型形式、残差分布、方差及序列相关等问题。结合残差图判断。Durbin–Watson 检验只在行序有意义时解释，接近 2 也不能证明独立。",
    crude_vs_adjusted = "粗系数远离零时，可按 10% 的相对变化筛查值得解释的调整效应。混杂判断还需要考虑变量的时间顺序和专业关系。",
    typeI_vs_typeIII = "Ⅰ 型平方和受入模顺序影响。Ⅲ 型在给定其余项后检验该项，这里使用和为零的对比编码。若有交互，继续报告各水平下的简单效应。",
    group_slopes = "各组斜率为组内离差乘积和除以自变量离差平方和。分别将分子和分母跨组求和后再相除，得到共同斜率。调整均值按相同的协变量取值计算。",
    ancova_effect_compare = "对照同一组别差调整前后的点估计和标准误。点估计变化可能来自基线不平衡，标准误变小表示估计精度提高。切组列是把协变量分组后的结果。",
    parallelism_test = "用分组与协变量的交互检验各组斜率是否相同。交互显著时报告随协变量变化的组间差。未显著时仍须结合散点图和各组拟合线。",
    得分系数 = "每一列对应一条得分方程。按分析时相同的中心化或标准化方式处理指标后，逐项乘系数并相加。",
    相关载荷 = "每一格是原指标与相应成分得分的相关系数。它与单位特征向量的数值通常不同。",
    原量纲回归对照 = "每一行都是回到原始指标单位后的模型，可用同一组原始取值验算预测。R² 是样本内决定系数。",
    共同度与归属 = "共同度反映所保留公因子解释的方差比例。交叉载荷指一项在至少两个因子上达到所设阈值。斜交解须计入因子间相关。",
    极大似然拟合检验 = "原假设为指定因子数的模型足以重现总体相关结构。显著时结合残差、共同度及增加因子后的解释判断。",
    分类结果 = "类别编号只用于标记。轮廓系数越接近 1，归属通常越清晰。负值提示该对象可能更接近其他类。",
    各法考核 = "错判率按已归类的记录计算。覆盖率为已归类数除以应考核数。",
    实际与判定交叉表 = "每行是实际组别，每列是判定组别。二分类中按当前组序把第二组作为阳性。",
    训练集界值对照 = "各行均使用训练集的后验概率。按平均损失最小或两类错判率中较高者最小选界值。这里只供比较，不改变主规则。"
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
