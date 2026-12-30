## 两门课程的 Shiny 工作台。
.table_cn_labels <- c(
  model_fit = "模型整体拟合指标",
  coefficients = "回归系数、标准化系数 b* 与偏相关",
  crude_vs_adjusted = "单因素与多因素回归系数对比",
  drop1_partial_F = "偏 F 检验（逐项删除）",
  backward_steps = "向后剔除步骤记录",
  model_comparison = "候选模型与 AIC 对比",
  prediction_CI_vs_PI = "总体均值的 95% 置信区间与个体的 95% 预测区间",
  descriptive_stats = "描述性统计量",
  correlation_matrix = "Pearson 相关系数矩阵",
  selection_summary = "变量筛选方法对比（向前 / 向后 / 逐步 / 最优子集）",
  selection_steps_p = "变量进出模型的过程（偏 F 检验）",
  best_subsets = "最优子集回归（调整 R²、Cp、AIC、BIC）",
  partial_cor_matrix = "偏相关系数矩阵（控制其余变量）",
  partial_cor_p = "偏相关系数 P 值矩阵",
  ttest_glm_equivalence = "方差齐性检验及两组 t 检验与回归结果的对照",
  common_slope_calc = "共同斜率和各组截距的计算",
  cut_vs_continuous = "连续变量分组前后的 AIC 比较",
  cut_group_summary = "不同切点下的各组描述统计",
  cut_oneway_anova = "连续变量分组后的单因素方差分析",
  cut_dummy_coefficients = "分组形式的哑变量系数",
  continuous_coefficients = "连续形式的回归系数",
  assumption_tests = "回归假设检验汇总",
  thresholds_summary = "异常值与强影响点判断阈值（参考课件标准）",
  flagged_points = "异常值、高杠杆点和强影响点清单",
  top_influential = "Cook 距离最大的观测点",
  sensitivity_deletion = "强影响点剔除前后敏感性分析",
  collinearity_vif = "多重共线性 VIF 与容忍度",
  robust_HC3_vs_OLS = "普通标准误与稳健标准误（HC）对比",
  wls_coefficients = "加权最小二乘 (WLS) 系数估计",
  ridge_comparison = "岭回归与普通最小二乘回归对比",
  all_obs_diagnostics = "全部观测点的诊断结果",
  group_summary = "各组描述统计（含协变量组均值）",
  type3_anova = "Type III 方差分析表",
  adjusted_means = "调整后均值与 95% CI（协变量固定于总均值）",
  adjusted_tukey_pairwise = "调整后均值的多重比较",
  adjusted_multiple_comparisons = "调整后均值的多重比较",
  model_coefficients = "GLM 模型系数估计",
  parallelism_test = "斜率平行性检验（组别与协变量的交互作用）",
  group_slopes = "各组斜率与共同斜率的计算",
  ancova_effect_compare = "调整协变量前后的组间差异",
  ancova_model_fit = "协变量不同处理方式下的模型拟合对比",
  typeI_vs_typeIII = "Ⅰ 型顺序平方和与 Ⅲ 型偏平方和",
  cell_means = "各因素水平组合的均值与标准差",
  simple_effects = "简单效应检验",
  sum_contrast_coefs = "效果编码 (contr.sum) 模型系数",
  treatment_contrast_coefs = "参考编码 (contr.treatment) 模型系数",
  anova_table = "方差分析表",
  dummy_coefficients = "哑变量系数与 95% CI",
  block_vs_noblock = "纳入区组前后误差与 R² 对比",
  tukey_hsd = "Tukey HSD 事后两两比较",
  design_matrix_head = "哑变量设计矩阵（前 8 行）",
  group_descriptive = "各组基线 / 终点 / 差值描述统计",
  unadjusted_vs_diff_tests = "基线值、终点值与变化量的组间比较",
  parallelism_and_slopes = "斜率平行性检验与各组斜率",
  ancova_coefficients = "ANCOVA 平行模型系数",
  centered_coefficients = "基线中心化后模型系数",
  type1_vs_drop1_comparison = "Ⅰ 型顺序检验与偏 F 检验",
  adjusted_pairwise_diff = "校正均值的组间差与 95% 置信区间",
  sphericity_test = "Mauchly 球形检验与 GG/HF ε",
  rm_anova_table = "重复测量方差分析总表（含 GG/HF 校正 P）",
  simple_effects_time_by_group = "简单效应（同一组内比较各时点）",
  simple_effects_group_by_time = "简单效应（同一时点比较各组）"
)

# 按查表用途归类。只返回每张表的组名，保留原表键和顺序供切换、问答引用。
exam_table_groups <- function(fields, module) {
  patterns <- switch(module,
    pca = c(得分与排名 = "个体得分|分组得分|得分协方差|排名|综合权重",
            数据与检验 = "描述统计|适用性|分析尺度|多元正态|行号对照",
            矩阵与变换 = "^(偏?相关阵|协方差阵|离差阵|矩阵)|线性组合|组合权重|二维旋转",
            回归对照 = "回归|含结局"),
    fa = c(因子得分 = "得分",
           数据与检验 = "描述统计|适用性|^偏?相关阵|行号对照",
           提取与拟合 = "特征值|提取|迭代|约化|拟合|平行分析",
           旋转与矩阵 = "旋转|因子相关|结构载荷|共同部分|再生|残差"),
    cluster = c(方法比较 = "方法|类数比较|敏感性",
                聚类过程 = "合并|平方和|损失|初始|修改",
                距离与相似性 = "距离|邻|直径|相似|坐标|复算|行号对照"),
    da = c(个案判别 = "个案|待判|后验|行号对照",
           分组与检验 = "先验|协方差|均值向量|距离检验|分布诊断",
           指标筛选 = "单指标|进出|入选|剔除|指标组合",
           判别函数 = "典则|^LDA|^QDA|距离差函数"),
    classify = c(判别规则 = "权重|条件概率|Logistic"),
    hw1 = c(变量筛选 = "drop1|backward|comparison|selection|subsets",
            描述与相关 = "descriptive|correlation|partial_cor"),
    hw2 = c(影响点 = "thresholds|flagged|influential|sensitivity|删点|all_obs",
            模型调整 = "robust|wls|ridge"),
    hw3_glm_ancova = , hw4_ancova = c(斜率与系数 = "parallelism|slopes|coefficients|模型系数",
                                       组间比较 = "^adjusted|effect_compare|分层组间差"),
    character()
  )
  groups <- rep("主要结果", length(fields))
  for (name in names(patterns)) groups[grepl(patterns[[name]], fields)] <- name
  groups
}

.label_for <- function(nm) {
  if (nm %in% names(.table_cn_labels)) paste0(.table_cn_labels[[nm]], " [", nm, "]") else nm
}

.build_kpis <- function(r) {
  mod <- r$module
  if (mod %in% mv_modules) {
    meta <- r$meta
    val <- function(x, fmt = "%s") if (!length(x) || is.na(x)) "—" else sprintf(fmt, x)
    card <- function(name, value, glyph, color = "primary") {
      list(title = name, value = value, icon = glyph, color = color)
    }
    if (mod == "fa" && identical(meta$valid, FALSE)) {
      return(list(card("有效样本数", val(meta$n), "users"),
                  card("KMO", val(meta$kmo, "%.3f"), "project-diagram"),
                  card("拟合因子数", val(meta$k), "layer-group"),
                  card("解的状态", "需调整，未评分", "exclamation-triangle", "warning")))
    }
    if (mod == "cluster") {
      return(list(card("聚类对象数", val(meta$n), "layer-group"),
                  card("类别数", val(meta$k), "sitemap", "success"),
                  card("各类规模", val(meta$sizes), "users"),
                  card("平均轮廓系数", val(meta$silhouette, "%.3f"), "chart-bar", "warning")))
    }
    if (mod %in% c("da", "classify")) {
      return(list(card("训练集大小", val(meta$n), "users"),
                  card("组数 / 入模指标数", paste(meta$k, meta$p, sep = " / "), "layer-group"),
                  card("回代错判率", val(100 * meta$error, "%.2f%%"), "exchange-alt", "warning"),
                  card("验证错判率", val(100 * meta$validation_error, "%.2f%%"), "check", "success")))
    }
    return(list(card("有效样本数", val(meta$n), "users"),
                card("KMO", val(meta$kmo, "%.3f"), "project-diagram"),
                card(if (mod == "pca") "保留主成分" else "保留因子", val(meta$k), "layer-group", "success"),
                card("累计解释率", val(meta$explained, "%.2f%%"), "chart-bar", "warning")))
  }
  if (mod == "hw1") {
    mf <- r$tables$model_fit
    pr <- r$tables$prediction_CI_vs_PI
    return(list(
      list(title = if (mf$Dropped_NA > 0) sprintf("样本量（因缺失排除 %d 条）", mf$Dropped_NA) else "样本量", value = as.character(mf$N), color = "primary", icon = "users"),
      list(title = sprintf("决定系数 R² (校正 %.4f)", mf$Adj_R2), value = sprintf("%.4f", mf$R2), color = "info", icon = "chart-line"),
      list(title = sprintf("整体检验（F = %.2f，残差标准差 %.3f）", mf$F_stat, mf$Residual_SD), value = p_phrase(mf$Overall_P), color = .sig_color(mf$Overall_P), icon = "check"),
      list(title = sprintf("预测区间与置信区间宽度比（预测值 %.3f）", pr$Fit[1]), value = sprintf("%.2f 倍", pr$Width_Ratio_PI_CI[2]), color = "warning", icon = "arrows-alt-h")
    ))
  }
  if (mod == "hw2") {
    th <- r$tables$thresholds_summary
    n_cook <- th$Exceed_Count[grepl("Cook", th$Metric)][1]
    n_out <- th$Exceed_Count[th$Formula_Ref == "|t_i| > 2"][1]
    vf <- r$tables$collinearity_vif
    max_vif <- if (!is.null(vf)) max(vf$Adj_GVIF_Sq, na.rm = TRUE) else NA_real_
    sens <- r$tables$sensitivity_deletion[-1, , drop = FALSE]
    any_flip <- any(sens$Sig_Flip_Vars != "无(显著性未反转)", na.rm = TRUE)
    change <- sens$Max_Beta_Pct_Change[is.finite(sens$Max_Beta_Pct_Change)]
    change_label <- if (length(change)) sprintf("系数最大变化 %.1f%%", max(change)) else "无法计算相对变化"
    return(list(
      list(title = "Cook 距离超界 / 外学生化残差绝对值 > 2", value = sprintf("%d 个 / %d 个", n_cook, n_out),
           color = if (n_cook > 0) "danger" else "success", icon = "exclamation-triangle"),
      list(title = paste("删点后 P 值 ·", change_label),
           value = if (!nrow(sens)) "无法比较" else if (any_flip) "跨过 0.05" else "未跨 0.05",
           color = if (any_flip) "warning" else "info", icon = "balance-scale"),
      list(title = "最大方差膨胀因子（VIF）",
           value = if (is.na(max_vif)) "单变量" else sprintf("%.2f", max_vif),
           color = if (!is.na(max_vif) && max_vif >= 10) "danger" else "info", icon = "project-diagram"),
      list(title = sprintf("样本量（最大 Cook 距离 %.4f）", r$tables$top_influential$Cooks_D[1]),
           value = as.character(nrow(r$tables$all_obs_diagnostics)),
           color = "primary", icon = "microscope")
    ))
  }
  if (mod %in% c("hw4_ancova", "hw3_glm_ancova") && isTRUE(r$meta$nonparallel)) {
    comparisons <- r$tables[["协变量分层组间差"]]
    return(list(
      list(title = "样本量", value = r$meta$n, color = "primary", icon = "users"),
      list(title = "斜率平行性", value = p_phrase(r$meta$par_p), color = "warning", icon = "sliders-h"),
      list(title = "解读依据", value = "含交互项的模型", color = "info", icon = "chart-line"),
      list(title = "组间比较", value = if (is.null(comparisons)) "无共同范围" else "按协变量取值", color = "primary", icon = "layer-group")
    ))
  }
  if (mod == "hw4_ancova") {
    un <- r$tables$unadjusted_vs_diff_tests
    par_p <- r$tables$parallelism_test$P_fmt[2]
    pairs <- r$tables$adjusted_pairwise_diff
    if (nrow(pairs) > 1L) {
      overall <- r$tables$type1_vs_drop1_comparison[3, ]
      return(list(
        list(title = "斜率平行性", value = p_phrase(par_p), color = "info", icon = "sliders-h"),
        list(title = "未调整基线的终点组间检验", value = p_phrase(un$P_fmt[2]), color = "primary", icon = "exchange-alt"),
        list(title = sprintf("校正后组间 F = %.3f", overall$F_value),
             value = p_phrase(overall$P_fmt), color = .sig_color(overall$P_fmt), icon = "chart-line"),
        list(title = "Holm 校正后 P < 0.05", value = sprintf("%d / %d 对", sum(pairs$Holm_P < .05), nrow(pairs)),
             color = "info", icon = "layer-group")
      ))
    }
    pd <- pairs[1, ]
    return(list(
      list(title = "斜率平行性检验", value = p_phrase(par_p), color = if (isTRUE(.p_num(par_p) < 0.05)) "danger" else "success", icon = "sliders-h"),
      list(title = paste0("校正后组间差 (", pd$Contrast, ")"), value = sprintf("%.3f", pd$Adj_Diff), color = "primary", icon = "ruler-horizontal"),
      list(title = sprintf("ANCOVA 检验 (95%%CI %.2f~%.2f)", pd$CI_low, pd$CI_high), value = p_phrase(pd$P_fmt), color = .sig_color(pd$P_fmt), icon = "check-double"),
      list(title = paste0("未校正终点 (基线 ", p_phrase(un$P_fmt[1]), ")"), value = p_phrase(un$P_fmt[2]), color = .sig_color(un$P_fmt[2], "warning"), icon = "exchange-alt")
    ))
  }
  if (mod == "hw4_rm_anova") {
    sp <- r$tables$sphericity_test
    rm <- r$tables$rm_anova_table
    i_row <- rm[grepl(":", rm$Effect), , drop = FALSE]
    t_row <- rm[rm$Stratum == "受试者内 (Within)" & !grepl(":|误差", rm$Effect), , drop = FALSE][1, ]
    focus_row <- if (nrow(i_row) == 1L) i_row else t_row
    corrected <- isTRUE(r$meta$use_gg)
    p <- if (corrected) focus_row$P_GG else focus_row$P_uncorr
    label <- if (nrow(i_row)) "组别 × 时间" else "时间主效应"
    return(list(
      list(title = "Mauchly 球形检验", value = if (sp$Time_Levels == 2) "无需检验" else p_phrase(sp$Mauchly_P),
           color = if (corrected) "warning" else "primary", icon = "circle-notch"),
      list(title = "受试者内检验", value = if (corrected) sprintf("GG ε = %.4f", sp$GG_epsilon) else "未校正", color = "info", icon = "wave-square"),
      list(title = label, value = p_phrase(p), color = .sig_color(p, "primary"), icon = "layer-group"),
      list(title = paste0("偏 η²（", sp$Time_Levels, " 个时点）"), value = sprintf("%.4f", focus_row$Partial_Eta2), color = "teal", icon = "tachometer-alt")
    ))
  }
  if (mod == "hw3_glm_ancova") {
    ef <- r$tables$ancova_effect_compare; ft <- r$tables$ancova_model_fit
    ta <- r$tables$type3_anova
    pp <- r$meta$par_p
    sd_pct <- 100 * (ft$Residual_SD[2] / ft$Residual_SD[1] - 1)
    return(list(
      list(title = "斜率平行性检验", value = p_phrase(pp),
           color = if (isTRUE(pp < 0.05)) "danger" else "success", icon = "sliders-h"),
      list(title = "共同斜率 b", value = sprintf("%.4f", r$meta$common_b), color = "info", icon = "chart-line"),
      list(title = sprintf("调整后组间 F = %.2f", ta$F_value[1]), value = p_phrase(ta$P_fmt[1]),
           color = .sig_color(ta$P_fmt[1]), icon = "check-double"),
      list(title = sprintf("残差 SD %.3f → %.3f", ft$Residual_SD[1], ft$Residual_SD[2]),
           value = sprintf("%+.1f%%", sd_pct), color = if (sd_pct < 0) "success" else "warning", icon = "compress-alt")
    ))
  }
  if (mod == "hw3_cut") {
    cc <- r$tables$cut_vs_continuous
    ib <- which.min(cc$AIC)
    return(list(
      list(title = "AIC 最优形式", value = cc$Method[ib], color = if (ib == 1L) "success" else "warning", icon = "trophy"),
      list(title = "连续形式 AIC", value = sprintf("%.3f", cc$AIC[1]), color = "info", icon = "chart-line"),
      list(title = "最佳分组形式 AIC", value = sprintf("%.3f", min(cc$AIC[-1])), color = "info", icon = "layer-group"),
      list(title = "ΔAIC (分组最优 − 连续)", value = sprintf("%+.3f", min(cc$AIC[-1]) - cc$AIC[1]), color = "primary", icon = "balance-scale")
    ))
  }
  fit_main <- r$models[[1]]
  sm3 <- summary(fit_main)
  design <- if (mod == "hw3_factorial") {
    "析因设计"
  } else if (!is.null(r$tables$block_vs_noblock)) {
    "随机区组设计"
  } else "单因素模型"
  list(
    list(title = "模型类型", value = design, color = "primary", icon = "cubes"),
    list(title = sprintf("决定系数 R² (校正 %.4f)", sm3$adj.r.squared), value = sprintf("%.4f", sm3$r.squared), color = "info", icon = "chart-bar"),
    list(title = sprintf("残差标准误 s (df = %d)", stats::df.residual(fit_main)), value = sprintf("%.4f", sm3$sigma), color = "success", icon = "bullseye"),
    list(title = "有效样本量 N", value = as.character(stats::nobs(fit_main)), color = "navy", icon = "users")
  )
}

.plot_cn_labels <- c(
  diag_4panel     = "回归诊断四联图",
  diag_influence  = "异常值 / 高杠杆 / 强影响点诊断图",
  diag_ridge      = "岭迹图与 GCV 曲线",
  hw1_effects     = "标准化回归系数与调整前后的回归系数",
  hw1_ci_pi       = "总体均值的置信区间与个体的预测区间（95%）",
  hw3_parallel    = "各组斜率（虚线）与共同斜率（实线）",
  hw4_parallel    = "各组斜率（虚线）与共同斜率（实线）",
  hw3_adj_means   = "调整前后各组均值与 95% CI",
  hw3_group       = "各组分布 / 区组轨迹",
  hw3_interaction = "析因交互作用图",
  hw3_cut         = "连续变量分组前后的拟合曲线",
  hw4_ancova      = "调整基线前后的组间比较",
  hw4_rm          = "重复测量均值轨迹与差值方差"
)

## Inputs that define each module's result (used to flag stale results)
.cfg_ids <- list(
  common     = c("data_src", "sample_file", "xlsx_sheet", "zip_member", "spss_labels", "file_encoding", "has_header"),
  hw1        = c("reg_y", "reg_x", "hw1_alpha_in", "hw1_alpha", "hw1_prediction"),
  hw2        = c("reg_y", "reg_x", "hw2_id", "hw2_hc", "hw2_exclude"),
  hw3        = c("hw3_mode", "hw3_y", "hw3_ref", "hw3_factors", "hw3_block", "hw3_covar",
                 "hw3_cutx", "hw3_breaks", "hw3_right", "hw3_covcut", "hw3_covcut_breaks"),
  hw4_ancova = c("anc_y", "anc_base", "anc_group", "anc_ref"),
  hw4_rm     = c("rm_shape", "rm_id", "rm_between", "rm_ref", "rm_wide_cols", "rm_dv", "rm_within", "rm_time_levels")
)

.p_num <- function(p) {
  if (is.numeric(p)) return(p[1])
  suppressWarnings(as.numeric(gsub("[^0-9.eE-]", "", as.character(p)[1])))
}
.sig_color <- function(p, sig = "success", ns = "secondary") {
  v <- .p_num(p)
  if (length(v) == 0 || is.na(v)) "secondary" else if (v < 0.05) sig else ns
}

## selectize with dropdown attached to <body> so it is not clipped by the scrolling settings panel
.sel <- function(id, label, choices = NULL, selected = NULL, multiple = FALSE, ...) {
  selectizeInput(id, label, choices = choices, selected = selected, multiple = multiple,
                 options = c(list(dropdownParent = "body"), list(...)))
}
.step <- function(n, txt) div(class = "cfg-step", span(class = "cfg-num", n), txt)

exam_ui <- function() dashboardPage(
  title = "应用多元分析方法与应用线性回归",
  help = NULL,
  dark = NULL,
  scrollToTop = FALSE,
  header = dashboardHeader(
    title = dashboardBrand(title = "统计分析", color = NULL), titleWidth = "210px",
    fixed = TRUE,
    leftUi = tags$li(class = "dropdown current-method", textOutput("current_method", inline = TRUE)),
    rightUi = tags$li(class = "nav-item dropdown d-flex align-items-center pr-3", uiOutput("header_badge_ui"))
  ),
  sidebar = dashboardSidebar(
    skin = "light", width = "210px", minified = FALSE, expandOnHover = FALSE,
    status = "primary",
    elevation = 0,
    collapsed = FALSE,
    sidebarMenu(
      id = "sidebar_nav",
      sidebarHeader("应用多元分析方法"),
      menuItem("主成分与主成分回归", tabName = "pca", icon = icon("chart-line"), selected = TRUE),
      menuItem("因子分析", tabName = "fa", icon = icon("layer-group")),
      menuItem("聚类分析", tabName = "cluster", icon = icon("sitemap")),
      menuItem("判别分析", tabName = "da", icon = icon("project-diagram")),
      menuItem("分类与 Logistic 补充", tabName = "classify", icon = icon("list")),
      sidebarHeader("应用线性回归"),
      menuItem("多重线性回归", tabName = "hw1", icon = icon("sliders-h")),
      menuItem("回归诊断", tabName = "hw2", icon = icon("stethoscope")),
      menuItem("一般线性模型", tabName = "hw3", icon = icon("cubes")),
      menuItem("协方差分析", tabName = "hw4_ancova", icon = icon("balance-scale")),
      menuItem("重复测量方差分析", tabName = "hw4_rm", icon = icon("wave-square"))
    )
  ),
  body = dashboardBody(
    tags$head(tags$link(rel = "icon", href = "data:,"),
              includeCSS(exam_resource("www", "exam.css")),
              includeScript(exam_resource("www", "reading.js")),
              includeScript(exam_resource("www", "question.js"))),
    htmltools::attachDependencies(.qa_ui("qa"), htmltools::htmlDependency(
      name = "exam-markdown", version = "1.0.0",
      src = c(file = normalizePath(exam_resource("www", "qa-markdown"))),
      script = c("markdown-it.min.js", "katex.min.js", "texmath.js"),
      stylesheet = "katex.min.css"
    )),
    fluidRow(
      ## ---------------- Left: settings panel ----------------
      column(
        width = 3, class = "config-col",
        box(
          title = NULL, width = 12, status = NULL, solidHeader = FALSE, class = "cfg-card",
          collapsible = FALSE,
          div(class = "setting-scroll",
          div(class = "small-method",
          pickerInput("module", NULL, choices = exam_modules, selected = "pca",
                      options = list(container = "body"))),
          .step("1", "数据"),
          div(class = "seg", radioGroupButtons("data_src", NULL,
              choices = c("内置示例" = "sample", "上传文件" = "upload"),
              selected = "sample", size = "sm", justified = TRUE)),
          conditionalPanel("input.data_src == 'sample'",
            pickerInput("sample_file", NULL, choices = exam_samples, selected = exam_defaults[["pca"]],
                        options = list(`live-search` = TRUE, container = "body")),
            checkboxInput("switch_sample", "切换方法时载入本章示例", TRUE)),
          conditionalPanel("input.data_src == 'upload'",
            fileInput("file_in", NULL, buttonLabel = "浏览", placeholder = "SPSS / Excel / CSV / ZIP …",
                      accept = paste0(".", c(exam_ext, "zip"))),
            uiOutput("zip_ui"),
            tags$details(tags$summary("工作表、表头与编码"),
              numericInput("xlsx_sheet", "Excel 工作表编号", 1, min = 1, step = 1),
              checkboxInput("has_header", "首行为列名（文本及 Excel）", TRUE),
              selectInput("file_encoding", "文本及 SPSS 编码",
                          c("自动识别" = "auto", "UTF-8", "GB18030")))),
          uiOutput("spss_ui"),
          uiOutput("source_note"), uiOutput("working_note"),
          .step("2", "变量与参数"),
          conditionalPanel("['pca','fa','cluster','da','classify'].includes(input.module)",
            .sel("mv_id", "对象标识（可选）", c("用行号" = "")),
            tags$details(
              tags$summary("解读对象 · ", textOutput("subject_caption", inline = TRUE)),
              selectInput("mv_subject", "解读中的称呼",
                          c("自动识别" = "", setdiff(.exam_units$subject, c("指标", "变量"))),
                          selectize = FALSE)),
            conditionalPanel("['da','classify'].includes(input.module)",
              .sel("mv_group", "已知分组"), uiOutput("group_key")),
            .sel("mv_vars", "分析指标（按选取顺序）", multiple = TRUE, plugins = list("remove_button")),
            div(class = "report-toolbar",
                actionButton("all_num", "全选数值指标", class = "btn-xs btn-soft"),
                actionButton("clear_vars", "清空", class = "btn-xs btn-soft"),
                actionButton("reset_vars", "恢复初选", class = "btn-xs btn-soft")),
            textInput("mv_exclude", "排除行号（可选）", placeholder = "例如 3,12-15"),
            uiOutput("method_controls")),
          conditionalPanel(
            "input.module == 'hw1' || input.module == 'hw2'",
            .sel("reg_y", "因变量 Y"),
            .sel("reg_x", "自变量 X（可多选）", multiple = TRUE)
          ),
          conditionalPanel(
            "input.module == 'hw1'",
            fluidRow(
              column(6, numericInput("hw1_alpha_in", "引入阈值 α入", value = 0.05, min = 0.01, max = 0.50, step = 0.01)),
              column(6, numericInput("hw1_alpha", "剔除阈值 α出", value = 0.10, min = 0.01, max = 0.50, step = 0.01))
            ),
            textInput("hw1_prediction", "预测点（按自变量顺序，留空用均值或参考组）", placeholder = "例如 52,24"),
            div(class = "cfg-hint", "按 P 值筛选变量时，低于引入阈值才考虑加入，高于剔除阈值才考虑移出。课堂常用的两个阈值分别为 0.10 和 0.15。")
          ),
          conditionalPanel(
            "input.module == 'hw2'",
            .sel("hw2_id", "观测 ID 列（可选）", choices = c("(使用行号)" = "")),
            .sel("hw2_hc", "稳健标准误类型", choices = c("HC3", "HC0", "HC1", "HC2"), selected = "HC3"),
            textInput("hw2_exclude", "排除观测行号", value = "", placeholder = "如 149,150"),
            div(class = "cfg-hint", "也可以运行后在“影响点”页选中要排除的行，再点“剔除选中行并重跑”。")
          ),
          conditionalPanel(
            "input.module == 'hw3'",
            div(class = "seg", radioGroupButtons("hw3_mode", "分析类型",
                choices = c("一般线性模型" = "glm", "分组前后比较" = "cut"), selected = "glm", size = "sm")),
            .sel("hw3_y", "因变量 Y")
          ),
          conditionalPanel(
            "input.module == 'hw3' && input.hw3_mode == 'cut'",
            .sel("hw3_cutx", "要切分的连续变量 X"),
            textInput("hw3_breaks", "切点（同一方案用逗号分隔，多套方案用分号分隔）", value = "", placeholder = "如 24; 24,28"),
            div(class = "seg", radioGroupButtons("hw3_right", "区间闭合",
                choices = c("(a, b]  右闭" = "TRUE", "[a, b)  左闭" = "FALSE"), selected = "TRUE", size = "sm")),
            div(class = "cfg-hint", "留空时分别按中位数分两组、按三分位数分三组。结果会列出各组的均值，并用 AIC 比较分组前后的模型。")
          ),
          conditionalPanel(
            "input.module == 'hw3' && input.hw3_mode == 'glm'",
            .sel("hw3_factors", "分类因子（1 或 2 个）", multiple = TRUE, maxItems = 2),
            textInput("hw3_ref", "第 1 因子的参考组（可选）", value = ""),
            .sel("hw3_block", "区组变量（可选，仅单因子）", choices = c("(无)" = "")),
            .sel("hw3_covar", "连续协变量（可选，仅单因子）", choices = c("(无)" = "")),
            conditionalPanel(
              "input.hw3_covar != ''",
              div(class = "seg", radioGroupButtons("hw3_covcut", "协变量切组对比",
                choices = c("不做" = "none", "三分位数 3 组" = "auto", "自定义切点" = "manual"),
                selected = "none", size = "sm")),
              conditionalPanel("input.hw3_covcut == 'manual'",
                textInput("hw3_covcut_breaks", "协变量切点（逗号分隔）", value = "", placeholder = "例：45, 60"))
            ),
            div(class = "cfg-hint", "析因设计选两个分类因子。随机区组设计选一个因子和区组变量。要调整基线等连续变量，选一个因子和连续协变量。")
          ),
          conditionalPanel(
            "input.module == 'hw4_ancova'",
            .sel("anc_y", "终点结局 Y"),
            .sel("anc_base", "基线协变量"),
            .sel("anc_group", "分组变量"),
            textInput("anc_ref", "参考组（可选）", value = "")
          ),
          conditionalPanel(
            "input.module == 'hw4_rm'",
            div(class = "seg", radioGroupButtons("rm_shape", "数据格式", choices = c("宽表" = "wide", "长表" = "long"),
                              status = "default", size = "sm", justified = TRUE)),
            .sel("rm_id", "受试者 ID 列"),
            .sel("rm_between", "组间因素（单组留空）", choices = c("(无，单组)" = "")),
            textInput("rm_ref", "组间参考水平（可选）", value = ""),
            conditionalPanel(
              "input.rm_shape == 'wide'",
              .sel("rm_wide_cols", "各时点列（按时间先后选择）", multiple = TRUE)
            ),
            conditionalPanel(
              "input.rm_shape == 'long'",
              .sel("rm_dv", "结局变量"),
              .sel("rm_within", "时点 / 条件变量"),
              textInput("rm_time_levels", "时点顺序（逗号分隔，可选）", placeholder = "按原始值填写，如 0,3,6"),
              div(class = "cfg-hint", "留空时按因子水平排序。其他类型按时点在数据中首次出现的顺序排列。")
            )
          ),

          ),
          div(class = "run-bar",
          actionButton("run_btn", "运行分析", title = "Ctrl / ⌘ + Enter", class = "btn-block"),
          uiOutput("run_status_ui"))
        )
      ),

      ## ---------------- Right: results ----------------
      column(
        width = 9, class = "result-col",
        uiOutput("status_banner"),
        fluidRow(
          tabBox(
            id = "main_tabs", width = 12, status = NULL, solidHeader = FALSE, type = "tabs", collapsible = FALSE,
            tabPanel("卷面答案", value = "report",
              conditionalPanel("output.show_answer", uiOutput("report_ui"))),
            tabPanel("统计表", value = "tables",
              uiOutput("tables_ui"), DTOutput("result_table"), uiOutput("table_note")),
            tabPanel("图形", value = "plots", uiOutput("plots_ui")),
            tabPanel("题型提示", value = "guide", uiOutput("guide_ui")),
            tabPanel("R 代码", value = "code", uiOutput("code_ui")),
            tabPanel(tagList("暂存", span(class = "shelf-count", `aria-hidden` = "true")), value = "saved",
              div(id = "history-shelf",
                p(id = "shelf-empty", "在卷面答案中点「暂存本题」，换题后可回到这里继续写。"),
                div(id = "shelf-controls", hidden = "hidden",
                    tags$select(id = "saved-choice", 'aria-label' = "选择暂存题目"),
                    reader_button("remove", "移除本题")),
                div(id = "saved-reader"))),
            tabPanel(
              title = "影响点", value = "obs",
              box(
                title = "各观测点的残差、杠杆值和 Cook 距离",
                width = 12, status = NULL, maximizable = TRUE, collapsible = FALSE,
                footer = uiOutput("obs_footnote_ui"),
                fluidRow(
                  column(6, div(class = "seg d-inline-block", radioGroupButtons("obs_filter", NULL,
                                              choices = c("仅超阈值点" = "flagged", "全部观测" = "all"),
                                              status = "default", size = "sm"))),
                  column(6, class = "text-right",
                         actionButton("drop_selected_btn", "剔除选中行并重跑", icon = icon("filter"), class = "btn btn-sm btn-soft-danger"),
                         actionButton("reset_exclude_btn", "恢复全样本", icon = icon("undo"), class = "btn btn-sm btn-soft ml-1"))
                ),
                br(),
                uiOutput("thresholds_banner_ui"),
                DTOutput("obs_diag_dt")
              )
            ),
            tabPanel(
              title = "数据预览", value = "data",
              box(
                title = "当前数据集前 100 行与变量结构", width = 12, status = NULL, collapsible = FALSE,
                uiOutput("augment_ui"),
                h5("变量字典"), DTOutput("dictionary_dt"),
                hr(), h5("当前数据"), DTOutput("data_head_dt"),
                hr(),
                tags$details(
                  tags$summary(tags$strong("展开查看 str() 变量类型")),
                  verbatimTextOutput("data_str")
                )
              )
            )
          )
        )
      )
    )
  )
)

exam_server <- function(input, output, session) {
  observeEvent(input$sidebar_nav, {
    if (input$sidebar_nav %in% exam_modules && !identical(input$module, input$sidebar_nav)) {
      updatePickerInput(session, "module", selected = input$sidebar_nav)
    }
  }, ignoreInit = TRUE)
  observeEvent(input$module, {
    last_error(NULL)
    if (!identical(run_cfg()$module, input$module)) res_store(NULL)
    if (!identical(input$sidebar_nav, input$module)) updateTabItems(session, "sidebar_nav", selected = input$module)
    if (isTRUE(input$switch_sample) && identical(input$data_src, "sample") && is.null(working())) {
      updatePickerInput(session, "sample_file", selected = exam_defaults[[input$module]])
    }
    if (input$module == "hw2") {
      shiny::showTab("main_tabs", "obs")
    } else {
      shiny::hideTab("main_tabs", "obs")
    }
    updateTabsetPanel(session, "main_tabs", selected = "report")
  })

  source_path <- reactive({
    if (identical(input$data_src, "sample")) {
      req(input$sample_file %in% exam_samples)
      return(exam_example(input$sample_file))
    }
    upload <- req(input$file_in)
    ext <- tolower(tools::file_ext(upload$name))
    path <- upload$datapath
    if (tolower(tools::file_ext(path)) != ext) {
      path <- paste0(path, ".", ext)
      file.copy(upload$datapath, path, overwrite = TRUE)
    }
    path
  })
  is_zip <- reactive(tolower(tools::file_ext(source_path())) == "zip")
  output$zip_ui <- renderUI({
    if (!is_zip()) return(NULL)
    entries <- exam_zip_members(source_path())
    .sel("zip_member", "压缩包内的数据", entries)
  })
  file_kind <- reactive({
    target <- if (is_zip()) req(input$zip_member) else source_path()
    tolower(tools::file_ext(target))
  })
  output$spss_ui <- renderUI({
    if (!file_kind() %in% c("sav", "zsav")) return(NULL)
    .sel("spss_labels", "SPSS 值标签", c("保留原始编码" = "codes", "转为分类标签" = "factor"))
  })
  import_args <- reactive({
    upload <- identical(input$data_src, "upload")
    args <- list()
    if (is_zip()) args$member <- req(input$zip_member)
    if (upload && file_kind() %in% c("xlsx", "xls")) args$sheet <- req(input$xlsx_sheet)
    if (file_kind() %in% c("sav", "zsav")) args$labels <- if (is.null(input$spss_labels)) "codes" else input$spss_labels
    if (upload) {
      args$header <- isTRUE(input$has_header)
      args$encoding <- if (is.null(input$file_encoding)) "auto" else input$file_encoding
    }
    args
  })
  original <- reactive({
    args <- c(list(path = source_path()), import_args())
    tryCatch(do.call(read_exam_data, args), error = function(e) {
      validate(need(FALSE, paste("读取失败", conditionMessage(e))))
    })
  })
  # 加入结果只在本会话生效。换文件、工作表或标签编码时清除全部派生列。
  working <- reactiveVal(NULL)
  observeEvent(original(), {
    working(NULL)
    updateSelectInput(session, "mv_subject", selected = "")
  }, priority = 100)
  subject <- reactive({
    choice <- exam_maybe(input$mv_subject)
    if (is.null(choice)) exam_subject(original()) else choice
  })
  output$subject_caption <- renderText(subject())
  outputOptions(output, "subject_caption", suspendWhenHidden = FALSE)
  cur_data <- reactive({
    base <- original()
    active <- working()
    if (is.null(active)) base else active$data
  })
  output$working_note <- renderUI({
    if (is.null(working())) return(NULL)
    div(class = "cfg-hint mt-2", "已把上一步的结果加入数据，切换方法后可以继续使用。",
        actionButton("restore_original", "恢复最初数据", class = "btn-xs btn-soft mt-1"))
  })
  observeEvent(input$restore_original, working(NULL))
  source_name <- reactive({
    if (identical(input$data_src, "sample")) return(input$sample_file)
    paste(c(req(input$file_in)$name, import_args()$member), collapse = " / ")
  })
  output$source_note <- renderUI({
    d <- cur_data()
    hint <- switch(basename(source_name()),
      "six.csv" = "V1–V5 依次为数学、物理、化学、语文、英语。V6 在主成分课件中为信息技术，因子作业中为政治。",
      "hs.csv" = "选 x1–x9。看每个因子在哪些测验上的载荷较大，再判断它反映视觉空间、语言理解还是加工速度。",
      "data1.sav" = "day 是日期编号。分析污染物时，只选 i_tsp、i_so2 和 i_nox。",
      "data2.sav" = "分析问卷时，在“SPSS 值标签”选“保留原始编码”。如果有反向题，先按题意统一计分方向。",
      "data3.sav" = "已选三项直接测量值 EC、EK、EZ。EI、AI 是比值，EX、ECX 是分类变量。",
      "data4.sav" = "做判别分析时，把 g 放在“已知分组”中，其他测量值放在“分析指标”中。",
      "data5.sav" = "两组判别时，若心梗为阳性，按对照组、心梗组的顺序填写组别。")
    known <- input$data_src == "sample" || grepl("2023年应用多元分析考试数据", source_name(), fixed = TRUE)
    div(class = "cfg-hint mt-1",
        if (input$data_src == "sample" && !course_examples()) span("模拟数据 · "),
        sprintf("%d 行 × %d 列，缺失 %d 格", nrow(d), ncol(d), sum(is.na(d))),
        if (known && !is.null(hint)) div(class = "mt-1", hint))
  })
  output$current_method <- renderText(names(exam_modules)[match(req(input$module), exam_modules)])
  output$header_badge_ui <- renderUI({
    d <- cur_data()
    span(class = "hdr-badge",
         if (input$data_src == "sample" && !course_examples()) "模拟示例 · ",
         basename(source_name()), " · ",
         tags$b(nrow(d)), " 行 × ", tags$b(ncol(d)), " 列")
  })

  set_mv_roles <- function(d, m) {
    roles <- exam_roles(d, m)
    choices <- exam_choices(d)
    updateSelectizeInput(session, "mv_id", choices = c("用行号" = "", choices), selected = roles$id)
    updateSelectizeInput(session, "mv_group", choices = c("请选择" = "", choices), selected = roles$group)
    available <- if (m %in% c("cluster", "classify")) names(d) else names(d)[vapply(d, is.numeric, logical(1))]
    updateSelectizeInput(session, "mv_vars", choices = exam_choices(d, available), selected = roles$vars)
  }

  observeEvent(list(cur_data(), input$module), {
    m <- req(input$module)
    if (m %in% mv_modules) set_mv_roles(cur_data(), m)
  })
  observeEvent(input$reset_vars, set_mv_roles(cur_data(), input$module))
  observeEvent(input$all_num, {
    d <- cur_data()
    excluded <- c(input$mv_id, if (input$module %in% c("da", "classify")) input$mv_group)
    fields <- setdiff(names(d)[vapply(d, is.numeric, logical(1))], excluded)
    updateSelectizeInput(session, "mv_vars", selected = fields)
  })
  observeEvent(input$clear_vars, updateSelectizeInput(session, "mv_vars", selected = character()))
  output$group_key <- renderUI({
    d <- cur_data()
    g <- req(input$mv_group)
    req(g %in% names(d))
    levels_g <- levels(factor(d[[g]]))
    if (input$module == "da") {
      stated <- .da_split(input$da_order)
      levels_g <- setdiff(levels_g, .da_split(input$da_unknown))
      if (length(stated)) levels_g <- stated
    }
    positive <- if (input$module == "classify") exam_maybe(input$classify_positive) else NULL
    label <- exam_dictionary(d)
    key <- label$值标签[label$变量 == g]
    div(class = "cfg-hint mt-1", "组别顺序为 ", paste(head(levels_g, 8), collapse = " → "),
        if (length(levels_g) > 8) " …", if (nzchar(key)) paste0("（", key, "）"),
        if (length(levels_g) == 2L && (input$module == "da" || identical(input$classify_method, "logistic"))) {
          paste0("。阳性组为 ", if (is.null(positive)) levels_g[2] else positive, "，请按题意核对。")
        })
  })
  output$da_variable_order <- renderText(paste(input$mv_vars, collapse = " → "))
  output$pca_variable_order <- renderText(paste(input$mv_vars, collapse = " → "))
  output$method_controls <- renderUI({
    m <- req(input$module)
    if (!m %in% mv_modules) return(NULL)
    d <- cur_data()
    vars <- exam_roles(d, m)$vars
    switch(m, pca = pca_controls(d, vars), fa = fa_controls(d, vars),
           cluster = cluster_controls(d, vars), da = da_controls(d, vars),
           classify = classify_controls(d, vars))
  })
  # 初始条件面板尚未展开时也要生成内部输入，避免空容器一直被视为不可见。
  for (id in c("method_controls", "group_key", "spss_ui", "zip_ui")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }
  # 改变指标后只更新依赖列名的控件，保留用户设置的旋转、先验、随机种子等。
  observeEvent(input$mv_vars, {
    d <- cur_data()
    vars <- intersect(input$mv_vars, names(d))
    m <- input$module
    keep_valid <- function(id, fields, empty = NULL) {
      current <- input[[id]]
      if (is.null(current) && !is.null(empty)) return()
      selected <- intersect(current, fields)
      if (!length(selected) && !is.null(empty)) selected <- ""
      updateSelectizeInput(session, id, choices = c(empty, exam_choices(d, fields)), selected = selected)
    }
    if (m == "da") {
      keep_valid("da_keep", vars)
      keep_valid("da_compare", vars)
      keep_valid("da_transform", vars)
    }
    if (m == "pca") {
      other <- setdiff(names(d), vars)
      keep_valid("pca_group", other, c("全部对象" = ""))
      keep_valid("pca_y", other[vapply(d[other], is.numeric, logical(1))], c("不拟合回归" = ""))
      keep_valid("pca_drop", vars)
    }
    if (m == "cluster") keep_valid("cluster_nominal", vars)
    if (m == "classify") keep_valid("classify_factor", vars)
  }, ignoreNULL = FALSE)

  observeEvent(cur_data(), {
    d <- cur_data()
    for (id in c("mv_exclude", "hw2_exclude", "hw1_prediction", "anc_ref", "rm_ref", "rm_time_levels", "hw3_ref")) {
      updateTextInput(session, id, value = "")
    }
    cols <- names(d)
    num <- cols[vapply(d, is.numeric, logical(1))]
    id <- exam_roles(d, "hw1")$id
    fields <- setdiff(cols, id)
    x <- intersect(num, fields)
    choose <- function(candidates, fallback = "") {
      choices <- intersect(candidates, cols)
      if (length(choices)) choices[1] else fallback
    }
    original_x <- setdiff(x, attr(d, "exam_derived"))
    scores <- intersect(attr(d, "exam_scores"), x)
    outcome <- setdiff(original_x, attr(d, "exam_score_inputs"))
    y <- choose(c("glu", "glucose", "post", "SBP下降值_mmHg"), tail(outcome, 1))
    if (length(scores) && (!length(y) || y %in% attr(d, "exam_score_inputs"))) y <- ""
    predictors <- if (length(scores)) scores else head(setdiff(original_x, y), if ("hba1c" %in% x) 4 else 3)
    updateSelectInput(session, "reg_y", choices = c("请选择因变量" = "", num), selected = y)
    updateSelectizeInput(session, "reg_x", choices = fields,
                         selected = predictors)
    updateSelectInput(session, "hw2_id", choices = c("使用行号" = "", cols), selected = id)
    updateSelectInput(session, "hw3_y", choices = num, selected = y)
    f <- if ("药物A剂量" %in% fields) c("药物A剂量", "药物B剂量") else choose(c("bmi3", "group", "sex"))
    updateSelectizeInput(session, "hw3_factors", choices = fields, selected = f)
    updateSelectInput(session, "hw3_block", choices = c("无" = "", cols), selected = "")
    updateSelectInput(session, "hw3_covar", choices = c("无" = "", x),
                      selected = if ("bmi3" %in% fields) choose("age") else "")
    updateSelectInput(session, "hw3_cutx", choices = x, selected = choose("bmi", x[1]))
    updateSelectInput(session, "anc_y", choices = num, selected = y)
    updateSelectInput(session, "anc_group", choices = fields, selected = choose("group", fields[1]))
    updateSelectInput(session, "anc_base", choices = num, selected = choose(c("base", "pre", "baseline"), x[1]))
    updateSelectInput(session, "rm_id", choices = cols, selected = if (nzchar(id)) id else cols[1])
    updateSelectInput(session, "rm_between", choices = c("无，单组" = "", fields), selected = choose("group"))
    updateRadioGroupButtons(session, "rm_shape", selected = if ("time" %in% cols) "long" else "wide")
    updateSelectizeInput(session, "rm_wide_cols", choices = x, selected = tail(setdiff(x, "group"), 3L))
    updateSelectInput(session, "rm_dv", choices = num, selected = tail(x, 1))
    updateSelectInput(session, "rm_within", choices = fields, selected = choose("time", fields[1]))
  })

  res_store <- reactiveVal(NULL)
  run_cfg <- reactiveVal(NULL)
  run_time <- reactiveVal(NULL)
  run_snapshot <- reactiveVal(NULL)
  last_error <- reactiveVal(NULL)
  cfg_now <- reactive({
    m <- req(input$module)
    ids <- .cfg_ids[[m]]
    if (m %in% mv_modules) {
      ids <- grep(paste0("^(", m, "_|mv_)"), names(input), value = TRUE)
    }
    ids <- sort(unique(c(ids, .cfg_ids$common)))
    list(module = m, analysis_steps = length(working()$steps), file = if (identical(input$data_src, "upload")) input$file_in$datapath,
         settings = lapply(stats::setNames(ids, ids), function(i) input[[i]]))
  })
  up_to_date <- reactive(!is.null(res_store()) && identical(run_cfg(), cfg_now()) && is.null(last_error()))
  live_result <- reactive({
    req(up_to_date())
    res_store()
  })
  .qa_server("qa", reactive({
    module <- req(input$module)
    if (up_to_date()) {
      return(list(module = module, res = res_store(), time = run_time(), snapshot = run_snapshot()))
    }
    # 尚未拟合时仍可用已读入的工作表做独立分析，上传未完成时保留题型问答。
    data <- tryCatch(cur_data(), shiny.silent.error = function(e) NULL)
    list(module = module, res = NULL, time = NULL, data = data)
  }))

  output$run_status_ui <- renderUI({
    if (!is.null(last_error())) return(div(class = "run-status stale", last_error()))
    if (is.null(res_store())) return(div(class = "run-status", "快捷运行  Ctrl / ⌘ + Enter"))
    if (!up_to_date()) return(div(class = "run-status stale", "设置已更改，请重新运行。"))
    div(class = "run-status", icon("check-circle", class = "ok"), format(run_time(), "%H:%M:%S"), " 已更新")
  })
  output$status_banner <- renderUI({
    if (!is.null(last_error())) return(div(class = "ready-hint", icon("exclamation-triangle"), last_error()))
    if (!is.null(res_store()) && !up_to_date()) {
      return(div(class = "ready-hint", icon("exclamation-circle"),
                 "当前设置与上次结果不同，请重新运行。"))
    }
  })

  run_current_analysis <- function(exclude_override = NULL) {
    tryCatch({
      df <- cur_data()
      spec <- exam_arguments(input, df, exclude_override)
      excluded <- if (input$module %in% mv_modules) exam_rows(input$mv_exclude, nrow(df)) else integer()
      retained <- setdiff(seq_len(nrow(df)), excluded)
      if (!length(retained)) stop("排除后没有可分析的记录。")
      dataset <- df[retained, , drop = FALSE]
      if (input$module %in% mv_modules) {
        attr(dataset, "exam_subject") <- subject()
        attr(dataset, "exam_file_rows") <- retained
      }
      out <- do.call(spec$fun, c(list(data = dataset), spec$args))
      if (length(excluded)) {
        out$tables[["分析行号对照"]] <- data.frame(分析行号 = seq_along(retained), 文件行号 = retained)
        out$report_text <- paste0("预先排除文件行号 ", paste(excluded, collapse = "、"),
          "。解读中的行号对应原始数据，表中另列分析行号。\n\n", out$report_text)
      }
      if (input$module %in% mv_modules) out$meta$excluded <- excluded
      out$meta$source_name <- source_name()
      out$meta$augmented <- exam_augment(df, out, retained)
      out$meta$alpha <- if (is.null(spec$args[["alpha"]])) .05 else spec$args[["alpha"]]
      step <- list(spec = spec, excluded = excluded)
      if (input$module %in% mv_modules) step$subject <- subject()
      out$meta$steps <- c(working()$steps, list(step))
      out$call_code <- exam_script(out$meta$steps, import_args(), input$data_src, input$sample_file)
      snapshot <- cfg_now()
      if (!is.null(exclude_override)) snapshot$settings$hw2_exclude <- exclude_override
      res_store(out)
      run_cfg(snapshot)
      # 问答复用本次实际传入分析函数的数据（含前序衍生列及排除处理）与参数。
      run_snapshot(list(module = input$module, data = dataset, spec = spec))
      run_time(Sys.time())
      last_error(NULL)
      TRUE
    }, error = function(e) {
      msg <- conditionMessage(e)
      if (!nzchar(msg)) msg <- "请先选择数据文件并确认各项设置。"
      last_error(msg)
      showNotification(msg, type = "error", duration = 9)
      FALSE
    })
  }

  observeEvent(input$run_btn, {
    ok <- withProgress(message = "正在计算", value = .4, run_current_analysis())
    if (ok) {
      updateTabsetPanel(session, "main_tabs", selected = "report")
      session$sendCustomMessage("answerReady", TRUE)
    }
  })

  obs_table_displayed <- reactive({
    r <- res_store()
    req(r, r$module == "hw2")
    if (input$obs_filter == "flagged") {
      tb <- r$tables$flagged_points
      if (is.null(tb) || nrow(tb) == 0) return(data.frame(提示 = "没有观测点超过当前的筛查界值。"))
      tb
    } else {
      d <- r$tables$all_obs_diagnostics
      d[order(-d$Cooks_D), , drop = FALSE]
    }
  })

  observeEvent(input$drop_selected_btn, {
    r <- live_result()
    req(r, r$module == "hw2")
    sel <- input$obs_diag_dt_rows_selected
    tb <- obs_table_displayed()
    if (length(sel) == 0 || !("Row_Idx" %in% names(tb))) {
      showNotification("请在表格中点选要剔除的行。", type = "warning")
      return()
    }
    picked_rows <- tb$Row_Idx[sel]
    old_ex <- exam_rows(input$hw2_exclude, nrow(cur_data()))
    new_ex <- sort(unique(c(old_ex[!is.na(old_ex)], picked_rows)))
    new_str <- paste(new_ex, collapse = ",")
    updateTextInput(session, "hw2_exclude", value = new_str)
    if (!run_current_analysis(exclude_override = new_str)) return()
    showNotification(paste0("已剔除第 ", new_str, " 行并重新拟合模型。"), type = "message")
  })

  observeEvent(input$reset_exclude_btn, {
    updateTextInput(session, "hw2_exclude", value = "")
    if (!is.null(res_store()) && input$module == "hw2") {
      run_current_analysis(exclude_override = "")

    }
  })

  output$guide_ui <- renderUI(exam_guide_ui(req(input$module)))
  observeEvent(input$open_augment, updateTabsetPanel(session, "main_tabs", selected = "data"))
  # 临时改动设置时只隐藏旧答案。恢复原设置后保留书写位置与手改的文字。
  output$show_answer <- reactive(is.null(res_store()) || up_to_date())
  outputOptions(output, "show_answer", suspendWhenHidden = FALSE)
  output$report_ui <- renderUI({
    r <- res_store()
    if (is.null(r)) return(exam_guide_ui(req(input$module)))
    answer_reader(r, run_time(), .build_kpis(r))
  })

  output$dictionary_dt <- renderDT({
    DT::datatable(exam_dictionary(cur_data()), rownames = FALSE, style = "bootstrap4",
                  options = list(pageLength = 10, scrollX = TRUE, dom = "ftip"))
  })
  output$augment_ui <- renderUI({
    if (!up_to_date()) return(NULL)
    augmented <- res_store()$meta$augmented
    if (is.null(augmented)) return(NULL)
    div(class = "ready-hint",
        actionButton("use_result", "加入当前数据", class = "btn-sm btn-soft mr-2"),
        sprintf("将按原表行号加入 %d 列结果，未参与分析的行留空。原文件保持不变。",
                ncol(augmented) - ncol(cur_data())))
  })
  observeEvent(input$use_result, {
    r <- live_result()
    req(r$meta$augmented)
    working(list(data = r$meta$augmented, steps = r$meta$steps))
    updateCheckboxInput(session, "switch_sample", value = FALSE)
    showNotification("已追加结果列。切换方法后可选择新增列。")
  })

  output$code_ui <- renderUI({
    r <- res_store()
    if (!up_to_date()) return(p("运行分析后，这里会显示复现本次结果的 R 代码。", class = "text-muted"))
    tags$pre(id = "code_text_block", class = "code-pre", r$call_code)
  })

  # 目录按用途分组，原表键仍然交给 Shiny 和问答浮窗。一次只绘制选中的表。
  table_names <- reactive({
    tables <- live_result()$tables
    valid <- vapply(tables, function(tab) is.data.frame(tab) && nrow(tab) > 0, logical(1))
    names(tables)[valid]
  })
  output$tables_ui <- renderUI({
    if (!up_to_date()) return(p("运行分析后可在这里查阅统计表。"))
    fields <- table_names()
    if (!length(fields)) return(p("本次分析没有统计表。"))
    labels <- vapply(fields, function(key) {
      if (key %in% names(.table_cn_labels)) .table_cn_labels[[key]] else exam_table_titles(key)
    }, character(1))
    groups <- exam_table_groups(fields, live_result()$module)
    # 重算时保留仍然存在的表和精度，切表本身不触发目录重建。
    selected <- match(shiny::isolate(input$table_choice), fields, nomatch = 1L)
    if (!length(selected)) selected <- 1L
    digits <- shiny::isolate(input$table_digits)
    if (!length(digits)) digits <- 4L
    directory <- lapply(unique(groups), function(group) {
      items <- lapply(which(groups == group), function(i) {
        tags$label(class = "table-link",
          tags$input(type = "radio", name = "table_choice", value = fields[i],
                     checked = if (i == selected) "checked"),
          span(labels[i]))
      })
      div(class = "table-group", span(class = "table-category", group),
          div(class = "table-links", items))
    })
    step <- function(delta, label, glyph) {
      tags$button(type = "button", class = "btn-soft", title = label, "aria-label" = label,
                  "data-table-step" = delta, icon(glyph))
    }
    tagList(
      div(class = "table-search",
          tags$strong(sprintf("共 %d 张表", length(fields))),
          tags$input(type = "search", class = "table-filter", autocomplete = "off",
                     placeholder = "查找表名", "aria-label" = "查找表名")),
      div(id = "table_choice", class = "shiny-input-radiogroup", role = "radiogroup",
          "aria-label" = "统计表目录", directory,
          p(class = "table-empty", hidden = NA, "没有匹配的统计表。")),
      div(class = "table-switch",
          div(class = "table-title",
              step(-1, "上一张", "chevron-left"), step(1, "下一张", "chevron-right"),
              tags$strong("aria-live" = "polite", labels[selected])),
          div(id = "table_digits", class = "shiny-input-radiogroup", role = "radiogroup",
              "aria-label" = "有效数字", span("有效数字"),
              lapply(c(3, 4, 6, 0), function(n) {
                tags$label(class = "table-link",
                  tags$input(type = "radio", name = "table_digits", value = n,
                             checked = if (n == digits) "checked"),
                  span(if (n == 0L) "原值" else n))
              })),
          tags$button(id = "ask-table", type = "button", class = "btn btn-soft", "问这张表"))
    )
  })
  # 运行完成就换好目录，避免刚打开页签时仍能点到上一题的表名。
  outputOptions(output, "tables_ui", suspendWhenHidden = FALSE)
  output$result_table <- renderDT({
    if (!up_to_date()) return(NULL)
    field <- req(input$table_choice)
    req(field %in% table_names())
    r <- live_result()
    df <- r$tables[[field]]
    row_field <- intersect(c("原行号", "行号"), names(df))
    if (r$module %in% mv_modules && length(row_field)) {
      # 没有选标识列时，不再把行号重复显示成一个编号。
      step <- r$meta$steps[[length(r$meta$steps)]]
      if (is.null(step$spec$args$id_col) && !anyNA(df[[row_field[1]]])) {
        redundant <- switch(r$module, pca = , fa = "标识", da = , classify = "编号")
        if (length(redundant)) df[[redundant]] <- NULL
      }
      if (length(r$meta$excluded)) {
        names(df)[names(df) == row_field[1]] <- "分析行号"
        df$文件行号 <- r$tables$分析行号对照$文件行号[df$分析行号]
        df <- df[c("文件行号", setdiff(names(df), "文件行号"))]
      }
    }
    df <- format_display_table(df)
    for (i in which(vapply(df, is.logical, logical(1)))) {
      df[[i]] <- ifelse(df[[i]], "是", "否")
    }
    digits <- as.integer(req(input$table_digits))
    if (digits) {
      for (i in which(vapply(df, is.double, logical(1)))) df[[i]] <- signif(df[[i]], digits)
    }
    DT::datatable(df, style = "bootstrap4", rownames = FALSE, selection = "single",
      options = list(dom = if (nrow(df) > 12) "frtip" else "t",
                     pageLength = 15, scrollX = TRUE, order = list(),
                     language = list(search = "查找", info = "第 _START_–_END_ 行，共 _TOTAL_ 行",
                                     paginate = list(previous = "上一页", `next` = "下一页"))),
      class = "table-sm table-hover")
  }, server = FALSE)
  output$table_note <- renderUI({
    if (!up_to_date()) return(NULL)
    field <- req(input$table_choice)
    req(field %in% table_names())
    div(class = "ref-note", get_table_footnote(field, live_result()))
  })

  output$plots_ui <- renderUI({
    r <- res_store()
    if (!up_to_date()) return(p("运行分析后，这里会显示图形。点图右上角的图标可以放大。", class = "text-muted"))
    ps <- r$plots
    if (!length(ps)) return(p("本次分析没有图形。", class = "text-muted"))
    ui_list <- jumps <- list()
    for (nm in names(ps)) {
      img_id <- paste0("img_", r$module, "_", match(nm, names(ps)))
      hint <- attr(ps[[nm]], "hint", exact = TRUE)
      title <- if (nm %in% names(.plot_cn_labels)) .plot_cn_labels[[nm]] else nm
      jumps[[length(jumps) + 1L]] <- tags$button(type = "button", class = "btn-soft",
                                                "data-plot-target" = img_id, title)
      local({
        label <- nm
        current <- r
        alt_text <- paste(c(title, hint), collapse = "。")
        # 固定 R 绘图设备的物理尺寸，窄面板只缩放显示，防止多联图的边距占满设备。
        size <- round(120 * attr(ps[[nm]], "size"))
        output[[img_id]] <- renderPlot({
          plot(current, which = label)
        }, width = size[1], height = size[2], res = 120, alt = alt_text)
      })
      ui_list[[length(ui_list) + 1L]] <- box(
        title = title,
        width = 12,
        status = "info",
        maximizable = TRUE,
        div(class = "plot-center text-center", plotOutput(img_id, height = "auto")),
        if (length(hint)) p(class = "plot-hint", hint)
      )
    }
    tagList(
      if (length(ps) > 1L) div(class = "plot-jumps", jumps,
        tags$button(type = "button", class = "btn-soft result-top", title = "返回页签",
                    "aria-label" = "返回页签", icon("arrow-up"))),
      fluidRow(ui_list)
    )
  })

  output$thresholds_banner_ui <- renderUI({
    r <- res_store()
    if (!up_to_date() || r$module != "hw2") return(NULL)
    th <- r$tables$thresholds_summary
    div(
      class = "mb-2",
      bs4Badge(sprintf("Cook 距离 > %.4f（%d 个点）", th$Cutoff[5], th$Exceed_Count[5]), color = "danger"), " ",
      bs4Badge(sprintf("杠杆值 > %.4f（%d 个点）", th$Cutoff[3], th$Exceed_Count[3]), color = "warning"), " ",
      bs4Badge(sprintf("杠杆值 > %.4f（%d 个点）", th$Cutoff[4], th$Exceed_Count[4]), color = "info"), " ",
      bs4Badge(sprintf("|外学生化残差| > 2（%d 个点），其中 %d 个点超过 3", th$Exceed_Count[1], th$Exceed_Count[2]), color = "primary")
    )
  })

  output$obs_footnote_ui <- renderUI({
    r <- res_store()
    if (!up_to_date() || r$module != "hw2") return(NULL)
    div(class = "ref-note", icon("book-open"), " ", get_table_footnote("flagged_points", r))
  })

  output$obs_diag_dt <- renderDT({
    r <- res_store()
    if (!up_to_date() || r$module != "hw2") {
      return(DT::datatable(data.frame(提示 = "请先选择“回归诊断与强影响点”，再点“运行分析”。"),
                           style = "bootstrap4", rownames = FALSE, options = list(dom = "t")))
    }
    tb <- obs_table_displayed()
    disp_tb <- format_display_table(tb)
    cook_col_nm <- .col_cn_map[["Flag_Cook"]]
    dt <- DT::datatable(
      disp_tb,
      style = "bootstrap4",
      rownames = FALSE,
      selection = "multiple",
      options = list(
        pageLength = 20,
        scrollX = TRUE,
        language = list(search = "搜索行号/ID/标签:", info = "第 _START_-_END_ 条 / 共 _TOTAL_ 条",
                        paginate = list(previous = "上一页", `next` = "下一页"))
      ),
      class = "table-sm table-striped table-bordered table-hover"
    )
    if (cook_col_nm %in% names(disp_tb)) {
      dt <- DT::formatStyle(
        dt, cook_col_nm, target = "row",
        backgroundColor = DT::styleEqual(c(TRUE, FALSE), c("#F8EEEC", "#FFFFFF"))
      )
    }
    dt
  })

  output$data_head_dt <- renderDT({
    df <- cur_data()
    DT::datatable(
      utils::head(df, 100),
      style = "bootstrap4",
      rownames = FALSE,
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        language = list(search = "筛选预览数据:", info = "第 _START_-_END_ 条 / 共 _TOTAL_ 条",
                        paginate = list(previous = "上一页", `next` = "下一页"))
      ),
      class = "table-sm table-striped table-bordered table-hover"
    )
  }, server = FALSE)

  output$data_str <- renderPrint({
    df <- cur_data()
    cat(sprintf("维度: %d 行 x %d 列\n\n", nrow(df), ncol(df)))
    utils::str(df)
  })


}

# 仅在用户启动时构建页面。加载包或使用分析函数不会打开浏览器。
exam_app <- function() {
  shiny::shinyApp(ui = exam_ui(), server = exam_server)
}

# 默认在本机运行。结束后恢复调用方的上传限制。
run_app <- function(...) {
  old <- options(shiny.maxRequestSize = 60 * 1024^2)
  on.exit(options(old), add = TRUE)
  shiny::runApp(exam_app(), ...)
}
