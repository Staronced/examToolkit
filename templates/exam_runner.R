## 应用多元分析方法与应用线性回归，在 RStudio 项目中分段执行。
## 0. 加载工具包。喜欢点选界面时直接运行 shiny::runApp("app.R")。
if (file.exists("R/00_utils_report.R") && file.exists("exam_toolkit.Rproj")) {
  source("R/00_utils_report.R", encoding = "UTF-8")
  load_exam_toolkit(".")
} else {
  library(examToolkit)
}
## writeLines(exam_brief(res)) 查看卷面简答，exam_fragments(res) 查看公式、成员和比较明细。

## 数据和结果 -----------------------------------------------------------
## 下列小题互相独立，先运行第 0 节，再选题分段运行。
## df <- read_exam_data(file.choose())             # CSV、TSV、TXT、XLS、XLSX、RDS、SAV、ZSAV
## archive <- file.choose()                        # 或选一个 ZIP
## members <- exam_zip_members(archive)
## df <- read_exam_data(archive, member = members[1], labels = "codes")
## exam_dictionary(df)                             # 变量标签、取值、缺失
## 任一结果对象 res 均可在控制台执行 exam_view(res)，按 0 退出。
## 也可直接 cat(res$report_text)、names(res$tables)、View(res$tables[[1]]) 或 plot(res, 1)。

## 多元 1a · 课件第 5–13 页。把矩阵或指定的新观测换成题给数值。
A <- matrix(c(2, 1, 1, 3), 2, 2)
B <- matrix(c(1, 0, 2, 1), 2, 2)
matrix_checks <- list(转置 = t(A), 加法 = A + B, 数乘 = 2 * A,
                      左乘 = A %*% B, 右乘 = B %*% A, 逆 = solve(A),
                      行列式 = det(A), 单位阵 = A %*% solve(A))
six <- read_exam_data(exam_example("multivariate/six.csv"))
X <- as.matrix(six[1:2])
center <- colMeans(X)
S <- cov(X)                                        # 样本协方差阵
deviation <- crossprod(scale(X, scale = FALSE))     # 离差阵
point <- X[1, ]
weight <- c(1, 1) / sqrt(2)                        # 单位方向
variance <- drop(t(weight) %*% S %*% weight)        # 沿此方向投影的方差
density_at_point <- mvtnorm::dmvnorm(point, mean = center, sigma = S)
axis_fit <- run_pca(six, c("V1", "V2"), basis = "cov", orient = "rotation", weights = weight)
## plot(axis_fit, "二维主轴")

## 多元 1b · 六门成绩。按特征值、累计比例或指定个数保留，轴方向按题意设定。
six <- read_exam_data(exam_example("multivariate/six.csv"))
pca <- run_pca(six, names(six), basis = "cor", rule = "kaiser", target = .80)
cat(pca$report_text, "\n")
pca$tables$得分方程
## pca80 <- run_pca(six, names(six), rule = "cumulative", target = .80)
## pca2 <- run_pca(six, names(six), k = 2, flip = 2, weights = c(4, 4, 4, 3, 3, 2))
## 只给相关阵时可用下行，n_obs 是计算相关阵的原样本量，未知时省略。
## from_R <- run_pca(as.data.frame(cor(six)), names(six), input_type = "cor", n_obs = 200)

## 多元 1c · 主成分回归。先在自变量中提取主成分，用相同样本比较原量纲系数。
blood <- read_exam_data(exam_example("multivariate/datasetB.csv"))
pcr <- run_pca(blood, c("bmi", "waist", "age"), "id", y = "glu", k = 2,
               ridge_lambda = 3, ridge_max = 10, ridge_step = .1)
pcr$tables$原量纲回归对照
## plot(pcr, "岭迹")

## 多元 2 · 九项测验。提取可选 pc、pa、ml、minres，旋转可选 none、varimax、promax。
hs <- read_exam_data(exam_example("multivariate/hs.csv"))
fa <- run_fa(hs, paste0("x", 1:9), "id", k = 3, method = "pa", rotation = "varimax",
             factor_names = c("语言理解", "视觉空间", "加工速度"), cutoff = .3,
             score = "regression", compare = TRUE)
cat(fa$report_text, "\n")
fa$tables$共同度与归属
## fa_ml <- run_fa(hs, paste0("x", 1:9), "id", k = 3, method = "ml", score = "bartlett")

## 多元 3 · 按行聚类、按列聚类、用降维得分再聚类。
ethnic <- read_exam_data(exam_example("multivariate/ex1.csv"))
q_fit <- run_cluster(ethnic, names(ethnic)[-1], "民族", k = 2, linkage = "ward.D2",
                     init = "rows", seed_rows = c(1, 4), algorithm = "Lloyd")
q_fit$tables$分类结果
body <- read_exam_data(exam_example("multivariate/ex2_corr.csv"))
r_fit <- run_cluster(body, names(body)[-1], names(body)[1], target = "corr",
                     k = 4, transform = "abs", linkage = "average")
r_fit$tables$分类结果
six <- read_exam_data(exam_example("multivariate/six.csv"))
scored <- exam_augment(six, run_pca(six, names(six), k = 2))
## 保留原主成分的方差差异。若题目要求等权标准化，再改为 TRUE。
by_scores <- run_cluster(scored, attr(scored, "exam_scores"), k = 3, standardize = FALSE)
grouped <- exam_augment(scored, by_scores)
## 如需学习聚类规则，分组可选 "CLUSTER_类别"。这类判别检验的是分组复现能力。

## 多元 4 · 两组和多组判别。第二组为阳性，多个先验按组序填写。
cancer <- read_exam_data(exam_example("multivariate/gastric_cancer.csv"))
da <- run_da(cancer, paste0("x", 1:5), "id", "group", method = "qda",
             prior = "equal", validation = "loo", case = 1)
da$tables$各法考核
## 逐步法，留一时在各训练折重选变量。new_cases 按初始候选变量顺序填写。
## step <- run_da(cancer, paste0("x", 1:5), "id", "group", selection = "stepwise",
##                nested = TRUE, new_cases = "0,100,175,0.19,0.18")
iris_da <- run_da(iris, names(iris)[1:4], group = "Species", method = "fisher", case = 71)
heart <- read_exam_data(exam_example("2023/data5.sav"))
heart_da <- run_da(heart, c("x1", "x2"), group = "group", group_order = c("2", "1"))
## 补充练习，分组空白且指标齐全者为待判。分类指标也可选 method = "ml"。
survey <- read_exam_data(exam_example("regression/datasetC_glm.csv"))
discrete <- run_classify(survey, "bmi3", group = "sex", method = "bayes")
logit <- run_classify(survey, c("age", "glu"), group = "sex", method = "logistic", positive = "male")

## 应用线性回归 ---------------------------------------------------------

## 回归 1 · 混杂、偏相关、变量筛选、同条件均值的置信区间和新个体预测区间。
df <- read_exam_data(exam_example("regression/datasetA.csv"))
res_hw1 <- run_hw1(df, y = "glu", x = c("age", "bmi"),
                   new_pt = data.frame(age = 52, bmi = 24),
                   alpha_in = .05, alpha_out = .10)
cat(res_hw1$report_text, "\n")
## exam_view(res_hw1)

## 回归 2 · 诊断、强影响点、异方差稳健标准误和岭回归。
df2 <- read_exam_data(exam_example("regression/datasetB.csv"))
res_hw2 <- run_hw2(df2, y = "glu", x = c("age", "bmi", "waist"), id_col = "id",
                   exclude_rows = NULL, robust_type = "HC3")
cat(res_hw2$report_text, "\n")
## View(res_hw2$tables$all_obs_diagnostics)
## 另做敏感性分析时将 exclude_rows 换成文件中的行号，如 c(149, 150)。

## 回归 3 · 一般线性模型。单因素加区组可改用 factors = "处理", block = "区组"。
df3 <- read_exam_data(exam_example("regression/datasetC_glm.csv"))
res_hw3 <- run_hw3(df3, y = "glu", factors = "bmi3", covar = "age",
                   ref_levels = c(bmi3 = "normal"))
cat(res_hw3$report_text, "\n")
doses <- read_exam_data(exam_example("regression/data.csv"))
factorial_fit <- run_hw3(doses, y = "SBP下降值_mmHg", factors = c("药物A剂量", "药物B剂量"))
## cut_fit <- run_hw3_cut(df3, y = "glu", x = "bmi", break_sets = list(24, c(24, 28)))

## 回归 4a · 协方差分析，先检查斜率平行性。
df4a <- read_exam_data(exam_example("regression/bp.csv"))
res_ancova <- run_ancova(df4a, y = "post", group = "group", base = "base", ref = "方案A")
cat(res_ancova$report_text, "\n")

## 回归 4b · 重复测量。单组设 between = NULL，多组可指定参照组。
df4b <- read_exam_data(exam_example("regression/stroke.csv"))
res_rm <- run_rm_anova(df4b, id = "id", between = "group",
                       wide_cols = c("baseline", "y_wk4", "y_wk8"),
                       time_levels = c("入组", "4周", "8周"), ref_between = "新型训练组")
cat(res_rm$report_text, "\n")
long <- read_exam_data(exam_example("regression/df_long.csv"))
rm_long <- run_rm_anova(long, id = "patient_id", between = "group", dv = "hba1c",
                        within = "time", time_levels = c("hba1c_0", "hba1c_3", "hba1c_6"))

## 课堂补充，按题意分段运行
## diabetes <- read_exam_data(exam_example("regression/diabetes27_hw.csv"))
## sel <- run_variable_selection(diabetes, "glucose", c("tc", "tg", "insulin", "hba1c"),
##                               alpha_in = .10, alpha_out = .15)
## sel$summary
## run_hw1(diabetes, "glucose", c("tc", "tg", "insulin", "hba1c"))$tables$partial_cor_matrix
## run_hw3(df3, "glu", "sex")$tables$ttest_glm_equivalence
## run_hw3(df3, "glu", "bmi3", covar = "age")$tables$common_slope_calc
