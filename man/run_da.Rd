\name{run_da}
\alias{run_da}
\alias{run_classify}
\encoding{UTF-8}
\title{用已知分组建立判别规则并对新样品分类}
\description{
\code{run_da()} 比较连续指标的距离判别、Fisher 判别和正态 Bayes 判别。
\code{run_classify()} 对分类指标使用朴素 Bayes 或最大似然法，也可用
二项 Logistic 回归处理连续指标和分类指标。
}
\usage{
run_da(data, vars, id_col = NULL, group,
       method = c("lda", "qda", "pooled", "separate", "fisher"),
       prior = "sample", validation = c("loo", "split", "external", "none"),
       train_fraction = 0.7, seed = 2024, test_col = NULL,
       test_value = "test", selection = c("all", "stepwise", "forward"),
       f_in = 3.84, f_out = 2.71, keep = NULL, compare_vars = NULL,
       nested = FALSE, unknown = NULL, new_cases = NULL, case = 0,
       group_order = NULL, fn_cost = 1, fp_cost = 1,
       fisher_cut = c("midpoint", "weighted", "custom"), cut_value = 0,
       axes = 0, alpha = 0.05, transform_vars = NULL, power = 0)

run_classify(data, vars, id_col = NULL, group, method = "bayes",
             prior = "sample", smooth = 0, positive = NULL,
             cutoff = 0.5, factors = NULL)
}
\arguments{
  \item{data}{每行一个样品的数据框。}
  \item{vars}{候选判别指标的列名向量，不含组别或编号。}
  \item{id_col}{可选的样品标识列名。}
  \item{group}{分组列名。分组缺失或留空且指标齐全的样品作为待判样品。}
  \item{method}{在 \code{run_da()} 中，\code{"lda"} 和 \code{"qda"} 分别为线性和二次
    Bayes 判别，\code{"pooled"} 和 \code{"separate"} 分别用合并和分组协方差阵计算
    马氏距离，\code{"fisher"} 使用典则轴。在 \code{run_classify()} 中，
    \code{"bayes"}、\code{"ml"} 和 \code{"logistic"} 分别使用朴素 Bayes、
    最大似然和二项 Logistic 回归。}
  \item{prior}{Bayes 判别按训练样本构成 \code{"sample"} 或等先验
    \code{"equal"} 分类。\code{run_da()} 还接受各组的正权重向量，
    可按组名命名或按组序提供，计算时归一化。}
  \item{validation}{考核方式。\code{"loo"} 留一，\code{"split"} 随机留出，
    \code{"external"} 按指定列留出，\code{"none"} 仅回代。}
  \item{train_fraction, seed}{随机留出时的训练比例和随机种子。}
  \item{test_col, test_value}{考核标记列名及标记值。取值等于该值的已知分组样品用于考核。}
  \item{selection}{\code{"all"} 使用全部指标，\code{"stepwise"} 逐步筛选，
    \code{"forward"} 仅前进筛选。}
  \item{f_in, f_out}{偏 F 检验的进入和剔除界值，逐步筛选时进入界值应不小于剔除界值。}
  \item{keep}{筛选时强制保留的指标名。}
  \item{compare_vars}{用于线性判别对照的候选指标子集。}
  \item{nested}{筛选指标后进行留一考核时，是否在每个训练折内重新筛选并重估样本先验。
    默认沿用入选指标和先验。}
  \item{unknown}{分组列中代表待判状态的其他编码。}
  \item{new_cases}{另行给出的待判样品。可用数值向量、矩阵、数据框或多行文本，
    按 \code{vars} 顺序提供所有候选指标。}
  \item{case}{详细复算的样品行号。0 优先选第一例待判样品，否则选第一例指标完整的样品。}
  \item{group_order}{全部已知组的顺序。两组判别时第二组为阳性。}
  \item{fn_cost, fp_cost}{两组 Bayes 判别的漏判代价和误报代价，均取正数。}
  \item{fisher_cut}{两组 Fisher 判别的界值取重心中点 \code{"midpoint"}、
    按样本量加权的重心 \code{"weighted"} 或自定值 \code{"custom"}。}
  \item{cut_value}{自定的 Fisher 原始得分界值。}
  \item{axes}{用于判别的典则轴数，0 表示使用全部有效轴。}
  \item{alpha}{统计检验的检验水准。}
  \item{transform_vars, power}{做 Box-Cox 变换的正值指标列名及幂参数，幂为 0 时取自然对数。}
  \item{smooth}{分类指标按组计算条件概率前加在各格频数上的非负常数。}
  \item{positive}{二项 Logistic 回归中阳性组的编码，默认为第二个水平。}
  \item{cutoff}{Logistic 模型判为阳性的概率下限，在 0 与 1 之间。}
  \item{factors}{Logistic 模型中按分类变量处理的指标名。}
}
\value{
返回 \code{\link{exam_res}} 对象。建立规则后可查看回代混淆矩阵、
各样品判定和所选规则的计算细节。\code{run_da()} 另按设置给出考核结果。
}
\examples{
d <- datasets::iris
fit <- run_da(d, names(d)[1:4], group = "Species",
              prior = "equal", validation = "split")
writeLines(exam_brief(fit))

classes <- data.frame(x = c("a", "a", "b", "a", "b", "b", "a"),
                      y = c(1, 1, 1, 2, 2, 2, NA))
pred <- run_classify(classes, "x", group = "y", smooth = 1)
writeLines(exam_brief(pred))
}
\seealso{\code{\link{exam_augment}}, \code{\link{exam_fragments}}}
