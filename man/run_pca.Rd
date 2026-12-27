\name{run_pca}
\alias{run_pca}
\alias{run_fa}
\encoding{UTF-8}
\title{主成分分析、主成分回归与探索性因子分析}
\description{
\code{run_pca()} 用互不相关的主成分概括原指标，可进一步回归指定结局。
\code{run_fa()} 通过载荷、共同度和旋转后的结构解释公因子。
}
\usage{
run_pca(data, vars, id_col = NULL, input_type = "raw", n_obs = NULL,
        basis = "cor", rule = if (missing(k)) "kaiser" else "manual",
        k = 2, target = 0.8, alpha = 0.05, orient = "largest",
        flip = NULL, weights = NULL, drop_vars = NULL, axis_names = NULL,
        y = NULL, group = NULL, ridge_lambda = 3, ridge_max = 10,
        ridge_step = 0.1)

run_fa(data, vars, id_col = NULL, input_type = "raw", n_obs = NULL,
       rule = if (missing(k)) "kaiser" else "manual",
       k = 2, target = 0.7, alpha = 0.05, method = "pa",
       rotation = "varimax", normalize = TRUE, score = "regression",
       cutoff = 0.3, h2_limit = 0.3, factor_names = NULL, flip = NULL,
       max_iter = 3000L, tol = 1e-6, lower = 0.005, compare = TRUE,
       parallel_reps = 0, seed = 2026L)
}
\arguments{
  \item{data}{原始数据框，或按同一顺序排列行和列的方阵数据框。}
  \item{vars}{至少两个数值指标的列名，按计算顺序排列。}
  \item{id_col}{可选的样品标识列名。}
  \item{input_type}{\code{"raw"} 表示个体数据，\code{"cor"} 表示相关阵，
    \code{"cov"} 表示协方差阵。}
  \item{n_obs}{方阵对应的原始样本量。省略时跳过依赖样本量的检验。}
  \item{basis}{主成分分析按相关阵 \code{"cor"} 标准化各列，或按
    协方差阵 \code{"cov"} 仅中心化。只有相关阵时选前者。}
  \item{rule}{\code{"kaiser"} 选取特征值大于平均特征值的方向，
    \code{"cumulative"} 按累计贡献率，\code{"manual"} 按指定个数。
    若显式给出 \code{k} 且未指定准则，自动采用手动个数。}
  \item{k}{手动保留的成分数或因子数。因子数须小于指标数。}
  \item{target}{累计贡献率目标，取值大于 0 且不超过 1。因子分析按原相关阵的特征值计算。}
  \item{alpha}{检验水准。}
  \item{orient}{主轴定向。\code{"largest"} 使绝对值最大的系数为正，
    \code{"sum"} 使系数和非负，\code{"eigen"} 保留原特征向量的方向，
    \code{"rotation"} 用于二维纯旋转。}
  \item{flip}{需额外反向的成分或因子序号向量。}
  \item{weights}{按 \code{vars} 顺序提供的线性组合系数，用于比较自定组合与主轴。}
  \item{drop_vars}{删项对照中暂去的指标名，至少保留两项。}
  \item{axis_names, factor_names}{依次给所保留的主成分或最终因子命名。}
  \item{y}{主成分回归的连续结局列名。省略时只做主成分分析。}
  \item{group}{用于分组展示得分的列名。}
  \item{ridge_lambda}{在主成分回归中对照的岭参数，设为 \code{NULL} 可跳过岭回归。}
  \item{ridge_max, ridge_step}{岭参数搜索网格的上限和步长。}
  \item{method}{因子提取方法。可选主因子法 \code{"pa"}、主成分法 \code{"pc"}、
    极大似然法 \code{"ml"} 或最小残差法 \code{"minres"}。}
  \item{rotation}{方差最大正交旋转 \code{"varimax"}、斜交旋转
    \code{"promax"} 或不旋转 \code{"none"}。单个因子自动取消旋转。}
  \item{normalize}{方差最大旋转前是否作 Kaiser 标准化。}
  \item{score}{按回归法 \code{"regression"} 或 Bartlett 法 \code{"bartlett"} 估计因子得分。}
  \item{cutoff, h2_limit}{筛读主要载荷的绝对值阈值和识别低共同度的阈值。}
  \item{max_iter, tol}{主因子迭代上限与收敛容限。}
  \item{lower}{极大似然估计时特殊方差的下界。}
  \item{compare}{是否并列比较多种提取方法及可用的模型拟合检验。}
  \item{parallel_reps, seed}{平行分析的模拟次数和随机种子，次数设为 10 至 1000，设为 0 时跳过模拟。}
}
\value{
返回 \code{\link{exam_res}} 对象。主成分分析给出贡献率、得分系数和相关载荷。
因子分析给出载荷、共同度、特殊方差和拟合情况。仅有方阵时无个体得分。
}
\examples{
d <- read_exam_data(exam_example("multivariate/six.csv"))
p <- run_pca(d, names(d), rule = "cumulative", target = 0.8)
writeLines(exam_brief(p))
f <- run_fa(d, names(d), k = 2, compare = FALSE)
names(f$tables)
}
\seealso{\code{\link{exam_view}}, \code{\link{exam_augment}}}
