\name{run_cluster}
\alias{run_cluster}
\encoding{UTF-8}
\title{对样品或变量进行聚类}
\description{
按样品间距离做 Q 型聚类，或按指标间的相似性做 R 型聚类。
系统聚类可按高度或类别数截树。K 均值聚类可指定初始中心，并比较不同类别数的结果。
}
\usage{
run_cluster(data, vars, id_col = NULL, target = "Q", strategy = NULL,
            k = 2L, standardize = TRUE, distance = "euclidean", power = 3,
            similarity = "pearson", transform = "abs", linkage = NULL,
            beta = -0.25, compare = TRUE, cut_height = NULL, max_k = 8L,
            seed = 2026L, nstart = 25L, iter_max = 100L,
            algorithm = "Hartigan-Wong", init = "random", seed_rows = NULL,
            init_col = NULL, radius = 1, sensitivity_rows = NULL,
            initial_centers = NULL, nominal = NULL, pair_rows = NULL)
}
\arguments{
  \item{data}{样品数据框或已有相关阵的数据框。}
  \item{vars}{参与聚类的指标列名，不含标识列。}
  \item{id_col}{可选的样品标识列名。输入相关阵时可指定保存行名称的列。}
  \item{target}{\code{"Q"} 聚类样品，\code{"R"} 聚类变量，
    \code{"corr"} 直接使用给定相关阵聚类变量。}
  \item{strategy}{\code{"hierarchy"} 表示系统聚类，\code{"kmeans"} 表示 K 均值，
    \code{"both"} 同时计算并以 K 均值分组为主。默认在 Q 型欧氏距离、
    未指定高度且行数大于类别数时用两法，其余情况用系统聚类。}
  \item{k}{类别数，至少为 2。}
  \item{standardize}{采用欧氏、绝对值、切比雪夫或明氏距离时，是否先按列标准化。}
  \item{distance}{Q 型距离。数值资料可用 \code{"euclidean"}、\code{"manhattan"}、
    \code{"maximum"}、\code{"minkowski"}、\code{"mahalanobis"}。
    正值资料可用兰氏距离的求和形式 \code{"canberra"} 或平均形式
    \code{"canberra_mean"}。名义、二值、混合资料分别可用
    \code{"matching"}、\code{"binary"}、\code{"gower"}。}
  \item{power}{明氏距离的阶数，至少为 1。}
  \item{similarity}{R 型相似系数。可选 \code{"pearson"}、\code{"spearman"}、
    \code{"kendall"}、\code{"cosine"}、\code{"phi"}、\code{"tetra"}、
    \code{"contingency"}、\code{"cramer"} 或 \code{"cramer_slide"}。
    最后两种分别取列联表行列自由度的较小值和较大值作分母中的维度因子。}
  \item{transform}{设相似系数为 \eqn{c}，\code{"abs"}、\code{"signed"}、
    \code{"sine"} 和 \code{"squared"} 对应的距离分别为
    \eqn{1-|c|}、\eqn{1-c}、\eqn{\sqrt{1-c^2}} 和 \eqn{1-c^2}。}
  \item{linkage}{系统聚类的合并方法。可选 \code{"single"}、\code{"complete"}、
    \code{"average"}、\code{"average_rms"}、\code{"flexible"}。
    欧氏与马氏距离还支持 \code{"ward.D2"}、\code{"centroid"}、
    \code{"centroid_geom"} 和 \code{"median"}。默认在欧氏或马氏距离时用
    \code{"ward.D2"}，其余用 \code{"average"}。}
  \item{beta}{可变类平均法的参数，须小于 1。}
  \item{compare}{是否对照多种合并方法。}
  \item{cut_height}{指定的截树高度。仅限系统聚类，给出时由高度确定类别数。}
  \item{max_k}{比较 K 均值候选类别数的上限。}
  \item{seed, nstart, iter_max}{K 均值的随机种子、随机起点组数、最大迭代次数。}
  \item{algorithm}{中心更新算法，可选 \code{"Hartigan-Wong"}、
    \code{"MacQueen"}、\code{"Lloyd"} 或 \code{"Forgy"}。}
  \item{init}{K 均值的初值来源。可选随机起点 \code{"random"}、样品行
    \code{"rows"}、中心矩阵 \code{"manual"}、预分组 \code{"group"}、
    密度法 \code{"density"}、分位数 \code{"quantile"} 或 Ward 分组 \code{"ward"}。}
  \item{seed_rows}{选取初始中心的 \code{k} 个不同样品行号。}
  \item{init_col}{预分组所在列的列名。}
  \item{radius}{密度法选择初始中心时的邻域半径。}
  \item{sensitivity_rows}{在 K 均值敏感性分析中暂时排除的行号。}
  \item{initial_centers}{原量纲的数值矩阵，每类一行，列顺序与 \code{vars} 一致。}
  \item{nominal}{Gower 距离中需当作名义变量的指标列名。}
  \item{pair_rows}{指定复算距离的两个样品行号。所有行号均从输入表第 1 行起算。}
}
\value{
返回 \code{\link{exam_res}} 对象，包含分类结果、各类特征和方法比较。
\code{models} 中按所选方法保存聚类树、K 均值模型和已计算的距离对象。
}
\examples{
d <- datasets::iris
fit <- run_cluster(d, names(d)[1:4], k = 3, strategy = "kmeans")
head(fit$tables[[1]])
by_var <- run_cluster(d, names(d)[1:4], target = "R", k = 2)
writeLines(exam_brief(by_var))
}
\seealso{\code{\link{exam_augment}}, \code{\link{run_da}}}
