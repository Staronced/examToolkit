\name{run_hw3}
\alias{run_hw3}
\alias{run_hw3_cut}
\alias{run_ancova}
\encoding{UTF-8}
\title{比较组间均值、调整协变量和评估连续变量切组}
\description{
\code{run_hw3()} 处理单因素、两因素析因、区组或含协变量的设计。
\code{run_hw3_cut()} 比较连续建模和不同切点分组后的拟合结果。
\code{run_ancova()} 比较原始终点、终点减基线的变化量和基线调整后的组间差异。
}
\usage{
run_hw3(data, y, factors, block = NULL, covar = NULL, ref_levels = NULL,
        data_name = "df", covar_cut = NULL)

run_hw3_cut(data, y, x, break_sets, ref_level = NULL, right = TRUE,
            data_name = "df")

run_ancova(data, y, group, base, ref = NULL, data_name = "df")
}
\arguments{
  \item{data}{每行一个观测的数据框。}
  \item{y}{连续结局或随访终点的列名。}
  \item{factors}{一个或两个分类因素的列名。两个因素时分析主效应及交互作用。}
  \item{block, covar}{单因素设计中可另指定一个区组列或一个连续协变量列，二者选其一。}
  \item{ref_levels}{按因素列名命名的参照水平向量，例如
    \code{c(group = "control")}。}
  \item{data_name}{生成复算代码时使用的数据框名称。}
  \item{covar_cut}{对协变量切组后与连续调整比较。\code{NULL} 跳过此步，
    \code{numeric(0)} 按三分位数分组，或传入一组数值切点。}
  \item{x}{用于切组的一个连续自变量列名。}
  \item{break_sets}{切点列表，每个元素为一组内部分界值。
    传入 \code{list()} 时分别按中位数和三分位数切组。}
  \item{ref_level}{按切点生成的分组标签中用作参照的水平。}
  \item{right}{若为真，切点归入左侧区间，否则归入右侧区间。}
  \item{group}{组别列名。}
  \item{base}{基线测量列名，与终点按同一尺度记录。}
  \item{ref}{作为参照的组别水平。}
}
\details{
协方差分析先检验各组斜率是否平行。存在组别与协变量交互作用时，
可结合各组协变量的共同取值范围解释组间差异。
}
\value{
返回 \code{\link{exam_res}} 对象，按所选设计提供模型检验、参数估计、
组间比较或切点方案的比较结果。
}
\examples{
fit <- run_hw3(datasets::PlantGrowth, "weight", "group")
writeLines(exam_brief(fit))

d <- read_exam_data(exam_example("regression/bp.csv"))
adjusted <- run_ancova(d, "post", "group", "base")
names(adjusted$tables)
}
\seealso{\code{\link{run_hw1}}, \code{\link{run_rm_anova}}}
