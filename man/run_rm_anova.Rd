\name{run_rm_anova}
\alias{run_rm_anova}
\encoding{UTF-8}
\title{分析同一受试者在多个时点的重复测量}
\description{
根据宽表或长表检验时间效应。若指定组别，同时检验组别效应和组别与时间的交互作用。
}
\usage{
run_rm_anova(data, id, dv = NULL, within = NULL, between = NULL,
             wide_cols = NULL, time_levels = NULL, ref_between = NULL,
             data_name = "df")
}
\arguments{
  \item{data}{宽表每人一行，长表每人每个时点一行。}
  \item{id}{受试者编号列名，同一个人在各时点的编号应一致。}
  \item{dv, within}{长表中的数值结局列名和时点列名。}
  \item{between}{可选的组间因素列名，同一受试者在各时点应属于同组。}
  \item{wide_cols}{宽表中的测量列名，按时点顺序提供至少两列。省略时使用长表格式。}
  \item{time_levels}{宽表中各测量列的时点标签，或长表中全部时点的排列顺序。}
  \item{ref_between}{作为参照的组别水平。}
  \item{data_name}{生成复算代码时使用的数据框名称。}
}
\details{
使用所有测量时点均有完整记录的受试者。两个时点时无需球形检验，
更多时点时报告球形检验结果，并据此选择自由度校正。
}
\value{
返回 \code{\link{exam_res}} 对象，含各时点描述统计、重复测量方差分析表、
相应的比较结果和均值变化图。
}
\examples{
d <- read_exam_data(exam_example("regression/dm.csv"))
fit <- run_rm_anova(d, id = "id", between = "group",
                    wide_cols = c("hba1c_0", "hba1c_3", "hba1c_6"))
writeLines(exam_brief(fit))
}
\seealso{\code{\link{run_ancova}}, \code{\link{exam_view}}}
