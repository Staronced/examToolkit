\name{examToolkit-package}
\alias{examToolkit}
\alias{examToolkit-package}
\docType{package}
\title{应用多元分析方法与应用线性回归}
\description{在本机运行中文交互式分析工作台，或从 R 控制台直接调用相同的统计函数。}
\details{
用 \code{\link{run_app}()} 启动工作台，用 \code{\link{exam_example}()} 查看模拟示例。
通过 \code{\link{read_exam_data}()} 读入本地数据，\code{\link{exam_dictionary}()} 可查看变量名和标签。

多元分析包括 \code{\link{run_pca}()}、\code{\link{run_fa}()}、
\code{\link{run_cluster}()}、\code{\link{run_da}()} 与 \code{\link{run_classify}()}。

线性回归包括 \code{\link{run_hw1}()}、\code{\link{run_hw2}()}、
\code{\link{run_hw3}()}、\code{\link{run_ancova}()} 和 \code{\link{run_rm_anova}()}。

用 \code{\link{exam_brief}()} 查看简答，用 \code{\link{exam_view}()} 交互查看结果。
}
\examples{
library(examToolkit)
x <- read_exam_data(exam_example("multivariate/six.csv"))
fit <- run_pca(x, names(x), k = 2)
writeLines(exam_brief(fit))
}
\keyword{package}
