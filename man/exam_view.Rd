\name{exam_view}
\alias{exam_view}
\alias{exam_res}
\alias{exam_brief}
\alias{exam_fragments}
\alias{exam_augment}
\alias{print.exam_res}
\alias{plot.exam_res}
\encoding{UTF-8}
\title{阅读分析结果、绘图或把个案结果加入原表}
\description{
在控制台按小问查看简答、计算式和详细结果。需要继续分析时，
可将个体得分、样品类别或判别结果按原行号追加到数据框。
}
\usage{
exam_view(res)

exam_brief(res)

exam_fragments(res)

exam_augment(data, res, retained = seq_len(nrow(data)))

\method{print}{exam_res}(x, ...)

\method{plot}{exam_res}(x, which = 1L, ...)
}
\arguments{
  \item{res, x}{分析结果，类为 \code{exam_res}。}
  \item{data}{原数据框。}
  \item{retained}{传给分析函数的各行在原数据中的位置，顺序与分析输入一致。
    若分析前手动筛过行，需传入这批行号。函数内部因缺失排除的行无须另行移除。}
  \item{which}{图名或从 1 开始的图序号，可用 \code{names(x$plots)} 查询。}
  \item{...}{保留给泛型方法的其他参数，目前不使用。}
}
\details{
结果中 \code{tables} 和 \code{plots} 分别存放统计表与绘图函数，
\code{report_text} 是完整解读，\code{models} 保存本次分析的拟合结果，
\code{meta} 记录分析设置或摘要。结果随方法而异。
\code{exam_view()} 仅在交互式 R 会话中运行，输入 0 返回上级或退出。
}
\value{
\code{exam_brief()} 和 \code{exam_fragments()} 返回具名字符向量，
分别给出简答和公式或明细。没有额外明细时后者返回空向量。
\code{exam_augment()} 返回追加了结果列的数据框，未纳入的行填 \code{NA}。
没有可按行对应的个案结果时返回 \code{NULL}。
\code{exam_view()}、\code{print()} 和 \code{plot()} 不可见地返回原结果对象。
}
\examples{
d <- read_exam_data(exam_example("multivariate/six.csv"))
rows <- seq.int(2L, nrow(d))
fit <- run_pca(d[rows, ], names(d), k = 2)
writeLines(exam_brief(fit))
names(exam_fragments(fit))
scored <- exam_augment(d, fit, retained = rows)
head(scored)
if (interactive()) {
  plot(fit, 1)
  exam_view(fit)
}
}
\seealso{\code{\link{run_pca}}, \code{\link{run_cluster}}, \code{\link{run_da}}}
