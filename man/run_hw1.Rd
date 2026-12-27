\name{run_hw1}
\alias{run_hw1}
\alias{run_hw2}
\alias{run_variable_selection}
\encoding{UTF-8}
\title{拟合多重线性回归、筛选变量和诊断模型}
\description{
\code{run_hw1()} 估计回归方程，比较变量筛选结果，给出均值置信区间和个体预测区间。
\code{run_hw2()} 评估模型假设、异常点、杠杆值、影响程度和共线性。
\code{run_variable_selection()} 单独比较按偏 F 检验和赤池信息准则筛选的模型。
}
\usage{
run_hw1(data, y, x, new_pt = NULL, alpha_out = 0.1, alpha_in = 0.05,
        data_name = "df")

run_hw2(data = NULL, y = NULL, x = NULL, model = NULL, id_col = NULL,
        exclude_rows = NULL, top_k = 10L, robust_type = "HC3",
        data_name = "df")

run_variable_selection(data, y, x, alpha_in = 0.05, alpha_out = 0.1)
}
\arguments{
  \item{data}{数据框。已给出拟合模型时可省略。}
  \item{y}{连续结局的列名。}
  \item{x}{自变量列名向量。用数字编码的分类变量可先转成因子。}
  \item{new_pt}{一行数据框，包含全部自变量的取值。
    省略时数值变量取均值，因子取第一个水平。}
  \item{alpha_in, alpha_out}{变量进入与剔除的 P 值阈值。
    两者均在 0 与 1 之间，进入阈值不大于剔除阈值。}
  \item{data_name}{生成复算代码时使用的数据框名称。}
  \item{model}{已有的 \code{lm} 模型。若给出该参数，则直接诊断这个拟合结果。}
  \item{id_col}{标识观测的列名。}
  \item{exclude_rows}{按 \code{data}、\code{y} 和 \code{x} 拟合前排除的原表行号。}
  \item{top_k}{按 Cook 距离列出的重点观测数。}
  \item{robust_type}{异方差稳健协方差估计方法，传给 \code{sandwich::vcovHC()} 的
    \code{type} 参数。}
}
\value{
\code{run_hw1()} 和 \code{run_hw2()} 返回 \code{\link{exam_res}} 对象。
\code{run_variable_selection()} 返回列表，其中 \code{summary} 为方法比较，
\code{steps} 为按 P 值筛选的步骤，\code{fits} 为对应模型。
候选变量有 2 至 12 个时，\code{best_subsets} 列出非空子集的结果，
否则为 \code{NULL}。
}
\examples{
d <- datasets::mtcars
fit <- run_hw1(d, "mpg", c("wt", "hp"),
               new_pt = data.frame(wt = 3, hp = 120))
writeLines(exam_brief(fit))
diagnostics <- run_hw2(model = fit$models$full)
names(diagnostics$tables)
}
\seealso{\code{\link{run_hw3}}, \code{\link{exam_view}}}
