\name{read_exam_data}
\alias{read_exam_data}
\alias{exam_zip_members}
\alias{exam_dictionary}
\encoding{UTF-8}
\title{读取本地数据并核对变量和取值标签}
\description{
读取 CSV、TSV、TXT、Excel、SPSS 或 RDS 数据。若文件位于 ZIP
压缩包内，可先查看其中可用的成员，再选一份读取。
}
\usage{
read_exam_data(path, sheet = 1, drop_unnamed_index = TRUE,
               member = NULL, labels = c("codes", "factor"),
               encoding = "auto", header = TRUE)

exam_zip_members(path)

exam_dictionary(df)
}
\arguments{
  \item{path}{本地数据文件或 ZIP 压缩包的路径。}
  \item{sheet}{Excel 工作表编号或名称，默认为第一张表。}
  \item{drop_unnamed_index}{若无名首列恰为从 1 开始的连续行号，是否删除该列。}
  \item{member}{在压缩包内的完整文件路径，从 \code{exam_zip_members(path)}
    中选取。仅有一份可用数据时可省略。}
  \item{labels}{SPSS 值标签处理方式。\code{"codes"} 保留原始编码，
    \code{"factor"} 将带值标签的列转为因子。}
  \item{encoding}{字符编码。默认对文本依次识别 UTF-8 与 GB18030，
    SPSS 文件由读取器判断。}
  \item{header}{文本或 Excel 工作表的第一行是否包含列名。}
  \item{df}{待核对的数据框，通常由 \code{read_exam_data()} 读取。}
}
\value{
\code{read_exam_data()} 返回数据框，保留可用的变量标签和值标签。
\code{exam_zip_members()} 返回可读取文件的路径向量。
\code{exam_dictionary()} 返回数据框，每行列出一个变量的名称、含义、
值标签、数据类型、缺失数和不同取值数。
}
\examples{
d <- read_exam_data(exam_example("multivariate/six.csv"))
exam_dictionary(d)
}
\seealso{\code{\link{exam_example}}, \code{\link{exam_augment}}}
