\name{exam_example}
\alias{exam_example}
\title{查找内置的模拟练习数据}
\description{列出全部示例，或返回一个可传给 \code{\link{read_exam_data}()} 的本地文件路径。}
\usage{
exam_example(file = NULL)
}
\arguments{
  \item{file}{示例索引中的相对文件名，如 \code{"multivariate/six.csv"}。缺省列出全部文件。}
}
\value{不传入文件名时返回带中文说明的字符向量，指定文件时返回完整路径。}
\details{安装包内的示例通过模拟生成。文件名表示题型和变量结构，数值不用于复核原课件或历年试题。}
\examples{
head(exam_example())
x <- read_exam_data(exam_example("2023/data5.sav"))
exam_dictionary(x)
}
