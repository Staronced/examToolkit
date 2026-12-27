\name{run_app}
\alias{run_app}
\alias{exam_app}
\title{运行本地统计分析工作台}
\description{在本机创建或启动 Shiny 应用。安装时自动包含界面资源、分析模块和练习数据。}
\usage{
run_app(...)

exam_app()
}
\arguments{
  \item{...}{传给 \code{\link[shiny]{runApp}} 的参数，如 \code{port} 和 \code{launch.browser}。}
}
\details{
在 R 控制台运行 \code{run_app()}，选择内置模拟示例或本地文件。单击运行分析后可查看简答、详解、统计表与图形。
在专注书写模式下，用方向键换段，空格标记已写，Esc 返回。刷新页面或结束会话后暂存内容清空。
}
\value{\code{exam_app()} 返回 \code{shiny.appobj} 应用对象。
\code{run_app()} 在应用运行期间占用当前 R 会话，结束时返回 \code{shiny::runApp()} 的返回值。}
\examples{
app <- exam_app()
if (interactive()) run_app()
}
