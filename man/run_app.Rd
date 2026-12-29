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

右下角的“本题问答”可选配兼容 OpenAI Chat Completions 的接口。在“接口设置”中填写服务、模型和密钥。
首问使用当前模块的题型提示或本次分析的汇总结果。切换模块或重新计算后，点“新对话”可使用新结果。
每次发送都会附上该对话的历史及首问材料。点击“预览”核对内容，尤其是手动引用的段落和个案表。
点“保存到本机”可记住多套接口。接口密钥通过 \pkg{keyring} 存入系统凭据库。也可只在当前会话填写。
模型回复在浮窗内按 Markdown 排版。点计算器图标，勾选“允许模型查表和重算”，可按需发送变量和统计汇总。
每次工具计算以首问的原题数据和设置为准，结果不会覆盖主页面。工具可连续调用，接口可能多次计费。点停止按钮可随时中断。
不使用问答时，统计功能可离线运行。
}
\value{\code{exam_app()} 返回 \code{shiny.appobj} 应用对象。
\code{run_app()} 在应用运行期间占用当前 R 会话，结束时返回 \code{shiny::runApp()} 的返回值。}
\examples{
app <- exam_app()
if (interactive()) run_app()
}
