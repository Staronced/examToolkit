## ======================================================================
## app.R — 应用多元分析方法与应用线性回归 (bs4Dash + shinyWidgets + DT)
## 在 RStudio 中打开 exam_toolkit.Rproj 后点击 "Run App"，或 shiny::runApp("app.R")
## ======================================================================

if (dir.exists("rlib")) .libPaths(c(normalizePath("rlib"), .libPaths()))
options(shiny.maxRequestSize = 60 * 1024^2)
library(shiny)
library(bs4Dash)
library(shinyWidgets)
library(DT)

source("R/00_utils_report.R", encoding = "UTF-8")
load_exam_toolkit(".")

exam_app()
