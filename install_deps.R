## ======================================================================
## install_deps.R — 一次安装 exam_toolkit 的全部 R 包依赖
## 用法（在 exam_toolkit 目录下）：
##   source("install_deps.R")      # R / RStudio 控制台
##   Rscript install_deps.R        # 终端
## 只安装缺失的包；默认走清华镜像，失败自动换北外镜像和官方源。
## ======================================================================

local({
  dir.create("rlib", showWarnings = FALSE)
  .libPaths(c(normalizePath("rlib"), .libPaths()))
  pkgs <- c(
    ## Shiny 应用本体
    "shiny", "bs4Dash", "shinyWidgets", "DT", "htmltools", "curl", "jsonlite", "later", "callr", "keyring",
    ## 原始数据导入（Excel、SPSS）
    "readxl", "haven",
    ## 多元分析与课堂结果核验
    "psych", "GPArotation", "cluster", "pls", "mvtnorm",
    ## HW4 宽长表转换
    "tidyr", "tidyselect",
    ## HW2 回归诊断（run_hw2 强制依赖）
    "car", "lmtest", "sandwich", "MASS",
    ## 变量筛选与偏相关代码片段 / 交叉校验
    "leaps", "olsrr", "ppcor", "emmeans"
  )
  repos <- c(
    "https://mirrors.tuna.tsinghua.edu.cn/CRAN/",
    "https://mirrors.bfsu.edu.cn/CRAN/",
    "https://cloud.r-project.org"
  )

  if (getRversion() < "4.2.0") {
    warning("当前 R 版本 ", getRversion(), " 低于 4.2，tidyr 等包可能装不上，建议先升级 R。",
            call. = FALSE)
  }

  installed <- function(p) tryCatch(requireNamespace(p, quietly = TRUE), error = function(e) FALSE)
  missing <- pkgs[!vapply(pkgs, installed, logical(1))]

  if (length(missing) == 0) {
    message("[OK] 全部 ", length(pkgs), " 个依赖包已安装，无需操作。")
  } else {
    message("[..] 需要安装 ", length(missing), " 个包：", paste(missing, collapse = ", "))
    options(timeout = max(getOption("timeout"), 600))
    for (repo in repos) {
      message("[..] 尝试镜像：", repo)
      utils::install.packages(missing, repos = repo, dependencies = NA)
      missing <- missing[!vapply(missing, installed, logical(1))]
      if (length(missing) == 0) break
      message("[!!] 该镜像仍有未装上的包：", paste(missing, collapse = ", "))
    }
  }

  vers <- vapply(pkgs, function(p) {
    tryCatch(as.character(utils::packageVersion(p)), error = function(e) "缺失")
  }, character(1))
  print(data.frame(package = pkgs, version = unname(vers), row.names = NULL))

  still <- pkgs[vers == "缺失"]
  if (length(still) > 0) {
    stop("以下包仍缺失：", paste(still, collapse = ", "),
         "。请检查网络后重跑本脚本。", call. = FALSE)
  }
  message("[OK] 依赖齐了。启动应用：shiny::runApp(\"app.R\")；跑考场脚本：source(\"templates/exam_runner.R\")")
})
