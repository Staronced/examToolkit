# 在 R 控制台执行
# source("https://raw.githubusercontent.com/Staronced/examToolkit/main/install.R", encoding = "UTF-8")
# 以后直接运行 examToolkit::run_app()，无需再次联网。

local({
  if (getRversion() < "4.2.0") stop("请先将 R 升至 4.2.0 或更高版本。", call. = FALSE)
  version <- "0.3.2"
  tag <- paste0("v", version)
  repo <- "Staronced/examToolkit"
  filename <- paste0("examToolkit_", version, ".tar.gz")
  archives <- getOption("examToolkit.archive", c(
    sprintf("https://github.com/%s/releases/download/%s/%s", repo, tag, filename),
    sprintf("https://codeload.github.com/%s/tar.gz/refs/tags/%s", repo, tag)
  ))

  # 标准用户库首次使用时可能还不存在。R 以后启动时会自动查找这个目录。
  user_library <- function() {
    user <- strsplit(Sys.getenv("R_LIBS_USER"), .Platform$path.sep, fixed = TRUE)[[1L]]
    for (path in unique(c(user, .libPaths()))) {
      if (!nzchar(path) || path == "NULL") next
      if (!dir.exists(path)) dir.create(path, recursive = TRUE, showWarnings = FALSE)
      if (dir.exists(path) && file.access(path, 2) == 0) return(normalizePath(path, winslash = "/"))
    }
    stop("找不到可写的 R 包目录。请将 R_LIBS_USER 设为可写目录并重启 R。", call. = FALSE)
  }

  # 先校验包名和版本。备用地址始终取同一标签，避免安装开发中的代码。
  fetch <- function(source, folder) {
    archive <- file.path(folder, filename)
    if (file.exists(source)) {
      if (!file.copy(source, archive, overwrite = TRUE)) stop("无法读取本地安装包。")
    } else {
      status <- utils::download.file(source, archive, mode = "wb", quiet = TRUE)
      if (status != 0L) stop("安装包下载失败。")
    }
    entry <- grep("^[^/]+/DESCRIPTION$", utils::untar(archive, list = TRUE), value = TRUE)
    if (length(entry) != 1L) stop("下载内容不是有效的 R 源码包。")
    utils::untar(archive, files = entry, exdir = folder)
    desc <- read.dcf(file.path(folder, entry))[1L, ]
    if (desc[["Package"]] != "examToolkit" || desc[["Version"]] != version) stop("安装包版本不符。")
    desc
  }

  # DESCRIPTION 声明直接依赖及最低版本，install.packages 自动解析其余必需依赖。
  install_dependencies <- function(desc, lib) {
    fields <- intersect(c("Depends", "Imports", "LinkingTo"), names(desc))
    # R CMD build 会重新折行，版本号与 >= 可能分属两行。
    dependencies <- gsub("[[:space:]]+", " ", paste(desc[fields], collapse = ","))
    specs <- trimws(strsplit(dependencies, ",", fixed = TRUE)[[1L]])
    minimum <- ifelse(grepl(">=", specs), sub("^.*>= *([0-9.-]+) *[)]$", "\\1", specs), "0")
    names(minimum) <- trimws(sub("[(].*$", "", specs))
    packages <- setdiff(names(minimum), "R")
    # 先只读已安装版本。提前加载 bs4Dash 等包会锁定待更新的 shiny。
    current <- function(pkg) {
      if (pkg %in% loadedNamespaces() && package_version(getNamespaceVersion(pkg)) < minimum[[pkg]]) return(FALSE)
      tryCatch(utils::packageVersion(pkg) >= minimum[[pkg]], error = function(e) FALSE)
    }
    pending <- function() {
      stale <- packages[!vapply(packages, current, logical(1))]
      if (length(stale)) return(stale)
      packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
    }
    configured <- getOption("repos")["CRAN"]
    mirrors <- unique(c(configured[grepl("^(https?://|file:)", configured)],
                        "https://mirrors.tuna.tsinghua.edu.cn/CRAN",
                        "https://mirrors.bfsu.edu.cn/CRAN",
                        "https://cloud.r-project.org"))
    # 有二进制仓库时优先用预编译包，同时接受无需编译的纯 R 源码包。
    type <- if (.Platform$pkgType == "source") "source" else "both"
    missing <- pending()
    for (mirror in mirrors) {
      if (!length(missing)) break
      locked <- intersect(missing, loadedNamespaces())
      if (length(locked)) stop("请先重启 R 再运行安装命令，以便更新 ", paste(locked, collapse = "、"), call. = FALSE)
      message("从 ", mirror, " 安装依赖包 ", paste(missing, collapse = "、"))
      tryCatch(utils::install.packages(missing, lib = lib, repos = mirror, dependencies = NA, type = type),
               error = function(e) message(conditionMessage(e)))
      missing <- pending()
    }
    if (length(missing)) {
      stop("下列依赖仍无法加载，请检查网络与 R 版本后重试：", paste(missing, collapse = "、"), call. = FALSE)
    }

    # 凭据库只供主动保存密钥时使用。缺少系统组件时，保留其他功能。
    if (!requireNamespace("keyring", quietly = TRUE)) {
      for (mirror in mirrors) {
        tryCatch(utils::install.packages("keyring", lib = lib, repos = mirror, dependencies = NA, type = type),
                 error = function(e) message(conditionMessage(e)))
        if (requireNamespace("keyring", quietly = TRUE)) return(invisible(NULL))
      }
      message("未能安装 keyring。可以临时填写密钥，或使用环境变量。")
    }
  }

  install <- function() {
    lib <- user_library()
    .libPaths(c(lib, .libPaths()))
    old <- options(timeout = max(getOption("timeout"), 300), install.packages.compile.from.source = "never")
    on.exit(options(old), add = TRUE)

    installed <- tryCatch(utils::packageVersion("examToolkit"), error = function(e) NULL)
    need_update <- is.null(installed) || installed < version
    if (!need_update) {
      desc <- unlist(utils::packageDescription("examToolkit"))
    } else {
      if ("examToolkit" %in% loadedNamespaces()) stop("请重启 R 后再更新 examToolkit。", call. = FALSE)
      folder <- tempfile("examToolkit-")
      dir.create(folder)
      on.exit(unlink(folder, recursive = TRUE), add = TRUE)
      desc <- NULL
      message("正在下载 examToolkit ", version)
      for (source in archives) {
        desc <- tryCatch(fetch(source, folder), error = function(e) {
          message(conditionMessage(e))
          NULL
        })
        if (!is.null(desc)) break
      }
      if (is.null(desc)) stop("无法获取安装包。请确认可访问 GitHub 后重试。", call. = FALSE)
    }

    install_dependencies(desc, lib)
    if (need_update) {
      utils::install.packages(file.path(folder, filename), lib = lib, repos = NULL, type = "source")
    }
    if (!requireNamespace("examToolkit", quietly = TRUE) ||
        package_version(getNamespaceVersion("examToolkit")) < version ||
        !"run_app" %in% getNamespaceExports("examToolkit")) {
      stop("examToolkit 安装或加载失败，请检查上面的安装日志。", call. = FALSE)
    }
    if (!interactive()) invisible(examToolkit::exam_app())
    message("examToolkit ", getNamespaceVersion("examToolkit"), " 已就绪。以后直接运行 examToolkit::run_app()")
  }

  install()
  if (interactive()) examToolkit::run_app()
})
