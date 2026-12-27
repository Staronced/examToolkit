# 数据导入。保留原始列名，SPSS 标签单独保存，避免数值编码自动变成因子。
exam_ext <- c("csv", "tsv", "txt", "xlsx", "xls", "sav", "zsav", "rds")

exam_zip_members <- function(path) {
  entries <- utils::unzip(path, list = TRUE)
  keep <- tolower(tools::file_ext(entries$Name)) %in% exam_ext &
    !grepl("(^|/)(__MACOSX/|[.]_|~[$])", entries$Name)
  files <- entries$Name[keep]
  if (!length(files)) stop("压缩包中没有可读取的数据文件。")
  if (anyDuplicated(files)) stop("压缩包中有多个文件的路径相同，请解压后单独上传所需文件。")
  sort(files)
}

read_exam_text <- function(path, ext, encoding, header) {
  # read.csv 遇到错误编码可能在警告后只返回半份数据。先检查整份字节流。
  raw <- readBin(path, "raw", n = file.size(path))
  if (identical(encoding, "auto")) {
    encoding <- if (validUTF8(rawToChar(raw))) "UTF-8" else "GB18030"
  }
  txt <- iconv(rawToChar(raw), from = encoding, to = "UTF-8")
  if (is.na(txt)) stop("数据编码无法解析，请指定 UTF-8 或 GB18030。")
  txt <- sub("^\ufeff", "", txt)
  first <- strsplit(txt, "\n", fixed = TRUE)[[1]][1]
  sep <- if (ext == "csv" || grepl(",", first, fixed = TRUE)) "," else ""
  if (ext == "tsv" || grepl("\t", first, fixed = TRUE)) sep <- "\t"
  utils::read.table(text = txt, header = header, sep = sep, comment.char = "",
                    quote = '"', stringsAsFactors = FALSE, check.names = FALSE,
                    strip.white = TRUE, na.strings = c("NA", "", "NaN"))
}

#' sheet 按编号或名称选择工作表，member 指定 ZIP 内路径。labels 控制值标签。
#' 默认保留数值原码。选择 factor 时只转换带值标签的列。
read_exam_data <- function(path, sheet = 1, drop_unnamed_index = TRUE,
                           member = NULL, labels = c("codes", "factor"),
                           encoding = "auto", header = TRUE) {
  if (!file.exists(path)) stop("找不到数据文件 ", path)
  labels <- match.arg(labels)
  ext <- tolower(tools::file_ext(path))
  if (ext == "zip") {
    files <- exam_zip_members(path)
    if (is.null(member) && length(files) == 1L) member <- files[1]
    if (is.null(member) || !member %in% files) stop("请选择压缩包中的一份数据。")
    tmp <- tempfile("exam_import_")
    dir.create(tmp)
    on.exit(unlink(tmp, recursive = TRUE))
    # 只读所选成员，忽略包内目录结构。
    path <- utils::unzip(path, files = member, junkpaths = TRUE, exdir = tmp)
    if (length(path) != 1L || !file.exists(path)) stop("无法解压所选文件。")
    ext <- tolower(tools::file_ext(path))
  }
  original_labels <- value_labels <- NULL
  df <- switch(ext,
    csv = , tsv = , txt = read_exam_text(path, ext, encoding, header),
    xls = , xlsx = readxl::read_excel(path, sheet = sheet, col_names = header,
                                       .name_repair = "minimal"),
    sav = , zsav = {
      d <- haven::read_sav(path, user_na = FALSE,
                            encoding = if (encoding != "auto") encoding else NULL)
      original_labels <- vapply(d, function(v) {
        label <- attr(v, "label", exact = TRUE)
        if (is.null(label)) "" else label
      }, character(1))
      value_labels <- lapply(d, attr, which = "labels", exact = TRUE)
      if (labels == "factor") {
        d <- haven::as_factor(d, only_labelled = TRUE)
      }
      haven::zap_labels(d)
    },
    rds = readRDS(path),
    stop("不支持的文件类型 .", ext)
  )
  df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)
  if (!nrow(df) || !ncol(df)) stop("数据表为空，请核对工作表和分隔符。")
  if (any(vapply(df, is.list, logical(1)))) stop("有些单元格包含多个值。请把每个变量放在单独一列，每格只填一个值。")
  nms <- trimws(names(df))
  if (drop_unnamed_index && ncol(df) > 1L && nms[1] %in% c("", "...1", "Unnamed: 0", "Unnamed..0") &&
      is.numeric(df[[1]]) && isTRUE(all(df[[1]] == seq_len(nrow(df))))) {
    df <- df[, -1, drop = FALSE]
    nms <- nms[-1]
  }
  nms[!nzchar(nms)] <- paste0("V", which(!nzchar(nms)))
  names(df) <- make.unique(nms)
  # 仅为课程内置六科数据补入两份课件口径一致的前五个科目。
  filepath <- normalizePath(path, winslash = "/")
  if (endsWith(dirname(filepath), "/examples/multivariate")) {
    attr(df, "exam_subject") <- switch(basename(filepath),
      "six.csv" = , "students.csv" = , "hs.csv" = "学生",
      "grip.csv" = , "gastric_cancer.csv" = , "datasetB.csv" = "受试者",
      "ex1.csv" = "民族", "provinces.csv" = "地区",
      "iris.csv" = "鸢尾花", "wdbc.csv" = "病例", NULL)
  }
  if (endsWith(filepath, "/examples/multivariate/six.csv") &&
      identical(names(df), paste0("V", 1:6))) {
    original_labels <- c(V1 = "数学", V2 = "物理", V3 = "化学", V4 = "语文", V5 = "英语", V6 = "")
    attr(df, "exam_course_labels") <- list(pca = c(V6 = "信息技术"), fa = c(V6 = "政治"))
  }
  if (endsWith(filepath, "/examples/multivariate/hs.csv")) {
    # 按因子课件中列出的测验领域。载荷确定后才决定能否据此命名。
    domains <- rep(c("视觉空间", "语言理解", "加工速度"), each = 3L)
    attr(df, "exam_domains") <- setNames(domains, paste0("x", 1:9))
  }
  if (!is.null(original_labels)) {
    attr(df, "exam_labels") <- original_labels
    attr(df, "exam_values") <- value_labels
  }
  df
}

exam_dictionary <- function(df) {
  labels <- attr(df, "exam_labels")
  values <- attr(df, "exam_values")
  fields <- names(df)
  label <- if (is.null(labels)) rep("", ncol(df)) else unname(labels[fields])
  label[is.na(label)] <- ""
  codes <- vapply(fields, function(nm) {
    x <- values[[nm]]
    if (!length(x)) return("")
    paste(names(x), x, sep = " = ", collapse = "，")
  }, character(1))
  data.frame(变量 = fields, 含义 = label, 值标签 = codes,
             类型 = vapply(df, function(x) class(x)[1], character(1)),
             缺失数 = vapply(df, function(x) sum(is.na(x)), integer(1)),
             不同取值数 = vapply(df, function(x) length(unique(x[!is.na(x)])), integer(1)),
             row.names = NULL)
}

# 统一的列标签供选择器和答案使用，实际建模仍沿用原列名。
exam_choices <- function(df, fields = names(df)) {
  if (!length(fields)) return(character())
  labels <- attr(df, "exam_labels")[fields]
  display <- fields
  has <- !is.na(labels) & nzchar(labels)
  display[has] <- paste0(fields[has], " · ", labels[has])
  stats::setNames(fields, display)
}

exam_rows <- function(text, n) {
  if (is.null(text) || !nzchar(trimws(text))) return(integer())
  parts <- strsplit(trimws(text), "[,，、;；[:space:]]+")[[1]]
  ids <- lapply(parts, function(token) {
    if (!grepl("^[0-9]+([:-][0-9]+)?$", token)) stop("用逗号分隔行号，连续的行可用短横线连接，如 5,12,20-25。")
    bounds <- as.numeric(strsplit(token, "[:-]")[[1]])
    if (any(bounds < 1 | bounds > n)) stop("行号超出 1 至 ", n, " 的范围。")
    seq.int(bounds[1], bounds[length(bounds)])
  })
  sort(unique(unlist(ids)))
}

# 在答题页生成可直接重跑的调用，保留命名向量、矩阵维度和中文列名。
exam_literal <- function(x) {
  paste(deparse(x, width.cutoff = 88L, control = c("keepNA", "keepInteger", "showAttributes",
                                                  "niceNames")), collapse = "\n")
}

mv_call_code <- function(fun, args) {
  call <- as.call(c(list(as.name(fun), data = as.name("df")), args))
  paste0("res <- ", exam_literal(call), "\nwriteLines(res$report_text)\nnames(res$tables)\n# exam_view(res)  # 在 R 控制台按序号查看结果")
}

# 用题目的观察单位组织答案。显式指定优先，只凭编号、序号或普通数值列不推断对象。
.exam_units <- data.frame(
  subject = c("记录", "学生", "受访者", "受试者", "患者", "病例", "鸢尾花", "地区", "民族", "监测日", "企业", "学校", "指标", "变量"),
  full = c("条记录", "名学生", "名受访者", "名受试者", "名患者", "例", "朵鸢尾花", "个地区", "个民族", "个监测日", "家企业", "所学校", "项指标", "个变量"),
  short = c("条", "人", "人", "人", "例", "例", "朵", "个", "个", "天", "家", "所", "项", "个")
)

exam_grade_fields <- function(fields) {
  subjects <- c("数学", "语文", "英语", "化学", "物理", "生物", "历史", "地理", "信息技术", "政治", "音乐", "美术", "math", "chinese", "english")
  sub("成绩$", "", tolower(fields)) %in% subjects
}

exam_subject <- function(data) {
  subject <- attr(data, "exam_subject", exact = TRUE)
  if (length(subject) == 1L && subject %in% .exam_units$subject) return(subject)
  fields <- unique(tolower(c(names(data), attr(data, "exam_labels"))))
  groups <- names(attr(data, "exam_values")[["group"]])
  if ("心梗组" %in% groups) return("病例")
  if (all(c("day", "i_tsp", "i_nox") %in% fields)) return("监测日")
  if (any(fields %in% c("学号", "学生姓名", "学生编号", "student_id", "studentid"))) return("学生")
  if (any(fields %in% c("病历号", "患者编号", "patient_id", "patientid"))) return("患者")
  if (any(fields %in% c("受访者编号", "问卷编号", "respondent_id"))) return("受访者")
  if (any(fields %in% c("受试者编号", "subject_id"))) return("受试者")
  if (all(c("sepal.length", "petal.width", "species") %in% fields)) return("鸢尾花")
  if (sum(exam_grade_fields(fields)) >= 2L) return("学生")
  for (unit in c("地区", "民族", "企业", "学校")) {
    column <- intersect(names(data), c(unit, paste0(unit, "名称"), if (unit == "地区") c("省份", "城市")))
    if (length(column) && !anyDuplicated(data[[column[1]]])) return(unit)
  }
  "记录"
}

# full 用于交代分析对象。分组规模和错判数只需量词。
exam_count <- function(n, subject, full = TRUE) {
  i <- match(subject, .exam_units$subject, nomatch = 1L)
  label <- if (full) .exam_units$full[i] else .exam_units$short[i]
  paste(n, label)
}

# 筛行后，表格用原始行号标识对象，拟合和回填仍按分析数据中的位置进行。
exam_file_rows <- function(data) {
  rows <- attr(data, "exam_file_rows", exact = TRUE)
  if (length(rows) == nrow(data)) rows else seq_len(nrow(data))
}

# 行号来自导入时的数据，不将行号解释为学号、名次或其他真实编号。
# 有重复或缺失标识时保留行号，以便与原表逐行核对。
exam_ref <- function(data, id_col = NULL, rows = seq_len(nrow(data))) {
  unit <- exam_subject(data)
  original <- exam_file_rows(data)
  suffix <- if (unit == "记录") "" else paste0("的", unit)
  ref <- paste0("第 ", original, " 行", suffix)
  if (!length(id_col) || !nzchar(id_col)) return(ref[rows])

  ids <- trimws(as.character(data[[id_col]]))
  valid <- !is.na(ids) & nzchar(ids)
  duplicated_id <- duplicated(ids) | duplicated(ids, fromLast = TRUE)
  label <- tolower(id_col)
  named <- label %in% c("姓名", "学生姓名", "名称", "地区", "地区名称", "省份", "城市", "民族",
                        "企业", "企业名称", "学校", "学校名称", "name")
  if (named) {
    value <- ids
  } else if (label %in% c("day", "日期", "监测日") && unit == "监测日") {
    value <- if (label == "day") paste0("监测日编号 ", ids) else ids
  } else {
    key <- if (label %in% c("学号", "student_id", "studentid")) "学号" else "编号"
    value <- paste0(key, "为 ", ids, " 的", unit)
  }
  ambiguous <- valid & duplicated_id
  value[ambiguous] <- paste0(value[ambiguous], "（第 ", original[ambiguous], " 行）")
  ref[valid] <- value[valid]
  ref[rows]
}

# 一并列出多名对象时，合并相同的标识类型和称呼，保留重名时的行号。
exam_ref_list <- function(refs) {
  if (length(refs) > 1L) {
    pattern <- "^(第 |学号为 |编号为 )([^ ]+)( 行.*| 的.+)$"
    matches <- regmatches(refs, regexec(pattern, refs))
    if (all(lengths(matches) == 4L)) {
      parts <- do.call(rbind, matches)
      if (length(unique(parts[, 2])) == 1L && length(unique(parts[, 4])) == 1L) {
        return(paste0(parts[1, 2], paste(parts[, 3], collapse = "、"), parts[1, 4]))
      }
    }
  }
  paste(refs, collapse = "、")
}
