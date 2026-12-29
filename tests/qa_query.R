# 查询工具只返回原题的汇总统计，不访问模型接口。
library(examToolkit)
query <- getFromNamespace(".qa_query", "examToolkit")
tables <- getFromNamespace(".qa_query_tables", "examToolkit")
schemas <- getFromNamespace(".qa_query_schemas", "examToolkit")
fails <- function(expr) inherits(try(force(expr), silent = TRUE), "try-error")

# 对象标识、分类变量的具体取值、仅有一个有效数值的列均不应暴露个体。
raw <- data.frame(case_code = 90001:90005, 学号 = 60001:60005, patient_id = 10001:10005,
                  factor = factor(c("private-level", "private-level", NA, "B", "C")),
                  mark = c(60, 70, 80, NA, Inf), one = c(88888, rep(NA_real_, 4L)))
snapshot <- list(module = "pca", data = raw, spec = list(args = list(id_col = "case_code")))
summary_text <- query(snapshot, "describe_data", jsonlite::parse_json("{}"))
stopifnot(grepl("mark\t数值\t3\t1\t1\t3\t70\t10", summary_text, fixed = TRUE),
          grepl("factor\t因子\t4\t1\t0\t3", summary_text, fixed = TRUE),
          !grepl("case_code|学号|patient_id|private-level|88888", summary_text))
one <- query(snapshot, "describe_data", jsonlite::parse_json('{"columns":["mark"]}'))
stopifnot(grepl("mark", one), !grepl("factor", one))
for (bad in list(list(columns = list("学号")), list(columns = list("mark", "mark")),
                 list(columns = list("case_code")), list(columns = list(1)), list(columns = "mark"),
                 list(start = -1), list(start = 1.5), list(start = 10), list(start = NULL),
                 list(start = 1, start = 2), list(rows = 1:3), list(code = "ignored"))) {
  stopifnot(fails(query(snapshot, "describe_data", bad)))
}

# 宽表、长表和字符预算都可续读。列举和读取均不接触个案或内部行名。
wide <- data.frame(matrix(seq_len(67L * 25L), nrow = 67L))
rownames(wide) <- paste0("private-row-", seq_len(nrow(wide)))
res <- list(module = "da", tables = list(不同指标组合LDA = wide, 个案判别 = raw, 分析行号对照 = raw))
snapshot$tables <- tables(res)
stopifnot(identical(names(snapshot$tables), "不同指标组合LDA"),
          !any(grepl("private", rownames(snapshot$tables[[1L]]))))
tools <- jsonlite::parse_json(jsonlite::toJSON(schemas(snapshot), auto_unbox = TRUE))
schema <- tools[[2L]][["function"]]$parameters
stopifnot(identical(schema$required, list("table")), !schema$additionalProperties,
          identical(schema$properties$table$enum, list("不同指标组合LDA")))
read_table <- function(key, ...) query(snapshot, "read_summary", list(table = key, ...))
page <- read_table("不同指标组合LDA")
stopifnot(grepl("column=25", page), !grepl("private-row-|X25", page), nchar(page) < 6000L)
start <- as.integer(sub(".*start=([0-9]+).*", "\\1", page))
stopifnot(start >= 2L, start <= 61L,
          grepl(sprintf("\n%d\t", start), read_table("不同指标组合LDA", start = start), fixed = TRUE),
          grepl("X25\n1675", read_table("不同指标组合LDA", start = 67, column = 25), fixed = TRUE),
          fails(read_table("个案判别")), fails(read_table("不同指标")), fails(read_table("分析行号对照")),
          fails(read_table("不同指标组合LDA", column = "1")), fails(read_table("不同指标组合LDA", start = 68)),
          fails(query(snapshot, "execute", list())))

# 聚类单例和代表对象均不能从工具读取。
cluster <- list(module = "cluster", tables = list(
  方法对照 = data.frame(方法 = "Ward", 单例 = "private-name"),
  各类原始均值 = data.frame(类别 = 1:2, 例数 = c(1L, 4L), 均值 = c(99999, 25), 代表样品 = "private-name")))
snapshot$tables <- tables(cluster)
stopifnot(!grepl("private-name|99999", paste(read_table("方法对照"), read_table("各类原始均值"))),
          grepl("25", read_table("各类原始均值")))

# 真实分析对象在首问时过滤，后续查询不因界面换表而改变。
marks <- read_exam_data(exam_example("multivariate/six.csv"))
marks$code <- paste0("private-score-", seq_len(nrow(marks)))
fit <- run_pca(marks, names(marks)[1:6], id_col = "code", k = 2)
snapshot <- list(module = "pca", data = marks, spec = list(args = list(id_col = "code")),
                 tables = tables(fit))
fit$tables$特征值与贡献率 <- NULL
stopifnot(grepl("特征值与贡献率", read_table("特征值与贡献率")),
          !grepl("code|private-score-", query(snapshot, "describe_data", list())),
          fails(read_table("个体得分")), fails(read_table("分析尺度数据")))
