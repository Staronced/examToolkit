# 本地复算使用包内模拟数据，不调用在线服务。
library(examToolkit)
schema <- getFromNamespace(".qa_analysis_schema", "examToolkit")
reanalyze <- getFromNamespace(".qa_reanalyze", "examToolkit")
parameters <- getFromNamespace(".qa_analysis_args", "examToolkit")
load_data <- function(file) read_exam_data(exam_example(file))
snapshot <- function(module, data, fun, ...) {
  list(module = module, data = data, spec = list(fun = fun, args = list(...)))
}
parse_args <- function(x) jsonlite::parse_json(x, simplifyVector = FALSE)
run <- function(snap, input, pattern) {
  spec <- parse_args(jsonlite::toJSON(schema(snap), auto_unbox = TRUE))
  stopifnot(spec[["function"]]$name == "reanalyze",
            identical(spec[["function"]]$parameters$additionalProperties, FALSE))
  for (field in spec[["function"]]$parameters$properties) {
    if (length(field$enum)) stopifnot(is.list(field$enum), is.null(names(field$enum)))
  }
  out <- reanalyze(snap, parse_args(input))
  stopifnot(length(out) == 1L, nchar(out) <= 6000L, grepl(pattern, out),
            !grepl("PRIVATE|个体得分|个案判别|原始记录表", out))
  invisible(out)
}
reject <- function(snap, input) {
  error <- tryCatch(reanalyze(snap, parse_args(input)), error = identity)
  stopifnot(inherits(error, "error"), !grepl("PRIVATE", conditionMessage(error)))
}

six <- load_data("multivariate/six.csv")
scores <- names(six)
six$student <- paste0("PRIVATE-", seq_len(nrow(six)))
pca <- snapshot("pca", six, "run_pca", vars = scores, id_col = "student", rule = "kaiser")
run(pca, '{"k":2}', "特征值与贡献率")
stopifnot(pca$spec$args$rule == "kaiser",
          parameters(pca, parse_args('{"target":0.85}'))$rule == "cumulative")
for (input in c('{"k":0}', '{"k":1.5}', '{"k":[2]}', '{"k":true}', '{"k":"2"}', '{"k":2,"k":3}',
                '{"k":2,"target":0.8}', '{"vars":["student","V1"]}', '{"all_numeric":1}',
                '{"vars":["V1","V1"]}', '{"vars":["V1",2]}', '{"vars":[["V1"],"V2"]}',
                '{"vars":["PRIVATE","V1"]}', '{"vars":{"a":"V1","b":"V2"}}',
                '{"fun":"run_cluster"}', '{"basis":"covariance"}', '{"formula":"~ ."}', '{"model":null}')) {
  reject(pca, input)
}
fa <- snapshot("fa", load_data("multivariate/hs.csv"), "run_fa", vars = paste0("x", 1:9), k = 3)
run(fa, '{"rotation":"none","method":"pc","compare":false}', "方差贡献")
cluster <- snapshot("cluster", load_data("multivariate/ex1.csv"), "run_cluster", id_col = "民族",
                    vars = c("标化死亡率", "期望寿命"), strategy = "both", linkage = "ward.D2")
run(cluster, '{"k":3,"distance":"manhattan"}', "绝对值距离")
reject(cluster, '{"k":1000000}')
large <- cluster
large$data <- cluster$data[rep(1:6, 350), ]
reject(large, '{"k":3}')
reject(cluster, '{"strategy":"kmeans","distance":"manhattan"}')

# 复现从三指标扩为全部数值候选的操作，检查原方案对照和两种留一口径。
wdbc <- load_data("multivariate/wdbc.csv")
three <- c("concave_points_worst", "radius_worst", "texture_worst")
da <- snapshot("da", wdbc, "run_da", vars = three, id_col = "id", group = "diagnosis")
input <- '{"all_numeric":true,"selection":"stepwise"}'
spec <- parameters(da, parse_args(input))
stopifnot(length(spec$vars) == 30L, identical(spec$compare_vars, three),
          !any(c("id", "diagnosis") %in% spec$vars))
out <- run(da, input, "不同指标组合LDA")
stopifnot(grepl("固定入选指标", out), grepl("指定对照\t留一", out), grepl("筛选后\t回代", out))
reject(da, '{"vars":["id","radius_worst"]}')
reject(da, '{"vars":["diagnosis","radius_worst"]}')
reject(da, '{"selection":"stepwise","keep":["unknown"]}')
reject(da, '{"seed":-1}')
reject(da, '{"selection":"stepwise","f_in":1,"f_out":3}')
stopifnot(grepl("进入条件 F > 3.84", out, fixed = TRUE), grepl("剔除条件 F < 2.71", out, fixed = TRUE))
gastric <- load_data("multivariate/gastric_cancer.csv")
gas <- snapshot("da", gastric, "run_da", vars = paste0("x", 1:5), id_col = "id", group = "group")
run(gas, '{"selection":"stepwise","nested":true}', "嵌套留一")

survey <- load_data("regression/datasetC_glm.csv")
clf <- snapshot("classify", survey, "run_classify", vars = "bmi3", group = "sex")
run(clf, '{"method":"logistic","cutoff":0.4}', "Logistic")
linear <- snapshot("hw1", load_data("regression/datasetA.csv"), "run_hw1", y = "glu", x = "bmi")
run(linear, '{"vars":["age","bmi"],"alpha_in":0.03}', "回归")
reject(linear, '{"vars":["age","id"]}')
diagnose <- snapshot("hw2", load_data("regression/datasetB.csv"), "run_hw2",
                     y = "glu", x = c("age", "bmi", "waist"), id_col = "id")
run(diagnose, '{"exclude_rows":[2],"robust_type":"HC1"}', "稳健")
reject(diagnose, '{"exclude_rows":[9999]}')
one <- snapshot("hw3", survey, "run_hw3", y = "glu", factors = "bmi3")
run(one, '{"factors":["sex"]}', "均值")
run(one, '{"factors":["sex","bmi3"]}', "交互")
run(one, '{"block":"sex"}', "区组")
run(one, '{"covar":"age"}', "斜率")
cut <- snapshot("hw3", survey, "run_hw3_cut", y = "glu", x = "age", break_sets = list(50))
run(cut, '{"cuts":[40,60]}', "分组")
reject(cut, '{"cuts":[60,40]}')
anc <- snapshot("hw4_ancova", load_data("regression/bp.csv"), "run_ancova",
                y = "post", group = "group", base = "base")
run(anc, '{"ref":"方案A"}', "斜率")
wide <- snapshot("hw4_rm", load_data("regression/stroke.csv"), "run_rm_anova",
                 id = "id", between = "group", wide_cols = c("baseline", "y_wk4", "y_wk8"))
run(wide, '{"wide_cols":["baseline","y_wk8"]}', "2 个时点")
long <- snapshot("hw4_rm", load_data("regression/df_long.csv"), "run_rm_anova",
                 id = "patient_id", between = "group", within = "time", dv = "hba1c")
run(long, '{"between":""}', "重复测量")
reject(long, '{"between":"patient_id"}')
