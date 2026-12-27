# 从安装后的包运行，验证结果和 Shiny 所需文件均不依赖项目目录。
library(examToolkit)
stopifnot(inherits(exam_app(), "shiny.appobj"), length(exam_example()) == 26L)
for (file in exam_example()) {
  dat <- read_exam_data(exam_example(file))
  stopifnot(nrow(dat) > 0L, ncol(dat) == nrow(exam_dictionary(dat)))
}

example_data <- function(file) read_exam_data(exam_example(file))
x <- example_data("multivariate/six.csv")
pca <- run_pca(x, names(x), k = 2)
expected <- stats::prcomp(x, scale. = TRUE)
stopifnot(isTRUE(all.equal(pca$meta$explained, 100 * sum(expected$sdev[1:2]^2) / ncol(x))))
scored <- exam_augment(x, pca)
cl <- run_cluster(scored, attr(scored, "exam_scores"), k = 3, strategy = "kmeans")
stopifnot(nrow(exam_augment(scored, cl)) == nrow(x))

ability <- example_data("multivariate/hs.csv")
fa <- run_fa(ability, paste0("x", 1:9), k = 3)
heart <- example_data("2023/data5.sav")
da <- run_da(heart, c("x1", "x2"), group = "group", group_order = c("2", "1"))
survey <- example_data("regression/datasetC_glm.csv")
bayes <- run_classify(survey, "bmi3", group = "sex")
reg <- example_data("regression/datasetA.csv")
linear <- run_hw1(reg, "glu", c("age", "bmi"))
reference <- stats::lm(glu ~ age + bmi, data = reg)
stopifnot(isTRUE(all.equal(stats::coef(linear$models$full), stats::coef(reference))))
diag_fit <- run_hw2(example_data("regression/datasetB.csv"), "glu", c("age", "bmi", "waist"))
glm_fit <- run_hw3(survey, "glu", "bmi3", covar = "age")
ancova <- run_ancova(example_data("regression/bp.csv"), "post", "group", "base")
rm_fit <- run_rm_anova(example_data("regression/stroke.csv"), "id", between = "group",
                       wide_cols = c("baseline", "y_wk4", "y_wk8"))
for (res in list(pca, fa, cl, da, bayes, linear, diag_fit, glm_fit, ancova, rm_fit)) {
  stopifnot(inherits(res, "exam_res"), length(exam_brief(res)) > 0L, !anyNA(exam_brief(res)),
            is.character(exam_fragments(res)), length(res$tables) > 0L)
}

logistic <- run_classify(survey, "bmi3", group = "sex", method = "logistic")
stopifnot(grepl("obese 与参考组 normal 相比", exam_brief(logistic)[["优势比"]], fixed = TRUE),
          grepl("I(bmi3 = obese)", exam_fragments(logistic)[["Logistic 方程"]], fixed = TRUE))

# 答案中的称呼、计数和行号要与原始数据对应。并列最高分按未舍入得分判断。
brief <- exam_brief(pca)
winner <- which.max(pca$tables$个体得分$PC1)
stopifnot(grepl("名学生", brief["适用性"]),
          grepl("整体成绩", brief["成分含义"]),
          grepl(sprintf("第 %d 行的学生", winner), brief["综合评价"]),
          !any(grepl("样品", c(brief, pca$report_text, exam_brief(cl), exam_fragments(cl)))))

marks <- data.frame(学号 = c("A", "B", NA, "C", "D", "E"),
                    数学 = c(NA, 60, 70, 65, 99, 99), 语文 = c(73, 67, 65, 85, 98, 98))
attr(marks, "exam_file_rows") <- c(2, 4, 5, 6, 8, 10)
rank_text <- function(data, id = NULL) {
  result <- run_pca(data, names(data)[2:3], id_col = id, k = 1)
  if (is.null(id)) stopifnot(identical(result$tables$个体得分$标识, c(4, 5, 6, 8, 10)))
  exam_brief(result)[["综合评价"]]
}
stopifnot(grepl("第 8、10 行的学生", rank_text(marks)),
          grepl("学号为 D、E 的学生", rank_text(marks, "学号")),
          grepl("并列", rank_text(marks, "学号")))
marks$学号[6] <- "D"
stopifnot(grepl("第 8 行", rank_text(marks, "学号")), grepl("第 10 行", rank_text(marks, "学号")))
marks$学号[6] <- NA
stopifnot(grepl("第 10 行的学生", rank_text(marks, "学号")))
names(marks) <- c("id", "x", "y")
stopifnot(!grepl("学生|样品", rank_text(marks)))
attr(marks, "exam_subject") <- "企业"
stopifnot(grepl("第 8、10 行的企业", rank_text(marks)))
stopifnot(grepl("心梗组", paste(exam_fragments(da), collapse = "")))

# 重复测量的排除项是对象编号，不能把它解释为数据行号。
stroke <- example_data("regression/stroke.csv")
stroke$学号 <- 100L + seq_len(nrow(stroke))
stroke$y_wk4[7] <- NA
student_rm <- run_rm_anova(stroke, "学号", between = "group",
                           wide_cols = c("baseline", "y_wk4", "y_wk8"))
stopifnot(!any(grepl("第 107 行", exam_brief(student_rm))))

# 每个模块在运行前和“题型提示”页共用同一组问题，展开后应能读到解答。
guide_ui <- getFromNamespace("exam_guide_ui", "examToolkit")
modules <- getFromNamespace("exam_modules", "examToolkit")
for (module in modules) {
  page <- htmltools::renderTags(guide_ui(module))$html
  items <- strsplit(page, "<details[^>]*>")[[1]][-1]
  stopifnot(length(items) > 0, all(grepl("</summary>", items, fixed = TRUE)))
  for (item in items) {
    text <- trimws(gsub("<[^>]*>", "", strsplit(sub("</details>.*", "", item), "</summary>")[[1]]))
    stopifnot(length(text) == 2L, all(nzchar(text)), endsWith(text[1], "？"))
    for (step in c("怎么选", "看哪里", "怎么写")) {
      stopifnot(grepl(step, text[2], fixed = TRUE))
    }
  }
}
