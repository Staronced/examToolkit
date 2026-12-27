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
