# 从包根目录执行 Rscript tools/make_examples.R，重建 26 份模拟练习数据。
# 所有观测均为程序生成。疾病、指标及地区名称只用于演示变量类型和分析步骤。
# 此脚本不读任何原始文件。安装和使用软件包时无需运行它。
out <- file.path("inst", "examples")
for (folder in c("multivariate", "regression", "2023")) {
  dir.create(file.path(out, folder), recursive = TRUE, showWarnings = FALSE)
}
set.seed(20261227)

csv <- function(file, data) {
  write.csv(data, file.path(out, file), row.names = FALSE, fileEncoding = "UTF-8", na = "")
}

sav <- function(number, data, labels = NULL) {
  for (field in names(labels)) attr(data[[field]], "label") <- labels[[field]]
  haven::write_sav(data, file.path(out, "2023", paste0("data", number, ".sav")))
}

bound <- function(x, lower, upper) pmin(pmax(x, lower), upper)

# 同一组指标共享一个潜在得分。各题的随机误差相互独立。
latent_items <- function(score, loading) {
  n <- length(score)
  errors <- matrix(rnorm(n * length(loading)), n)
  outer(score, loading) + sweep(errors, 2, sqrt(1 - loading^2), "*")
}

# 六项成绩有两个相关的维度，最后一科的原始方差较小。
n <- 200L
math <- rnorm(n)
languages <- .23 * math + sqrt(1 - .23^2) * rnorm(n)
scores <- cbind(latent_items(math, c(.90, .87, .88)),
                latent_items(languages, c(.90, .88, .38)))
scores <- sweep(scores, 2, c(11, 11, 12, 10, 10, 3), "*")
scores <- sweep(scores, 2, c(75, 76, 74, 79, 77, 80), "+")
csv("multivariate/six.csv", as.data.frame(bound(round(scores), 0, 100)))

# 三个测验领域。第九题兼有空间和速度成分，可讨论交叉载荷。
n <- 301L
general <- rnorm(n)
spatial <- .45 * general + sqrt(1 - .45^2) * rnorm(n)
verbal <- .55 * general + sqrt(1 - .55^2) * rnorm(n)
speed <- .35 * general + sqrt(1 - .35^2) * rnorm(n)
tests <- cbind(latent_items(spatial, c(.77, .61, .80)),
               latent_items(verbal, c(.87, .89, .85)),
               latent_items(speed, c(.71, .69, .57)))
tests[, 9] <- tests[, 9] + .43 * spatial
colnames(tests) <- paste0("x", 1:9)
ability <- data.frame(id = seq_len(n), sex = sample(1:2, n, TRUE),
                      ageyr = sample(11:16, n, TRUE), agemo = sample(0:11, n, TRUE),
                      school = sample(c("School A", "School B"), n, TRUE),
                      grade = sample(7:8, n, TRUE), round(bound(5 + 1.35 * tests, 0, 10), 2))
csv("multivariate/hs.csv", ability)

n <- 30L
strength <- rnorm(n, 42, 8)
grip <- data.frame(SEQN = 1000L + seq_len(n),
                   L_max = round(strength + rnorm(n, 0, 3), 1),
                   R_max = round(strength + 2 + rnorm(n, 0, 4), 1))
csv("multivariate/grip.csv", grip)

n <- 18L
academic <- rnorm(n)
artistic <- rnorm(n)
students <- data.frame(id = seq_len(n), math = 72 + 11 * academic + rnorm(n, 0, 6),
                       chinese = 75 + 8 * academic + rnorm(n, 0, 6),
                       general = 66 + 8 * academic + rnorm(n, 0, 6),
                       music = 73 + 9 * artistic + rnorm(n, 0, 8),
                       art = 77 + 10 * artistic + rnorm(n, 0, 7),
                       iq = 100 + 11 * academic + rnorm(n, 0, 8))
students[2:6] <- lapply(students[2:6], bound, lower = 0, upper = 100)
csv("multivariate/students.csv", round(students))

# 样品聚类。前后各三个样品，便于指定第 1、4 行为初始中心。
communities <- data.frame(民族 = paste0(c("甲", "乙", "丙", "丁", "戊", "己"), "族"),
                          标化死亡率 = round(rnorm(6, rep(c(6, 10), each = 3), .4), 2),
                          期望寿命 = round(rnorm(6, rep(c(73, 64), each = 3), 1.5), 2))
csv("multivariate/ex1.csv", communities)

# 变量聚类。由总体尺度及四种局部特征构造正定相关阵。
body_names <- c("上体长", "手臂长", "胸围", "颈围", "总肩宽", "前胸宽", "后背宽",
                "前腰节高", "后腰节高", "总体高", "身高", "下体长", "腰围", "臀围")
domain <- c(1, 1, 2, 2, 3, 3, 3, 1, 1, 4, 4, 4, 2, 2)
loading <- cbind(runif(14, .34, .57), diag(4)[domain, ] * runif(14, .56, .74))
body <- tcrossprod(loading)
diag(body) <- 1
colnames(body) <- body_names
csv("multivariate/ex2_corr.csv", data.frame(V1 = body_names, round(body, 5)))

# 地名用于对象标识，各组和指标均为假设值。指定一个特殊点供删点对照。
region <- c("北京", "天津", "河北", "山西", "内蒙古", "辽宁", "吉林", "黑龙江",
            "上海", "江苏", "浙江", "安徽", "福建", "江西", "山东", "河南", "湖北",
            "湖南", "广东", "广西", "海南", "重庆", "四川", "贵州", "云南", "西藏",
            "陕西", "甘肃", "青海", "宁夏", "新疆")
n <- length(region)
service <- sample(rep(1:4, length.out = n))
service[region == "西藏"] <- 5L
indicator <- function(centres, sd) round(rnorm(n, centres[service], sd), 1)
provinces <- data.frame(
  地区 = region, "年末人口(万人)" = sample(350:11500, n),
  居民年就诊次数 = round(runif(n, 4, 11), 2),
  每千人口入院人次 = indicator(c(125, 185, 205, 155, 101), 10),
  "病床使用率(%)" = round(runif(n, 56, 91), 1),
  "平均住院日(日)" = round(runif(n, 7, 12), 1),
  床位周转次数 = indicator(c(29, 38, 30, 36, 21), 1.4),
  "新生儿访视率(%)" = round(runif(n, 93, 99), 1),
  "3岁以下儿童系统管理率(%)" = indicator(c(91, 96, 97, 92, 82), .7),
  "孕产妇系统管理率(%)" = indicator(c(88, 94, 89, 94, 76), 1.2),
  "住院分娩率(%)" = round(runif(n, 98, 100), 1), check.names = FALSE)
csv("multivariate/provinces.csv", provinces)

# 两组判别。阳性组的离散程度较大，用于对照线性与二次判别。
group <- rep(1:2, c(94, 46))
n <- length(group)
case <- group == 2
gastric <- data.frame(id = seq_len(n), group,
                      group_label = ifelse(case, "cancer", "non_cancer"),
                      x1 = bound(round(2 * rnorm(n, .6 + 1.8 * case, .55 + .48 * case)) / 2, 0, 4),
                      x2 = round(rnorm(n, 151 + 31 * case, 24 + 11 * case), 1),
                      x3 = round(rnorm(n, 281 - 26 * case, 54), 1),
                      x4 = round(plogis(rnorm(n, -.7 + .83 * case, .9)), 3),
                      x5 = round(plogis(rnorm(n, -1 + .72 * case, 1.2)), 3))
csv("multivariate/gastric_cancer.csv", gastric)

# 三组模拟花萼、花瓣测量值，组内有共同的大小成分。
species <- rep(1:3, each = 50)
size <- rnorm(length(species))
flower_measure <- function(centres, scale, noise) {
  round(centres[species] + size * scale + rnorm(length(size), 0, noise), 2)
}
flowers <- data.frame(Sepal.Length = flower_measure(c(5.2, 5.9, 6.5), .28, .35),
                      Sepal.Width = flower_measure(c(3.5, 2.8, 3.1), .1, .26),
                      Petal.Length = flower_measure(c(1.7, 4.2, 5.3), .19, .37),
                      Petal.Width = flower_measure(c(.4, 1.4, 1.9), .05, .15),
                      Species = c("setosa", "versicolor", "virginica")[species])
csv("multivariate/iris.csv", flowers)

# 30 个正值形态指标，保留均值、标准误和极值的命名规则。
# 共享大小与形状成分造成相关性，独立误差保证组内协方差阵可估。
n <- 569L
diagnosis <- sample(rep(c("B", "M"), c(357, 212)))
size <- rnorm(n, 1.7 * (diagnosis == "M"))
shape <- rnorm(n, 1.35 * (diagnosis == "M"))
wdbc <- data.frame(id = 10000L + seq_len(n), diagnosis)
level <- c(radius = 13, texture = 18, perimeter = 83, area = 510, smoothness = .095,
           compactness = .08, concavity = .06, concave_points = .04, symmetry = .17,
           fractal_dimension = .06)
signal <- cbind(.14 * size, .10 * shape, .15 * size, .29 * size, .05 * shape,
                .31 * shape, .45 * shape, .31 * shape + .12 * size, .05 * shape, .02 * size)
for (i in seq_along(level)) {
  field <- names(level)[i]
  mean_value <- level[i] * exp(signal[, i] + rnorm(n, 0, .08))
  se <- mean_value * exp(rnorm(n, -3, .38))
  peak <- mean_value + se * runif(n, 2, 6)
  wdbc[[paste0(field, "_mean")]] <- signif(mean_value, 6)
  wdbc[[paste0(field, "_se")]] <- signif(se, 6)
  wdbc[[paste0(field, "_worst")]] <- signif(peak, 6)
}
fields <- unlist(lapply(c("mean", "se", "worst"), function(key) paste(names(level), key, sep = "_")))
csv("multivariate/wdbc.csv", wdbc[c("id", "diagnosis", fields)])

# 五种 SPSS 文件结构。各例仅沿用变量格式和分组编码。
n <- 61L
pollution <- rnorm(n)
air <- data.frame(day = 300:360,
                  i_tsp = round(exp(5.1 + .31 * pollution + rnorm(n, 0, .21))),
                  i_so2 = round(exp(3.8 + .34 * pollution + rnorm(n, 0, .28))),
                  i_nox = round(exp(5.3 + .27 * pollution + rnorm(n, 0, .19))))
sav(1, air)

n <- 223L
general <- rnorm(n)
domains <- rep(1:4, c(4, 4, 5, 4))
response <- matrix(0, nrow = n, ncol = length(domains))
for (j in unique(domains)) {
  trait <- .46 * general + sqrt(1 - .46^2) * rnorm(n)
  response[, domains == j] <- latent_items(trait, runif(sum(domains == j), .7, .84))
}
colnames(response) <- paste0("x", 1:17)
survey <- as.data.frame(bound(round(3.5 + 1.3 * response), 1, 6))
items <- c("业务用房", "医疗设备", "技术水平", "办公条件", "报酬收入", "发展信心",
           "住房分配", "住房现状", "考评制度", "待遇公平", "职工利益", "管理水平",
           "听取意见", "社会尊重", "发展前途", "适应工作", "福利待遇")
sav(2, survey, setNames(items, names(survey)))

n <- 300L
ear_type <- sample(rep(1:5, each = n / 5))
lengths <- round(rnorm(n, c(5, 5.7, 6.4, 6.8, 7)[ear_type], .29), 2)
widths <- round(rnorm(n, c(2.6, 3.4, 2.8, 3.6, 3.2)[ear_type], .18), 2)
offsets <- round(rnorm(n, c(1.5, 1.6, 2, 2.3, 1.5)[ear_type], .16), 2)
ear <- data.frame(EC = lengths, EK = widths, EZ = offsets,
                  EI = 100 * widths / lengths, AI = 100 * offsets / widths,
                  EX = ear_type, ECX = sample(1:4, n, TRUE))
sav(3, ear, c(EC = "耳长", EK = "耳宽", EZ = "耳外展距", EI = "耳指数(耳宽/耳长)",
              AI = "外展指数(耳外展距/耳宽)", EX = "耳型", ECX = "耳垂型"))

n <- 60L
g <- rep(1:3, each = 20)
vision <- data.frame(age = round(rnorm(n, 41 + 9 * g, 9)),
                     vision = round(plogis(rnorm(n, 3 - g, .8)), 2),
                     at = round(rnorm(n, 13 + g, .88), 2),
                     bt = round(rnorm(n, 40 + 5 * g, 4), 2),
                     bv = round(rnorm(n, 290 + 87 * g, 60), 2), g)
sav(4, vision)

n <- 40L
group <- rep(1:2, each = 20)
heart <- data.frame(x1 = round(rnorm(n, c(228, 180)[group], 34)),
                    x2 = round(rnorm(n, c(36, 53)[group], 10)),
                    group = haven::labelled(group, c(心梗组 = 1L, 对照组 = 2L)))
sav(5, heart, c(x1 = "TC", x2 = "HDL"))

# 多重回归、共线性与影响点诊断。两门课的 datasetB 共用模拟观测。
n <- 200L
age <- sample(30:78, n, TRUE)
bmi <- round(23 + .07 * (age - 50) + rnorm(n, 0, 3.4), 1)
glu <- 5 + .029 * (age - 50) + .082 * (bmi - 23) + rnorm(n, 0, .56)
csv("regression/datasetA.csv", data.frame(id = seq_len(n), age, bmi, glu = round(glu, 2)))

n <- 150L
age <- sample(22:72, n, TRUE)
bmi <- round(rnorm(n, 24, 3.2), 1)
waist <- round(23 + 2.5 * bmi + rnorm(n, 0, 1.9), 1)
glu <- 5 + .03 * (age - 45) + .1 * (bmi - 24) + rnorm(n, 0, .15 + .006 * (age - 22))
# 最后两行分别用于演示高杠杆和较大的学生化残差。
bmi[n - 1] <- 37.2
waist[n - 1] <- 128.4
glu[n - 1] <- 8.6
glu[n] <- glu[n] + 3.6
blood <- data.frame(age, bmi, waist, glu = round(glu, 2), id = seq_len(n))
csv("regression/datasetB.csv", blood)
csv("multivariate/datasetB.csv", blood)

n <- 27L
tc <- round(rlnorm(n, 1.75, .21), 2)
tg <- round(rlnorm(n, .6, .64), 2)
insulin <- round(rlnorm(n, 1.7, .6), 2)
hba1c <- round(rnorm(n, 9, 1.5), 2)
glucose <- round(3 + .85 * hba1c + .32 * tg - .13 * insulin + rnorm(n), 2)
csv("regression/diabetes27_hw.csv", data.frame(id = seq_len(n), tc, tg, insulin, hba1c, glucose))

# 一般线性模型与析因设计。
n <- 240L
sex <- sample(rep(c("male", "female"), each = n / 2))
age <- sample(30:78, n, TRUE)
bmi <- round(23 + .07 * (age - 50) + .95 * (sex == "male") + rnorm(n, 0, 3.6), 1)
bmi3 <- cut(bmi, c(-Inf, 24, 28, Inf), labels = c("normal", "overwt", "obese"), right = FALSE)
glu <- round(5 + .034 * (age - 50) + .105 * (bmi - 23) + rnorm(n, 0, .67), 2)
ov <- ifelse(bmi >= 24, "yes", "no")
csv("regression/datasetC_glm.csv", data.frame(id = seq_len(n), sex, age, bmi, glu, bmi3, ov))

dose <- expand.grid(a = 1:3, b = 1:3, replicate = 1:6)
reduction <- with(dose, 4 + 3 * (a - 1) + 2 * (b - 1) + 3 * (a - 1) * (b - 1))
drugs <- data.frame(编号 = seq_len(nrow(dose)),
                    药物A剂量 = c("A1(10mg)", "A2(20mg)", "A3(30mg)")[dose$a],
                    药物B剂量 = c("B1(2.5mg)", "B2(5mg)", "B3(10mg)")[dose$b],
                    SBP下降值_mmHg = round(reduction + rnorm(nrow(dose), 0, 2.9), 2))
csv("regression/data.csv", drugs)

# 协方差分析。两组采用共同斜率，三组设置不同斜率。
n <- 100L
group <- rep(c("方案A", "方案B"), each = n / 2)
base <- round(rnorm(n, 145 + 8 * (group == "方案B"), 11))
post <- round(130 + .93 * (base - 149) + 7 * (group == "方案B") + rnorm(n, 0, 8))
csv("regression/bp.csv", data.frame(id = seq_len(n), group, base, post))

n <- 90L
g <- rep(1:3, each = 30)
group <- c("方案A", "方案B", "方案C")[g]
pre <- round(rnorm(n, 60 + 2 * g, 9), 2)
post <- round(68 + 4 * g + c(.43, .85, 1.35)[g] * (pre - 63) + rnorm(n, 0, 5))
csv("regression/knee3.csv", data.frame(id = seq_len(n), group, pre, post))

# 重复测量。宽表与长表包含同一批模拟对象，时点按测量顺序排列。
n <- 40L
id <- 1000L + seq_len(n)
group <- rep(c("A药组", "B药组"), each = n / 2)
start <- rnorm(n, 8.3, .73)
dm <- data.frame(id, group, hba1c_0 = round(start, 1),
                 hba1c_3 = round(start - .47 - .48 * (group == "A药组") + rnorm(n, 0, .38), 1),
                 hba1c_6 = round(start - .95 - .86 * (group == "A药组") + rnorm(n, 0, .65), 1))
csv("regression/dm.csv", dm)
long <- data.frame(patient_id = rep(id, each = 3), group = rep(group, each = 3),
                   time = rep(names(dm)[3:5], n), hba1c = as.vector(t(dm[3:5])))
csv("regression/df_long.csv", long)

n <- 60L
group <- rep(c("新型训练组", "常规训练组"), each = n / 2)
age <- sample(46:82, n, TRUE)
baseline <- round(rnorm(n, 44, 6))
y_wk4 <- round(baseline + 6 + 3 * (group == "新型训练组") + rnorm(n, 0, 3))
y_wk8 <- round(baseline + 10 + 8 * (group == "新型训练组") + rnorm(n, 0, 6))
csv("regression/stroke.csv", data.frame(id = seq_len(n), group, age, baseline, y_wk4, y_wk8))
