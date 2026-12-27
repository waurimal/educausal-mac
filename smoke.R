# 방금 만든 모듈로 책의 분석 몇 개를 돌려 값을 견준다 (인자: 모듈 라이브러리, 데이터 폴더, jamovi Contents 폴더)
a <- commandArgs(TRUE); app <- a[3]
.libPaths(c(a[1], file.path(app, "Resources/modules/base/R"), file.path(app, "Resources/modules/jmv/R"), .libPaths()))
library(educausal)
rd <- function(f) read.csv(file.path(a[2], f), fileEncoding = "UTF-8-BOM")
run <- function(cls, d, ...) { x <- get(paste0(cls, "Class"))$new(options = get(paste0(cls, "Options"))$new(...), data = d); x$run(); x$results }
vals <- function(r) { o <- NULL; for (it in r$items) if (inherits(it, "Table")) o <- c(o, unlist(it$asDF)) else if (inherits(it, c("Group", "Array"))) o <- c(o, vals(it)); o }
near <- function(r, y, tol = .0005) any(abs(suppressWarnings(as.numeric(vals(r))) - y) < tol, na.rm = TRUE)
K <- "ses -> reading\nses -> tutoring\nreading -> tutoring\ntutoring -> math\nreading -> math"
P <- list(dep = "achieve", z = "innovation", covs = c("ses", "urban", "pretest", "interest"))
M <- list(dep = "achieve", z = "afterschool", covs = c("ses", "pretest", "motivation"), cluster = "school")
t1 <- function(e) isTRUE(tryCatch(e, error = function(e) { cat("ERR", conditionMessage(e), "\n"); FALSE }))
ok <- c(
  dagdata = t1(near(run("dagdata", rd("ch06_known.csv"), vars = c("ses", "reading", "tutoring", "math"), code = K, treat = "tutoring", outcome = "math", path = TRUE, disc = TRUE), .335160)),
  rct = t1(near(run("rct", rd("ch07_trial.csv"), dep = "posttest", z = "assigned", covs = c("pretest", "female"), recv = "attended"), 3.577)),
  match = t1(near(do.call(run, c(list("psmatch", rd("ch10_school.csv")), P)), 3.606506)),
  weight = t1(near(do.call(run, c(list("psweight", rd("ch10_school.csv")), P, list(reps = 300))), 2.977291)),
  mlmatch = t1(near(do.call(run, c(list("psmatch", rd("ch10_afterschool.csv")), M, list(scope = "within"))), 3.194617)),
  mlschool = t1(near(run("psmatch", rd("ch10_innoschool.csv"), dep = "achieve", z = "innovation", covs = c("ses", "urban", "pretest"), cluster = "school"), 2.200317)),
  mlweight = t1(near(do.call(run, c(list("psweight", rd("ch10_afterschool.csv")), M, list(psmodel = "fixed", reps = 100))), 2.910790)),
  sens = t1(near(run("sens", rd("ch12_camp.csv"), dep = "achieve", z = "camp", covs = c("pretest", "ses"), bench = c("ses", "pretest")), 3.509143)),
  did = t1(near(run("did", rd("ch13_start.csv"), dep = "sleep", z = "late", time = "year", cluster = "school", covs = "female", start = 2014), 15.11361)),
  iv = t1(near(run("iv", rd("ch15_scholarship.csv"), dep = "workhours", z = "received", inst = "lottery", covs = c("need", "female")), -4.046551)),
  rdd = t1(near(run("rdd", rd("ch16_support.csv"), dep = "posttest", rv = "score", recv = "joined", covs = c("ses", "female"), cut = 60, side = "below"), 3.877846)),
  med = t1(near(run("cmed", rd("ch17_program.csv"), dep = "achieve", z = "program", med = "efficacy", covs = c("pretest", "ses")), 2.813991)),
  hte = t1(near(run("hte", rd("ch18_tutoring.csv"), dep = "posttest", z = "tutoring", mods = c("pretest", "motivation", "ses", "female", "siblings", "reading"), covs = NULL, forest = TRUE), 3.071367, .02))
)
cat("SMOKE", paste(names(ok), ok, collapse = " "), if (all(ok)) "SMOKE_OK" else "SMOKE_FAILED", "\n")
