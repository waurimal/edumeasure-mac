# Run a few textbook analyses with the module that was just built (args: module library, data folder)
a <- commandArgs(TRUE)
app <- a[3]
.libPaths(c(a[1], file.path(app, "Resources/modules/base/R"), file.path(app, "Resources/modules/jmv/R"), .libPaths()))
library(edmeasure)
rd <- function(f) read.csv(file.path(a[2], f), fileEncoding = "UTF-8-BOM")
near <- function(x, y, tol) any(abs(suppressWarnings(as.numeric(unlist(x))) - y) < tol, na.rm = TRUE)
i20 <- sprintf("item_%02d", 1:20)
des <- "p = a,b,a,b,a,b,a,b,a,b,a,b; s = 1,1,1,1,2,2,2,2,3,3,3,3"
ok <- c(
  mirt2 = near(irtmulti(rd("ch12_math2d.csv"), f1 = i20[c(1:8, 17:20)], f2 = i20[9:20])$comp$asDF, 18080.61, .1),
  nlm = near(irtcompare(rd("ch11_options.csv"), items = sprintf("opt_%02d", 1:12), type = "choice", key = "2,4,1,3,2,1,4,3,3,2,4,1")$comp$asDF, 20440.31, .1),
  lltm = near(irtexplain(rd("ch13_explain.csv"), items = i20[1:12], covs = "support", design = des)$comp$asDF, 7688.07, .1),
  cvi = near(do.call(contentval, list(data = rd("ch06_content.csv"), rel = paste0("rel", 1:7), item = "item"))$scale$asDF, .842857, .00001),
  irt = near(irtcompare(rd("ch10_irt_binary.csv"), items = sprintf("item_%02d", 1:20))$comp$asDF, 10817.01, .1),
  cfa = {
    d <- rd("ch08_burnout_cfa.csv")
    r <- cfavalid(d, f1 = sprintf("BO_%02d", 1:7), f1name = "EE", f2 = sprintf("BO_%02d", 8:12), f2name = "DP", f3 = sprintf("BO_%02d", 13:16), f3name = "PA")
    any(vapply(r$items, function(x) inherits(x, "Table") && near(x$asDF, 201.18, .01), TRUE)) },
  gst = near(gstudy(rd("ch05_nested.csv"), person = "person", facet1 = "rater", facet2 = "task", score = "score", struct1 = "p")$coef$asDF, .7109, .0005),
  wk = near(agreement(rd("ch04_rater.csv"), ref = "rater1_score", comps = "rater2_score", weight = "squared")$pairs$asDF, .9091, .0001),
  mst = near(do.call(catsim, list(data = rd("ch14_cat.csv"), items = sprintf("item_%03d", 1:100), mst = TRUE))$sim$asDF, .32154, .0001),
  dif = near(difanalysis(rd("ch15_dif.csv"), items = sprintf("item_%02d", 1:20), group = "gender", focal = "1")$mhtab$asDF, -1.86, .01))
cat("SMOKE", paste(names(ok), ok, collapse = " "), if (all(ok)) "SMOKE_OK" else "SMOKE_FAILED", "\n")
