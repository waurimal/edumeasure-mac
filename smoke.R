# Run a few textbook analyses with the module that was just built (args: module library, data folder)
a <- commandArgs(TRUE)
app <- a[3]
.libPaths(c(a[1], file.path(app, "Resources/modules/base/R"), file.path(app, "Resources/modules/jmv/R"), .libPaths()))
library(edmeasure)
rd <- function(f) read.csv(file.path(a[2], f), fileEncoding = "UTF-8-BOM")
near <- function(x, y, tol) any(abs(suppressWarnings(as.numeric(unlist(x))) - y) < tol, na.rm = TRUE)
ok <- c(
  irt = near(irtcompare(rd("ch10_irt_binary.csv"), items = sprintf("item_%02d", 1:20))$comp$asDF, 10817.01, .1),
  cfa = {
    d <- rd("ch08_burnout_cfa.csv")
    r <- cfavalid(d, f1 = sprintf("BO_%02d", 1:7), f1name = "EE", f2 = sprintf("BO_%02d", 8:12), f2name = "DP", f3 = sprintf("BO_%02d", 13:16), f3name = "PA")
    any(vapply(r$items, function(x) inherits(x, "Table") && near(x$asDF, 201.18, .01), TRUE)) },
  dif = near(difanalysis(rd("ch13_dif.csv"), items = sprintf("item_%02d", 1:20), group = "gender", focal = "1")$mhtab$asDF, -1.86, .01))
cat("SMOKE", paste(names(ok), ok, collapse = " "), if (all(ok)) "SMOKE_OK" else "SMOKE_FAILED", "\n")
