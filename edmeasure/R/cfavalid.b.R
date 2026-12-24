cfavalidClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "cfavalidClass",
    inherit = cfavalidBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_cfavalid(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .init = function() .apaVis(self),
        .factors = function () 
        {
            o <- self$options
            fs <- list()
            for (i in 1:5) {
                v <- o[[paste0("f", i)]]
                if (length(v) == 0) 
                    next
                nm <- trimws(o[[paste0("f", i, "name")]])
                if (!nzchar(nm)) 
                    nm <- paste0("F", i)
                if (nm %in% names(fs)) 
                    stop(paste0("요인 이름이 겹칩니다: ", nm, ". 요인마다 다른 이름을 붙이세요."))
                fs[[nm]] <- v
            }
            fs
        },

        .fm = function (fit) 
        {
            fm <- lavaan::fitMeasures(fit)
            rob <- self$options$estimator == "MLR"
            g <- function(a, b) if (rob && !is.na(fm[b])) 
                fm[[b]]
            else fm[[a]]
            list(chisq = g("chisq", "chisq.scaled"), df = fm[["df"]], p = g("pvalue", "pvalue.scaled"), 
                cfi = g("cfi", "cfi.robust"), tli = g("tli", "tli.robust"), rmsea = g("rmsea", "rmsea.robust"), 
                rlo = g("rmsea.ci.lower", "rmsea.ci.lower.robust"), rhi = g("rmsea.ci.upper", "rmsea.ci.upper.robust"), 
                srmr = fm[["srmr"]], aic = fm[["aic"]], bic = fm[["bic"]])
        },

        .run0 = function() 
        {
            o <- self$options
            fs <- private$.factors()
            if (length(fs) == 0) 
                return()
            if (any(sapply(fs, length) < 2)) 
                stop("각 요인에는 문항이 2개 이상 있어야 합니다.")
            items <- unlist(fs)
            if (any(duplicated(items))) 
                stop("한 문항이 두 요인에 들어 있습니다.")
            d <- .numdf(self$data[, items, drop = FALSE])
            # 한글·빈칸이 든 문항·요인 이름도 쓸 수 있도록 lavaan에는 안전한 이름(X1, L1 …)을 넘기고 결과에는 원래 이름을 쓴다
            show <- paste(sprintf("%s =~ %s", names(fs), sapply(fs, function(v) paste(v, collapse = " + "))), 
                collapse = "\n")
            fnames <- names(fs)
            xcode <- stats::setNames(paste0("X", seq_along(items)), items)
            icode <- stats::setNames(items, unname(xcode))
            names(d) <- unname(xcode[items])
            fs <- stats::setNames(lapply(fs, function(v) unname(xcode[v])), paste0("L", seq_along(fs)))
            items <- unname(xcode)
            flab <- stats::setNames(fnames, names(fs))
            if (!is.null(o$group)) 
                d$.grp <- as.character(self$data[[o$group]])
            d <- d[stats::complete.cases(d), , drop = FALSE]
            model <- paste(sprintf("%s =~ %s", names(fs), sapply(fs, function(v) paste(v, collapse = " + "))), 
                collapse = "\n")
            self$results$syntax$setContent(show)
            fit <- lavaan::cfa(model, data = d, estimator = o$estimator)
            if (!lavaan::lavInspect(fit, "converged")) 
                stop("모형이 수렴하지 않았습니다.")
            nf <- length(fs)
            tab <- self$results$fit
            tab$addRow(rowKey = "k", values = c(list(model = paste0(nf, "요인 모형")), private$.fm(fit)))
            if (o$onefactor && nf > 1) {
                fit1 <- lavaan::cfa(paste("G =~", paste(items, collapse = " + ")), data = d, estimator = o$estimator)
                tab$addRow(rowKey = "one", values = c(list(model = "1요인 모형"), private$.fm(fit1)))
                a <- lavaan::lavTestLRT(fit1, fit)
                self$results$comp$addRow(rowKey = 1, values = list(comp = paste0("1요인 vs ", nf, 
                    "요인"), dchisq = a[2, "Chisq diff"], ddf = a[2, "Df diff"], p = a[2, "Pr(>Chisq)"]))
                if (o$estimator == "MLR") 
                    self$results$comp$setNote("sb", "MLR: Satorra-Bentler 척도 보정 차이 검정.")
            }
            if (o$estimator == "MLR") 
                tab$setNote("r", "MLR: χ²·CFI·TLI·RMSEA는 강건(척도 보정) 값.")
            tab$setNote("n", paste0("N = ", nrow(d), " (결측 행 제외)."))
            std <- lavaan::standardizedSolution(fit)
            ld <- std[std$op == "=~", ]
            if (o$loadings) {
                for (i in seq_len(nrow(ld))) self$results$loads$addRow(rowKey = i, values = list(factor = flab[[ld$lhs[i]]], 
                    item = icode[[ld$rhs[i]]], est = ld$est.std[i], se = ld$se[i], p = ld$pvalue[i], r2 = ld$est.std[i]^2))
            }
            ave <- c()
            cr <- c()
            for (f in names(fs)) {
                lam <- ld$est.std[ld$lhs == f]
                err <- 1 - lam^2
                ave[f] <- sum(lam^2)/(sum(lam^2) + sum(err))
                cr[f] <- sum(lam)^2/(sum(lam)^2 + sum(err))
            }
            if (o$avecr) {
                for (f in names(fs)) {
                    j <- if (ave[f] >= 0.5 && cr[f] >= 0.7) 
                        "지지"
                    else if (cr[f] >= 0.7) 
                        "AVE 미흡"
                    else "미흡"
                    self$results$conv$addRow(rowKey = f, values = list(factor = flab[[f]], k = length(fs[[f]]), 
                        ave = ave[f], sqave = sqrt(ave[f]), cr = cr[f], alpha = .alpha(d[, fs[[f]]]), 
                        judge = j))
                }
                self$results$conv$setNote("c", "기준: AVE ≥ .50, CR ≥ .70 (Fornell & Larcker, 1981; Hair et al.).")
            }
            if (nf > 1) {
                phi <- lavaan::lavInspect(fit, "cor.lv")[names(fs), names(fs)]
                if (o$fornell) {
                    t2 <- self$results$fl
                    for (f in names(fs)) t2$addColumn(name = f, title = flab[[f]], type = "number", format = "zto")
                    bad <- c()
                    for (i in seq_along(fs)) {
                        vals <- list(factor = fnames[i])
                        for (j in seq_along(fs)) {
                          if (j < i) {
                            vals[[names(fs)[j]]] <- phi[i, j]
                            if (abs(phi[i, j]) >= min(sqrt(ave[i]), sqrt(ave[j]))) 
                              bad <- c(bad, paste(fnames[j], fnames[i], sep = "-"))
                          }
                          else if (j == i) {
                            vals[[names(fs)[j]]] <- sqrt(ave[i])
                          }
                          else {
                            vals[[names(fs)[j]]] <- ""
                          }
                        }
                        t2$addRow(rowKey = i, values = vals)
                    }
                    t2$setNote("fl", if (length(bad) == 0) 
                        "모든 요인 쌍에서 √AVE가 요인 간 상관보다 커 판별 타당도가 지지된다."
                    else paste0("√AVE ≤ |상관|인 쌍: ", paste(bad, collapse = ", "), " → 판별 타당도 검토 필요."))
                }
                if (o$htmt) {
                    R <- abs(stats::cor(d[, items]))
                    t3 <- self$results$ht
                    for (f in names(fs)) t3$addColumn(name = f, title = flab[[f]], type = "number", format = "zto")
                    mono <- function(v) {
                        r <- R[v, v]
                        mean(r[lower.tri(r)])
                    }
                    for (i in seq_along(fs)) {
                        vals <- list(factor = fnames[i])
                        for (j in seq_along(fs)) {
                          if (j < i) {
                            het <- mean(R[fs[[i]], fs[[j]]])
                            vals[[names(fs)[j]]] <- het/sqrt(mono(fs[[i]]) * mono(fs[[j]]))
                          }
                          else vals[[names(fs)[j]]] <- ""
                        }
                        t3$addRow(rowKey = i, values = vals)
                    }
                    t3$setNote("h", "기준: HTMT < .85(엄격) 또는 < .90 (Henseler et al., 2015). 문항 간 상관 기반.")
                }
            }
            if (!is.null(o$group)) {
                ng <- length(unique(d$.grp))
                if (ng < 2) 
                    stop("집단 변수에 집단이 2개 이상 있어야 합니다.")
                steps <- list(list(lab = "형태 동일성", eq = NULL), list(lab = "측정단위 동일성", 
                    eq = "loadings"), list(lab = "절편 동일성", eq = c("loadings", "intercepts")))
                if (o$strict) 
                    steps[[4]] <- list(lab = "오차분산 동일성", eq = c("loadings", "intercepts", 
                        "residuals"))
                part <- trimws(unlist(strsplit(o$partial, "[,;\n]")))
                part <- part[nzchar(part)]
                partBad <- character()
                if (length(part) > 0) {
                    conv <- lapply(part, function(p) {
                        m <- regmatches(p, regexec("^(.+?)\\s*(=~|~~|~)\\s*(.+)$", p))[[1]]
                        if (length(m) != 4) return(NA_character_)
                        cv <- function(z) {
                            z <- trimws(z)
                            if (z == "1") "1" else if (z %in% names(xcode)) xcode[[z]] else if (z %in% fnames) names(fs)[match(z, fnames)] else NA_character_
                        }
                        l <- cv(m[2]); rr <- cv(m[4])
                        if (is.na(l) || is.na(rr)) NA_character_ else paste(l, m[3], rr)
                    })
                    conv <- unlist(conv)
                    partBad <- part[is.na(conv)]
                    part <- conv[!is.na(conv)]
                }
                fits <- lapply(steps, function(s) {
                    if (is.null(s$eq)) 
                        lavaan::cfa(model, data = d, group = ".grp", estimator = o$estimator)
                    else lavaan::cfa(model, data = d, group = ".grp", estimator = o$estimator, group.equal = s$eq)
                })
                labs <- sapply(steps, `[[`, "lab")
                if (length(part) > 0) {
                    eq <- if (o$strict) 
                        c("loadings", "intercepts", "residuals")
                    else c("loadings", "intercepts")
                    fits[[length(fits) + 1]] <- lavaan::cfa(model, data = d, group = ".grp", estimator = o$estimator, 
                        group.equal = eq, group.partial = part)
                    labs <- c(labs, paste0("부분 ", tail(labs, 1)))
                }
                prev <- c(seq_along(steps) - 1, length(steps) - 1)[seq_along(fits)]
                ti <- self$results$inv
                fmv <- lapply(fits, private$.fm)
                for (i in seq_along(fits)) {
                    v <- fmv[[i]]
                    row <- list(model = labs[i], chisq = v$chisq, df = v$df, cfi = v$cfi, rmsea = v$rmsea, 
                        srmr = v$srmr)
                    k <- prev[i]
                    if (k >= 1) {
                        a <- lavaan::lavTestLRT(fits[[k]], fits[[i]])
                        dc <- v$cfi - fmv[[k]]$cfi
                        dr <- v$rmsea - fmv[[k]]$rmsea
                        row <- c(row, list(dchisq = a[2, "Chisq diff"], ddf = a[2, "Df diff"], p = a[2, 
                          "Pr(>Chisq)"], dcfi = dc, drmsea = dr, judge = if (dc >= -o$dcfi && dr <= 
                          o$drmsea) "지지" else "기각"))
                    }
                    else row <- c(row, list(judge = ""))
                    ti$addRow(rowKey = i, values = row)
                }
                if (length(partBad) > 0) 
                    ti$setNote("pb", paste0("부분 동일성에서 찾지 못해 뺀 항목: ", paste(partBad, collapse = ", "), 
                        ". 문항 이름을 확인하세요(예: BO_04 ~ 1)."))
                ti$setNote("g", paste0("집단: ", paste(sort(unique(d$.grp)), collapse = ", "), ". 각 단계는 바로 앞 단계와 비교(부분 동일성 모형은 그 앞 단계의 직전 모형과 비교)."))
                ti$setNote("c", paste0("판정: ΔCFI ≥ -", o$dcfi, " 이고 ΔRMSEA ≤ ", o$drmsea, 
                    "이면 지지 (Chen, 2007; Cheung & Rensvold, 2002)."))
            }
        }
    )
)
