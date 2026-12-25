# 카파: 불일치 가중치 |점수 차|^p (p = 0이면 가중하지 않은 카파, 1 = 선형, 2 = 이차)
.wkappa <- function(a, b, p = 0) {
    L <- sort(unique(c(a, b)))
    O <- table(factor(a, levels = L), factor(b, levels = L))
    E <- outer(rowSums(O), colSums(O)) / sum(O)
    W <- abs(outer(L, L, "-"))
    W <- if (p == 0) 1 * (W > 0) else W^p
    if (sum(W * E) == 0) return(NA_real_)
    1 - sum(W * O) / sum(W * E)
}

agreementClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "agreementClass",
    inherit = agreementBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_agreement(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .init = function() .apaVis(self),
        .run0 = function() 
        {
            o <- self$options
            if (is.null(o$ref) || length(o$comps) == 0) 
                return()
            comps <- setdiff(o$comps, o$ref)
            ref <- .num(self$data[[o$ref]])
            pt <- self$results$pairs
            bt <- self$results$bias
            for (v in comps) {
                y <- .num(self$data[[v]])
                ok <- !is.na(ref) & !is.na(y)
                a <- ref[ok]
                b <- y[ok]
                if (length(a) < 3) 
                    next
                k1 <- try(.wkappa(a, b, 0), silent = TRUE)
                kw <- try(.wkappa(a, b, if (o$weight == "equal") 1 else 2), silent = TRUE)
                pt$addRow(rowKey = v, values = list(comp = v, n = length(a), exact = 100 * mean(a == 
                    b), adj = 100 * mean(abs(a - b) <= o$adj + 1e-09), kappa = if (inherits(k1, "try-error")) NA else k1, 
                    wkappa = if (inherits(kw, "try-error")) NA else kw, r = suppressWarnings(stats::cor(a, 
                        b))))
                tt <- stats::t.test(b, a, paired = TRUE)
                bt$addRow(rowKey = v, values = list(comp = v, mref = mean(a), mcomp = mean(b), diff = mean(b - 
                    a), t = unname(tt$statistic), df = unname(tt$parameter), p = tt$p.value, d = mean(b - 
                    a)/stats::sd(b - a)))
            }
            pt$setNote("k", paste0("기준 채점자: ", o$ref, ". 인접 일치 = 점수 차 ≤ ", 
                o$adj, ". 가중 κ: ", if (o$weight == "equal") 
                    "선형"
                else "이차", " 가중치. 해석(Landis & Koch, 1977): .21–.40 보통, .41–.60 중간 정도, .61–.80 실질적, .81 이상 거의 완전한 일치."))
            bt$setNote("d", "차이 > 0이면 비교 채점자가 더 후하게(관대화), < 0이면 더 엄격하게 채점. d = 차이 평균 / 차이 SD.")
            if (o$icc) {
                vars <- unique(c(o$ref, comps))
                M <- .numdf(self$data[, vars, drop = FALSE])
                M <- M[stats::complete.cases(M), , drop = FALSE]
                if (ncol(M) >= 2 && nrow(M) >= 3) {
                    r <- psych::ICC(M, lmer = FALSE)$results
                    desc <- c("1요인 무선, 단일", "2요인 무선, 단일(절대 일치)", "2요인 혼합, 단일(일관성)", 
                        "1요인 무선, 평균", "2요인 무선, 평균(절대 일치)", "2요인 혼합, 평균(일관성)")
                    lab <- c("ICC(1)", "ICC(2,1)", "ICC(3,1)", "ICC(1,k)", "ICC(2,k)", "ICC(3,k)")
                    it <- self$results$icctab
                    for (i in 1:6) it$addRow(rowKey = i, values = list(type = lab[i], desc = desc[i], 
                        icc = r$ICC[i], f = r$F[i], df1 = r$df1[i], df2 = r$df2[i], p = r$p[i], lo = r$`lower bound`[i], 
                        hi = r$`upper bound`[i]))
                    it$setNote("n", paste0("채점자 ", ncol(M), "명(", paste(vars, collapse = ", "), 
                        "), 피채점자 ", nrow(M), "명. 보통 ICC(2,1)을 보고한다(Shrout & Fleiss, 1979; Koo & Li, 2016: .75 이상 양호)."))
                }
            }
            if (o$crosstab) {
                for (v in comps) {
                    tb <- self$results$xtabs$get(key = v)
                    y <- .num(self$data[[v]])
                    ok <- !is.na(ref) & !is.na(y)
                    cats <- sort(unique(c(ref[ok], y[ok])))
                    X <- table(factor(ref[ok], levels = cats), factor(y[ok], levels = cats))
                    for (cc in cats) tb$addColumn(name = paste0("c", cc), title = as.character(cc), 
                        type = "integer")
                    for (i in seq_along(cats)) {
                        vals <- list(ref = as.character(cats[i]))
                        for (j in seq_along(cats)) vals[[paste0("c", cats[j])]] <- X[i, j]
                        tb$addRow(rowKey = i, values = vals)
                    }
                    tb$setNote("d", "행 = 기준 채점자, 열 = 비교 채점자. 대각선이 정확 일치.")
                }
            }
        }
    )
)
