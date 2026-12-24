normtableClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "normtableClass",
    inherit = normtableBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_normtable(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .init = function() .apaVis(self),
        .stan = function (pr) 
        as.integer(cut(pr, breaks = c(-Inf, 4, 11, 23, 40, 60, 77, 89, 96, Inf), labels = 1:9, right = FALSE)),

        .run0 = function() 
        {
            o <- self$options
            if (is.null(o$score)) 
                return()
            x0 <- .num(self$data[[o$score]])
            ok <- !is.na(x0)
            x <- x0[ok]
            n <- length(x)
            if (n < 3) 
                stop("점수가 3개 이상 필요합니다.")
            m <- mean(x)
            s <- stats::sd(x)
            sem <- s * sqrt(1 - o$rel)
            z <- stats::qnorm(1 - (1 - as.numeric(o$ci)/100)/2)
            self$results$desc$setRow(rowNo = 1, values = list(n = n, mean = m, sd = s, min = min(x), 
                max = max(x), rel = o$rel, sem = sem, half = z * sem))
            self$results$desc$setNote("s", paste0("SEM = SD × √(1 − 신뢰도). CI 반폭 = ", 
                round(z, 2), " × SEM (", o$ci, "%)."))
            prf <- function(v) {
                if (o$pr == "normal") 
                    100 * stats::pnorm((v - m)/s)
                else 100 * (sapply(v, function(u) sum(x < u)) + 0.5 * sapply(v, function(u) sum(x == 
                    u)))/n
            }
            integer_scores <- all(abs(x - round(x)) < 1e-09)
            raw <- if (integer_scores && o$fullRange) 
                seq(floor(min(x)), ceiling(max(x)))
            else sort(unique(if (integer_scores) 
                x
            else round(x, 1)))
            if (!integer_scores && !o$fullRange) 
                raw <- sort(unique(x))
            f <- sapply(raw, function(u) sum(abs(x - u) < 1e-09))
            cum <- 100 * sapply(raw, function(u) sum(x <= u + 1e-09))/n
            prv <- prf(raw)
            nt <- self$results$norm
            show <- seq(1, length(raw), by = o$step)
            for (i in show) {
                zz <- (raw[i] - m)/s
                nt$addRow(rowKey = i, values = list(raw = raw[i], f = f[i], cum = cum[i], pr = prv[i], 
                    z = zz, t = 50 + 10 * zz, stanine = private$.stan(prv[i]), lo = raw[i] - z * sem, 
                    hi = raw[i] + z * sem))
            }
            nt$setNote("p", paste0("백분위: ", if (o$pr == "normal") 
                "정규분포 가정 Φ(z) × 100."
            else "백분위 순위 = (그 점수 미만 인원 + 같은 점수 인원/2) / N × 100.", 
                " 스테나인: 백분위 4·11·23·40·60·77·89·96 경계. 신뢰구간 = 원점수 ± ", 
                round(z, 2), " × SEM."))
            if (o$step > 1) 
                nt$setNote("st", paste0(o$step, "점 간격으로 표시."))
            if (o$useCut) {
                ctab <- self$results$cutTab
                pass <- sum(x >= o$cut)
                fail <- n - pass
                unc <- sum(x >= o$cut - z * sem & x < o$cut + z * sem)
                ctab$addRow(rowKey = "p", values = list(group = "합격 (≥ 합격선)", n = pass, 
                    pct = 100 * pass/n))
                ctab$addRow(rowKey = "f", values = list(group = "불합격", n = fail, pct = 100 * 
                    fail/n))
                ctab$addRow(rowKey = "u", values = list(group = paste0("판정 불확실 [", formatC(o$cut - 
                    z * sem, format = "f", digits = 1), ", ", formatC(o$cut + z * sem, format = "f", 
                    digits = 1), ")"), n = unc, pct = 100 * unc/n))
                ctab$setNote("u", paste0("판정 불확실 = 합격선 ± ", round(z, 2), " × SEM 안의 점수. 이 학생들은 측정오차만으로 판정이 바뀔 수 있다."))
            }
            zv <- (x - m)/s
            pv <- prf(x)
            outs <- list(zOut = zv, tOut = 50 + 10 * zv, prOut = pv, stanOut = private$.stan(pv))
            for (k in names(outs)) {
                if (isTRUE(o[[k]]) && self$results[[k]]$isNotFilled()) {
                    self$results[[k]]$setRowNums(rownames(self$data)[ok])
                    self$results[[k]]$setValues(outs[[k]])
                }
            }
            self$results$plotImg$setState(list(x = x, cut = if (o$useCut) o$cut else NULL, half = z * 
                sem, m = m))
        },

        .plot = function (image, ggtheme, theme, ...) 
        {
            s <- image$state
            if (is.null(s)) 
                return(FALSE)
            d <- data.frame(x = s$x)
            p <- ggplot2::ggplot(d, ggplot2::aes(x))
            if (!is.null(s$cut)) 
                p <- p + ggplot2::annotate("rect", xmin = s$cut - s$half, xmax = s$cut + s$half, ymin = -Inf, 
                    ymax = Inf, fill = "grey85")
            p <- p + ggplot2::geom_histogram(bins = min(30, length(unique(s$x))), fill = "grey55", 
                colour = "white") + ggplot2::geom_vline(xintercept = s$m, linetype = "dotted") + ggplot2::labs(x = "Raw score", 
                y = "Count") + ggtheme
            if (!is.null(s$cut)) 
                p <- p + ggplot2::geom_vline(xintercept = s$cut, linetype = "dashed", linewidth = 1)
            print(p)
            TRUE
        }
    )
)
