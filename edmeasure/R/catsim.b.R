catsimClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "catsimClass",
    inherit = catsimBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_catsim(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .init = function() .apaVis(self),
        .run0 = function() 
        {
            o <- self$options
            if (length(o$items) < 5) 
                return()
            X <- .numdf(self$data[, o$items, drop = FALSE])
            X <- X[rowSums(!is.na(X)) > 0, , drop = FALSE]
            if (any(!(unlist(X) %in% c(0, 1, NA)))) 
                stop("CAT 문항 풀은 0/1 응답 자료로 만듭니다.")
            m <- suppressMessages(suppressWarnings(mirt::mirt(X, 1, itemtype = o$calib, verbose = FALSE)))
            pr <- as.data.frame(mirt::coef(m, simplify = TRUE, IRTpars = TRUE)$items)
            bank <- cbind(a = pr$a, b = pr$b, c = pr$g, d = 1)
            rownames(bank) <- o$items
            bt <- self$results$bank
            for (cc in c("a", "b", if (o$calib == "3PL") "c")) {
                v <- bank[, cc]
                bt$addRow(rowKey = cc, values = list(par = cc, mean = mean(v), sd = stats::sd(v), min = min(v), 
                    max = max(v)))
            }
            bt$setNote("n", paste0("문항 ", nrow(bank), "개, 응답자 ", nrow(X), "명으로 ", 
                o$calib, " 모수 추정(mirt). 이 모수를 참값으로 보고 시뮬레이션한다."))
            start <- list(theta = o$startTheta, nrItems = 1, randomesque = o$randomesque)
            test <- list(method = o$estimator, itemSelect = o$select, priorDist = "norm", priorPar = c(0, 
                1))
            stop_ <- list(rule = c("precision", "length"), thr = c(o$seThr, o$maxItems))
            final <- list(method = o$estimator, priorDist = "norm", priorPar = c(0, 1))
            run1 <- function(th, s) {
                set.seed(s)
                resp <- stats::rbinom(nrow(bank), 1, .p3(th, bank[, "a"], bank[, "b"], bank[, "c"]))
                st <- start
                st$random.seed <- s
                catR::randomCAT(trueTheta = th, itemBank = bank, responses = resp, start = st, test = test, 
                    stop = stop_, final = final)
            }
            one <- run1(o$trueTheta, o$seed1)
            ni <- length(one$testItems)
            self$results$one$setRow(rowNo = 1, values = list(truth = o$trueTheta, est = one$thFinal, 
                se = one$seFinal, n = ni))
            st <- self$results$steps
            for (i in seq_len(ni)) st$addRow(rowKey = i, values = list(step = i, item = rownames(bank)[one$testItems[i]], 
                b = bank[one$testItems[i], "b"], resp = one$pattern[i], theta = one$thetaProv[i], se = one$seProv[i]))
            st$setNote("s", paste0("종료 규칙: SE ≤ ", o$seThr, " 또는 ", o$maxItems, "문항. 선택 ", 
                o$select, ", 추정 ", o$estimator, "."))
            self$results$conv$setState(list(th = one$thetaProv, se = one$seProv, true = o$trueTheta))
            set.seed(o$seed)
            tt <- stats::rnorm(o$nSim, o$simMean, o$simSD)
            sims <- lapply(seq_along(tt), function(i) run1(tt[i], o$seed * 1000L + i))
            est <- sapply(sims, function(x) x$thFinal)
            nit <- sapply(sims, function(x) length(x$testItems))
            ses <- sapply(sims, function(x) x$seFinal)
            sm <- self$results$sim
            sm$addRow(rowKey = "cat", values = list(method = "CAT", items = mean(nit), itemsSd = stats::sd(nit), 
                range = paste0(min(nit), "–", max(nit)), se = mean(ses), r = stats::cor(tt, est), 
                rmse = sqrt(mean((tt - est)^2)), bias = mean(est - tt)))
            fx <- NULL
            if (o$fixedLen > 0) {
                L <- min(o$fixedLen, nrow(bank))
                set.seed(o$seedFixed)
                fx <- t(sapply(tt, function(th) {
                    sel <- sample(nrow(bank), L)
                    p <- .p3(th, bank[sel, "a"], bank[sel, "b"], bank[sel, "c"])
                    x <- stats::rbinom(L, 1, p)
                    e <- if (o$estimator == "EAP") 
                        catR::eapEst(bank[sel, , drop = FALSE], x, priorDist = "norm", priorPar = c(0, 
                          1))
                    else catR::thetaEst(bank[sel, , drop = FALSE], x, method = o$estimator, priorDist = "norm", 
                        priorPar = c(0, 1))
                    s <- catR::semTheta(e, bank[sel, , drop = FALSE], x, method = o$estimator, priorDist = "norm", 
                        priorPar = c(0, 1))
                    c(e, s)
                }))
                sm$addRow(rowKey = "fixed", values = list(method = paste0("고정형 (무선 ", L, 
                    "문항)"), items = L, itemsSd = 0, range = as.character(L), se = mean(fx[, 2]), 
                    r = stats::cor(tt, fx[, 1]), rmse = sqrt(mean((tt - fx[, 1])^2)), bias = mean(fx[, 
                        1] - tt)))
            }
            sm$setNote("n", paste0("가상 피험자 ", o$nSim, "명, 참 능력 ~ N(", o$simMean, 
                ", ", o$simSD, "²)."))
            used <- table(factor(unlist(lapply(sims, `[[`, "testItems")), levels = seq_len(nrow(bank))))
            rate <- as.numeric(used)/o$nSim
            top <- order(-rate)[1:min(5, length(rate))]
            self$results$expo$setRow(rowNo = 1, values = list(maxr = max(rate), unused = sum(rate == 
                0), over = sum(rate > 0.2), top = paste0(rownames(bank)[top], " (", formatC(rate[top], 
                format = "f", digits = 2), ")", collapse = ", ")))
            self$results$hist$setState(list(n = nit))
            self$results$scatter$setState(list(tt = tt, est = est, fx = if (!is.null(fx)) fx[, 1] else NULL, 
                L = o$fixedLen))
        },

        .plotConv = function (image, ggtheme, theme, ...) 
        {
            s <- image$state
            if (is.null(s)) 
                return(FALSE)
            d <- data.frame(k = seq_along(s$th), th = s$th, lo = s$th - 1.96 * s$se, hi = s$th + 1.96 * 
                s$se)
            p <- ggplot2::ggplot(d, ggplot2::aes(k, th)) + ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, 
                ymax = hi), fill = "grey85") + ggplot2::geom_line() + ggplot2::geom_point(size = 2) + 
                ggplot2::geom_hline(yintercept = s$true, linetype = "dashed") + ggplot2::labs(x = "Items administered", 
                y = "Provisional theta (95% band)") + ggtheme
            print(p)
            TRUE
        },

        .plotHist = function (image, ggtheme, theme, ...) 
        {
            s <- image$state
            if (is.null(s)) 
                return(FALSE)
            p <- ggplot2::ggplot(data.frame(n = s$n), ggplot2::aes(n)) + ggplot2::geom_histogram(binwidth = 1, 
                fill = "grey60", colour = "white") + ggplot2::labs(x = "Number of items administered", 
                y = "Count") + ggtheme
            print(p)
            TRUE
        },

        .plotScatter = function (image, ggtheme, theme, ...) 
        {
            s <- image$state
            if (is.null(s)) 
                return(FALSE)
            d <- data.frame(true = s$tt, est = s$est, test = "CAT")
            if (!is.null(s$fx)) 
                d <- rbind(d, data.frame(true = s$tt, est = s$fx, test = paste0("Fixed (", s$L, " items)")))
            p <- ggplot2::ggplot(d, ggplot2::aes(true, est)) + ggplot2::geom_point(size = 1, alpha = 0.6) + 
                ggplot2::geom_abline(intercept = 0, slope = 1, linetype = "dashed") + ggplot2::facet_wrap(~test) + 
                ggplot2::labs(x = "True theta", y = "Estimated theta") + ggtheme
            print(p)
            TRUE
        }
    )
)
