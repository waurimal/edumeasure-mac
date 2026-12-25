# MST 구조와 모듈: 단계마다 목표 능력에서 정보가 큰 문항을 겹치지 않게 번갈아 고른다
.mstBuild <- function(bank, design, len, mu = 0, sd = 1) {
    ns <- as.integer(strsplit(sub("^d", "", design), "")[[1]])
    tg <- list(`1` = c(M = 0), `2` = c(E = -0.7, H = 0.7), `3` = c(E = -1, M = 0, H = 1))
    mods <- do.call(rbind, lapply(seq_along(ns), function(s) {
        t <- tg[[as.character(ns[s])]]
        data.frame(stage = s, lev = names(t), target = mu + sd * unname(t))
    }))
    if (nrow(mods) * len > nrow(bank))
        stop(paste0("MST를 만들려면 문항이 ", nrow(mods) * len, "개(모듈 ", nrow(mods), "개 × ", len,
            "문항) 필요한데 문항 풀에는 ", nrow(bank), "개뿐입니다. 모듈의 문항 수를 줄이거나 단순한 구조를 고르세요."))
    info <- sapply(mods$target, function(t) .pinfo(t, bank))
    it <- lapply(seq_len(nrow(mods)), function(i) integer(0)); left <- rep(TRUE, nrow(bank))
    for (k in seq_len(len)) for (j in if (k %% 2) seq_len(nrow(mods)) else rev(seq_len(nrow(mods)))) {
        i <- which(left)[which.max(info[left, j])]
        it[[j]] <- c(it[[j]], i); left[i] <- FALSE
    }
    mods$name <- paste0(mods$stage, mods$lev)
    list(mods = mods, items = it, ns = ns)
}
.pinfo <- function(th, bank) {
    p <- .p3(th, bank[, "a"], bank[, "b"], bank[, "c"]); g <- bank[, "c"]
    bank[, "a"]^2 * ((p - g) / (1 - g))^2 * (1 - p) / p
}
# 다음 단계에서 갈 수 있는 모듈: 쉬움에서 어려움으로(또는 반대로) 한 번에 건너뛰지 않는다
.mstNext <- function(M, cur) {
    cand <- which(M$mods$stage == M$mods$stage[cur] + 1)
    if (M$mods$stage[cur] == 1) return(cand)
    ok <- abs(M$mods$target[cand] - M$mods$target[cur])
    lim <- if (length(cand) == 3 || sum(M$mods$stage == M$mods$stage[cur]) == 3) 1.01 * diff(range(M$mods$target)) / 2 else Inf
    cand[ok <= lim + 1e-9]
}
# 맞힌 개수의 분할점: 이웃한 두 모듈의 정보가 같아지는 θ를 찾아, 지금까지 푼 문항의 기대 정답 수로 바꾼다
.mstCuts <- function(M, bank, done, cand) {
    if (length(cand) < 2) return(numeric(0))
    g <- seq(-4, 4, .01)
    inf <- sapply(cand, function(j) sapply(g, function(t) sum(.pinfo(t, bank[M$items[[j]], , drop = FALSE]))))
    sapply(seq_len(length(cand) - 1), function(k) {
        w <- g >= M$mods$target[cand[k]] & g <= M$mods$target[cand[k + 1]]
        t <- g[w][which.min(abs(inf[w, k] - inf[w, k + 1]))]
        sum(.p3(t, bank[done, "a"], bank[done, "b"], bank[done, "c"]))
    })
}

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
            ms <- NULL
            if (o$mst) {
                M <- .mstBuild(bank, o$mstDesign, o$mstLen, o$simMean, o$simSD)
                est1 <- function(sel, x, method) {
                    b <- bank[sel, , drop = FALSE]
                    e <- if (method == "EAP") catR::eapEst(b, x, priorDist = "norm", priorPar = c(0, 1))
                        else catR::thetaEst(b, x, method = method, priorDist = "norm", priorPar = c(0, 1))
                    c(e, catR::semTheta(e, b, x, method = method, priorDist = "norm", priorPar = c(0, 1)))
                }
                cutC <- new.env()
                res <- lapply(seq_along(tt), function(i) {
                    set.seed(o$seed * 1000L + i)      # CAT와 같은 응답
                    y <- stats::rbinom(nrow(bank), 1, .p3(tt[i], bank[, "a"], bank[, "b"], bank[, "c"]))
                    cur <- 1L; path <- 1L; done <- M$items[[1]]
                    while (M$mods$stage[cur] < length(M$ns)) {
                        cand <- .mstNext(M, cur)
                        if (o$mstRoute == "nc") {
                            key <- paste(path, collapse = "-")
                            if (is.null(cutC[[key]])) cutC[[key]] <- .mstCuts(M, bank, done, cand)
                            cur <- cand[1 + sum(sum(y[done]) >= cutC[[key]])]
                        } else {
                            th <- est1(done, y[done], "EAP")[1]
                            cur <- cand[which.max(sapply(cand, function(j) sum(.pinfo(th, bank[M$items[[j]], , drop = FALSE]))))]
                        }
                        path <- c(path, cur); done <- c(done, M$items[[cur]])
                    }
                    list(path = path, e = est1(done, y[done], o$estimator))
                })
                ms <- list(est = sapply(res, function(r) r$e[1]), se = sapply(res, function(r) r$e[2]),
                    path = sapply(res, function(r) paste(M$mods$name[r$path], collapse = " → ")))
                nm <- paste0("MST (", paste(M$ns, collapse = "-"), ")"); LL <- length(M$ns) * o$mstLen
                sm$addRow(rowKey = "mst", values = list(method = nm, items = LL, itemsSd = 0, range = as.character(LL),
                    se = mean(ms$se), r = stats::cor(tt, ms$est), rmse = sqrt(mean((tt - ms$est)^2)), bias = mean(ms$est - tt)))
                g <- seq(-4, 4, .05)
                mt <- self$results$mstMod; pd <- NULL
                for (j in seq_len(nrow(M$mods))) {
                    b <- bank[M$items[[j]], , drop = FALSE]
                    inf <- sapply(g, function(t) sum(.pinfo(t, b)))
                    mt$addRow(rowKey = j, values = list(stage = M$mods$stage[j], mod = M$mods$name[j], k = nrow(b),
                        ma = mean(b[, "a"]), mb = mean(b[, "b"]), peak = g[which.max(inf)],
                        use = 100 * mean(sapply(res, function(r) j %in% r$path))))
                    pd <- rbind(pd, data.frame(th = g, info = inf, stage = paste("Stage", M$mods$stage[j]), lev = M$mods$lev[j]))
                }
                mt$setNote("m", paste0("모듈 이름 = 단계 번호 + E(쉬움)·M(중간)·H(어려움). 각 모듈의 목표 능력에서 정보가 큰 문항을 문항 풀에서 겹치지 않게 골랐다. 다음 모듈은 ",
                    if (o$mstRoute == "nc") "맞힌 개수를, 이웃한 모듈의 정보가 같아지는 능력에서 기대되는 정답 수와 비교해" else "지금까지의 응답으로 추정한 θ(EAP)에서 정보가 가장 큰 것으로",
                    " 정한다.", if (o$mstDesign %in% c("d123", "d133")) " 2단계에서 3단계로 갈 때 E와 H 사이를 한 번에 건너뛰지 않는다." else ""))
                pt <- self$results$mstPath
                ord <- names(sort(tapply(tt, ms$path, mean)))
                for (p in ord) { w <- ms$path == p
                    pt$addRow(rowKey = p, values = list(path = p, n = sum(w), truth = mean(tt[w]), est = mean(ms$est[w]), se = mean(ms$se[w]),
                        rmse = sqrt(mean((tt[w] - ms$est[w])^2)))) }
                self$results$mstPlot$setState(pd)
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
                L = o$fixedLen, ms = if (!is.null(ms)) ms$est else NULL, msName = if (!is.null(ms)) nm else NULL))
        },

        .plotMst = function (image, ggtheme, theme, ...) 
        {
            d <- image$state
            if (is.null(d)) 
                return(FALSE)
            d$lev <- factor(d$lev, levels = c("E", "M", "H"), labels = c("Easy", "Medium", "Hard"))
            p <- ggplot2::ggplot(d, ggplot2::aes(th, info, linetype = lev)) + ggplot2::geom_line(linewidth = 0.8) + 
                ggplot2::scale_linetype_manual(values = c(Easy = "dashed", Medium = "solid", Hard = "dotted"), drop = TRUE) + 
                ggplot2::facet_wrap(~stage) + ggplot2::labs(x = "Theta", y = "Module information", linetype = "Module") + ggtheme
            print(p)
            TRUE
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
            if (!is.null(s$ms)) 
                d <- rbind(d, data.frame(true = s$tt, est = s$ms, test = s$msName))
            d$test <- factor(d$test, levels = unique(d$test))
            p <- ggplot2::ggplot(d, ggplot2::aes(true, est)) + ggplot2::geom_point(size = 1, alpha = 0.6) + 
                ggplot2::geom_abline(intercept = 0, slope = 1, linetype = "dashed") + ggplot2::facet_wrap(~test) + 
                ggplot2::labs(x = "True theta", y = "Estimated theta") + ggtheme
            print(p)
            TRUE
        }
    )
)
