irtcompareClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "irtcompareClass",
    inherit = irtcompareBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_irtcompare(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        # 선택한 모형 목록 (키: first/second/third)
        .spec = function() {
            o <- self$options
            spec <- if (o$type == "poly")
                list(first  = list(nm = "PCM",  it = "Rasch",  on = o$mpcm),
                     second = list(nm = "GPCM", it = "gpcm",   on = o$mgpcm),
                     third  = list(nm = "GRM",  it = "graded", on = o$mgrm))
            else
                list(first  = list(nm = "1PL (Rasch)", it = "Rasch", on = o$m1pl),
                     second = list(nm = "2PL", it = "2PL", on = o$m2pl),
                     third  = list(nm = "3PL", it = "3PL", on = o$m3pl))
            spec[vapply(spec, function(s) isTRUE(s$on), logical(1))]
        },

        # "1-5; 6, 8, item_10; item_11:item_15" → 문항 이름 묶음 목록
        .parseGroups = function(txt, items) {
            bad <- character()
            parts <- trimws(strsplit(if (is.null(txt)) "" else txt, ";", fixed = TRUE)[[1]])
            parts <- parts[nzchar(parts)]
            out <- lapply(parts, function(p) {
                toks <- trimws(strsplit(p, ",", fixed = TRUE)[[1]])
                toks <- toks[nzchar(toks)]
                g <- character()
                for (tk in toks) {
                    if (tk %in% items) {
                        g <- c(g, tk)
                    } else if (grepl("^[0-9]+$", tk)) {
                        i <- as.integer(tk)
                        if (i >= 1 && i <= length(items)) g <- c(g, items[i]) else bad <<- c(bad, tk)
                    } else if (grepl("^[0-9]+\\s*[-~:]\\s*[0-9]+$", tk)) {
                        ab <- as.integer(strsplit(tk, "\\s*[-~:]\\s*")[[1]])
                        idx <- seq(ab[1], ab[2])
                        if (any(idx < 1 | idx > length(items))) bad <<- c(bad, tk)
                        g <- c(g, items[idx[idx >= 1 & idx <= length(items)]])
                    } else if (grepl("[~:]", tk)) {
                        ab <- trimws(strsplit(tk, "\\s*[~:]\\s*")[[1]])
                        ia <- match(ab[1], items); ib <- match(ab[length(ab)], items)
                        if (length(ab) == 2 && !is.na(ia) && !is.na(ib)) g <- c(g, items[seq(ia, ib)])
                        else bad <<- c(bad, tk)
                    } else {
                        bad <<- c(bad, tk)
                    }
                }
                unique(g)
            })
            list(groups = Filter(function(g) length(g) > 0, out), bad = unique(bad))
        },

        .groups = function() {
            o <- self$options
            items <- o$items
            n <- length(items)
            res <- list(groups = list(), bad = character())
            if (n == 0) return(res)
            if (o$groupMode == "all") {
                res$groups <- list(items)
            } else if (o$groupMode == "chunk") {
                s <- max(1L, as.integer(o$groupSize))
                res$groups <- unname(split(items, ceiling(seq_len(n) / s)))
            } else if (o$groupMode == "custom") {
                res <- private$.parseGroups(o$groupSpec, items)
            }
            res
        },

        .groupLabel = function(g, items) {
            pos <- match(g, items)
            if (length(g) > 2 && all(diff(pos) == 1)) paste0(g[1], " ~ ", g[length(g)])
            else paste(g, collapse = ", ")
        },

        .init = function() {
            .apaVis(self)
            o <- self$options
            spec <- private$.spec()
            poly <- o$type == "poly"
            for (k in names(spec)) {
                self$results$pars$addItem(key = k)
                self$results$pars$get(key = k)$setTitle(paste0("문항 모수 — ", spec[[k]]$nm))
                self$results$ifit$addItem(key = k)
                self$results$ifit$get(key = k)$setTitle(paste0("문항 적합도 (S-X²) — ", spec[[k]]$nm))
            }
            self$results$m2tab$setTitle(if (poly) "모형 적합도 (C2)" else "모형 적합도 (M2)")
            self$results$itemTrace$setTitle(if (poly) "범주반응곡선" else "문항특성곡선")
            self$results$groupTrace$setTitle(if (poly) "묶음 기대 점수 곡선" else "묶음 문항특성곡선")
            gr <- private$.groups()$groups
            for (i in seq_along(gr)) {
                key <- paste0("g", i)
                lab <- private$.groupLabel(gr[[i]], o$items)
                self$results$groupTrace$addItem(key = key)
                self$results$groupTrace$get(key = key)$setTitle(lab)
                self$results$groupInfo$addItem(key = key)
                self$results$groupInfo$get(key = key)$setTitle(lab)
            }
        },

        .run0 = function() {
            o <- self$options
            if (length(o$items) < 3)
                return()
            X <- .numdf(self$data[, o$items, drop = FALSE])
            keep <- rowSums(!is.na(X)) > 0
            X <- X[keep, , drop = FALSE]
            rn <- rownames(self$data)[keep]
            poly <- o$type == "poly"
            if (!poly && any(!(unlist(X) %in% c(0, 1, NA))))
                stop("이분 모형은 0/1 자료가 필요합니다. 다분 문항이면 '문항 유형'을 다분으로 바꾸세요.")
            spec <- private$.spec()
            if (length(spec) == 0)
                stop("추정할 모형을 하나 이상 고르세요.")

            const <- vapply(as.data.frame(X), function(x) length(unique(x[!is.na(x)])) < 2, logical(1))
            if (any(const)) 
                stop(paste0("응답이 한 가지뿐인 문항(모두 정답·모두 오답 등)은 모수를 추정할 수 없습니다. 빼고 다시 실행하세요: ", 
                    paste(o$items[const], collapse = ", ")))

            # 1. 모형 추정
            mods <- list()
            for (k in names(spec)) {
                m <- try(suppressMessages(suppressWarnings(mirt::mirt(X, 1, itemtype = spec[[k]]$it,
                    SE = isTRUE(o$parSE), verbose = FALSE))), silent = TRUE)
                if (!inherits(m, "try-error"))
                    mods[[k]] <- m
            }
            if (length(mods) == 0)
                stop("모형을 추정하지 못했습니다.")

            # 2. 모형 비교
            tab <- self$results$comp
            ic <- sapply(mods, function(m) c(aic = mirt::extract.mirt(m, "AIC"), bic = mirt::extract.mirt(m, "BIC")))
            for (k in names(mods)) {
                m <- mods[[k]]
                row <- list(model = spec[[k]]$nm, npar = mirt::extract.mirt(m, "nest"),
                    ll = mirt::extract.mirt(m, "logLik"), aic = ic["aic", k], bic = ic["bic", k])
                prevk <- switch(k, second = "first", third = if (poly) NA else "second", NA)
                if (!is.na(prevk) && !is.null(mods[[prevk]])) {
                    a <- mods[[prevk]]
                    chi <- 2 * (mirt::extract.mirt(m, "logLik") - mirt::extract.mirt(a, "logLik"))
                    df <- mirt::extract.mirt(m, "nest") - mirt::extract.mirt(a, "nest")
                    row <- c(row, list(chisq = chi, df = df, p = stats::pchisq(chi, df, lower.tail = FALSE)))
                }
                tab$addRow(rowKey = k, values = row)
            }
            best_a <- names(mods)[which.min(ic["aic", ])]
            best_b <- names(mods)[which.min(ic["bic", ])]
            rk <- switch(o$report, bic = best_b, aic = best_a, o$report)
            if (is.null(mods[[rk]]))
                rk <- best_b
            mod <- mods[[rk]]
            nm <- spec[[rk]]$nm
            tab$setNote("b", paste0("AIC 최소: ", spec[[best_a]]$nm, ", BIC 최소: ", spec[[best_b]]$nm,
                if (poly) ". GRM은 PCM·GPCM과 위계 관계가 아니므로 우도비 검정을 하지 않는다." else "."))
            tab$setNote("n", paste0("N = ", nrow(X), ", 문항 ", ncol(X), "개. mirt EM 추정. 기준 모형: ", nm,
                "(능력 추정·검사정보·묶음 그래프)."))
            failed <- setdiff(names(spec), names(mods))
            if (length(failed) > 0)
                tab$setNote("f", paste0("추정하지 못한 모형: ",
                    paste(vapply(spec[failed], `[[`, "", "nm"), collapse = ", "), "."))
            gbad <- private$.groups()$bad
            if (length(gbad) > 0)
                tab$setNote("g", paste0("묶음 지정에서 찾지 못한 항목: ", paste(gbad, collapse = ", "),
                    " (문항 순번, 1-5 같은 범위, 문항 이름, item_01:item_05 같은 이름 범위를 쓸 수 있다)."))

            # 3. 문항 모수 (모든 모형)
            for (k in names(spec)) {
                pt <- self$results$pars$get(key = k)
                if (is.null(mods[[k]])) {
                    pt$setNote("e", "이 모형은 추정하지 못했습니다.")
                    next
                }
                cf <- as.data.frame(mirt::coef(mods[[k]], IRTpars = TRUE, simplify = TRUE)$items)
                cols <- if (poly) c("a", grep("^b[0-9]+$", names(cf), value = TRUE))
                        else c("a", "b", if (spec[[k]]$it == "3PL") "g")
                # 표준오차: 델타 방법으로 IRT 모수화에 맞춘 값(Rasch의 a는 고정이라 SE 없음)
                ses <- NULL
                if (isTRUE(o$parSE)) {
                    ses <- try(suppressWarnings(mirt::coef(mods[[k]], IRTpars = TRUE, printSE = TRUE)), silent = TRUE)
                    if (inherits(ses, "try-error")) ses <- NULL
                }
                fixa <- spec[[k]]$it == "Rasch"
                sec <- if (is.null(ses)) character() else if (fixa) setdiff(cols, "a") else cols
                for (cc in cols) {
                    ttl <- if (cc == "g") "c" else cc
                    pt$addColumn(name = cc, title = ttl, type = "number")
                    if (cc %in% sec)
                        pt$addColumn(name = paste0("se_", cc), title = paste0("SE(", ttl, ")"), type = "number")
                }
                for (i in seq_len(nrow(cf))) {
                    vals <- list(item = rownames(cf)[i])
                    for (cc in cols) vals[[cc]] <- cf[i, cc]
                    for (cc in sec) {
                        m1 <- ses[[rownames(cf)[i]]]
                        v1 <- if (is.matrix(m1) && "SE" %in% rownames(m1) && cc %in% colnames(m1)) m1["SE", cc] else NA
                        vals[[paste0("se_", cc)]] <- as.numeric(v1)
                    }
                    pt$addRow(rowKey = i, values = vals)
                }
                pt$setNote("p", paste0("IRT 모수화(a = 변별도, b = 난이도/범주 경계",
                    if (spec[[k]]$it == "3PL") ", c = 추측도" else "", ").",
                    if (spec[[k]]$it == "Rasch") " a = 1로 고정하고 능력 분포의 분산을 추정한다."
                    else " 척도: θ ~ N(0, 1).",
                    if (k == rk) " 기준 모형." else ""))
            }

            # 4-1. Infit·Outfit (Rasch 계열: 1PL / PCM)
            if (isTRUE(o$infit)) {
                rt <- self$results$rfit
                rt$setTitle(paste0("문항 적합도 (Infit·Outfit) — ", if (poly) "PCM" else "1PL (Rasch)"))
                if (is.null(mods[["first"]])) {
                    rt$setNote("e", paste0("Infit·Outfit은 ", if (poly) "PCM" else "1PL", " 모형을 함께 골라야 나온다."))
                } else {
                    f <- try(suppressWarnings(as.data.frame(mirt::itemfit(mods[["first"]], fit_stats = "infit"))), silent = TRUE)
                    if (inherits(f, "try-error")) {
                        rt$setNote("e", "Infit·Outfit을 계산할 수 없습니다(결측이 있는 자료 등).")
                    } else {
                        for (i in seq_len(nrow(f))) {
                            w <- c(f$infit[i], f$outfit[i])
                            rt$addRow(rowKey = i, values = list(item = as.character(f$item[i]), infit = f$infit[i], zin = f$z.infit[i],
                                outfit = f$outfit[i], zout = f$z.outfit[i],
                                judge = if (anyNA(w)) "" else if (any(w > 2)) "부적합" else if (any(w > 1.5)) "검토" else if (any(w < .5)) "과적합" else "적합"))
                        }
                        rt$setNote("n", "MNSQ의 기댓값은 1. 0.5~1.5 적합, 1.5 초과 검토, 2.0 초과 부적합(응답이 무작위적), 0.5 미만 과적합. mirt의 EAP 능력 추정값으로 계산한다.")
                    }
                }
            }

            # 4. 문항 적합도 (모든 모형)
            if (o$itemfit) {
                for (k in names(spec)) {
                    ft <- self$results$ifit$get(key = k)
                    f <- if (is.null(mods[[k]])) NULL
                         else try(mirt::itemfit(mods[[k]], fit_stats = "S_X2"), silent = TRUE)
                    if (is.null(f) || inherits(f, "try-error")) {
                        ft$setNote("e", "문항 적합도를 계산할 수 없습니다.")
                        next
                    }
                    for (i in seq_len(nrow(f)))
                        ft$addRow(rowKey = i, values = list(item = as.character(f$item[i]),
                            sx2 = f$S_X2[i], df = f$df.S_X2[i], rmsea = f$RMSEA.S_X2[i], p = f$p.S_X2[i]))
                }
            }

            # 5. 모형 적합도 M2/C2 (모든 모형)
            if (o$m2) {
                t2 <- self$results$m2tab
                stat <- if (poly) "C2" else "M2"
                bad <- character()
                for (k in names(spec)) {
                    mm <- if (is.null(mods[[k]])) NULL
                          else try(suppressWarnings(mirt::M2(mods[[k]], type = stat)), silent = TRUE)
                    if (is.null(mm) || inherits(mm, "try-error")) {
                        t2$addRow(rowKey = k, values = list(model = spec[[k]]$nm))
                        bad <- c(bad, spec[[k]]$nm)
                    } else {
                        t2$addRow(rowKey = k, values = list(model = spec[[k]]$nm, stat = mm[1, 1], df = mm$df,
                            p = mm$p, rmsea = mm$RMSEA, srmsr = mm$SRMSR, cfi = mm$CFI, tli = mm$TLI))
                    }
                }
                if (length(bad) > 0)
                    t2$setNote("e", paste0(stat, "를 계산할 수 없는 모형(자유도 부족 등): ",
                        paste(bad, collapse = ", "), "."))
            }

            # 6. 능력 추정 (기준 모형)
            fs <- mirt::fscores(mod, method = "EAP", full.scores = TRUE, full.scores.SE = TRUE)
            th <- fs[, 1]
            se <- fs[, 2]
            rel <- try(mirt::empirical_rxx(fs), silent = TRUE)
            self$results$theta$setRow(rowNo = 1, values = list(n = length(th), mean = mean(th),
                sd = stats::sd(th), min = min(th), max = max(th), mse = mean(se),
                rsum = stats::cor(th, rowSums(X, na.rm = TRUE)),
                rel = if (inherits(rel, "try-error")) NA else as.numeric(rel)))
            self$results$theta$setTitle(paste0("능력 추정값(EAP) 요약 — ", nm))
            if (isTRUE(o$thetaOut) && self$results$thetaOut$isNotFilled()) {
                self$results$thetaOut$setRowNums(rn)
                self$results$thetaOut$setValues(th)
            }
            if (isTRUE(o$seOut) && self$results$seOut$isNotFilled()) {
                self$results$seOut$setRowNums(rn)
                self$results$seOut$setValues(se)
            }

            # 7. 문항별 그래프 (모형 겹쳐 그리기)
            Theta <- matrix(seq(-4, 4, by = 0.05))
            pm <- if (isTRUE(o$overlay)) names(mods) else rk
            mlev <- vapply(spec[pm], `[[`, "", "nm")
            if (o$plotTrace || o$plotInfo) {
                for (j in seq_along(o$items)) {
                    v <- o$items[j]
                    cats <- sort(unique(stats::na.omit(X[[j]])))
                    tr <- list()
                    inf <- list()
                    for (k in pm) {
                        ei <- mirt::extract.item(mods[[k]], j)
                        P <- mirt::probtrace(ei, Theta)
                        if (!poly) {
                            tr[[k]] <- data.frame(theta = Theta[, 1], p = P[, 2], model = spec[[k]]$nm, cat = "1")
                        } else {
                            lab <- if (length(cats) == ncol(P)) as.character(cats) else as.character(seq_len(ncol(P)))
                            tr[[k]] <- do.call(rbind, lapply(seq_len(ncol(P)), function(cc)
                                data.frame(theta = Theta[, 1], p = P[, cc], model = spec[[k]]$nm, cat = lab[cc])))
                        }
                        inf[[k]] <- data.frame(theta = Theta[, 1], info = mirt::iteminfo(ei, Theta), model = spec[[k]]$nm)
                    }
                    if (o$plotTrace)
                        self$results$itemTrace$get(key = v)$setState(list(d = do.call(rbind, tr), poly = poly, mlev = mlev))
                    if (o$plotInfo)
                        self$results$itemInfo$get(key = v)$setState(list(d = do.call(rbind, inf), mlev = mlev))
                }
            }

            # 8. 묶음 그래프 (기준 모형)
            gr <- private$.groups()$groups
            for (i in seq_along(gr)) {
                key <- paste0("g", i)
                tr <- list()
                inf <- list()
                for (v in gr[[i]]) {
                    j <- match(v, o$items)
                    ei <- mirt::extract.item(mod, j)
                    y <- if (poly) mirt::expected.item(ei, Theta, min = min(X[[j]], na.rm = TRUE))
                         else mirt::probtrace(ei, Theta)[, 2]
                    tr[[v]] <- data.frame(theta = Theta[, 1], p = y, item = v)
                    inf[[v]] <- data.frame(theta = Theta[, 1], info = mirt::iteminfo(ei, Theta), item = v)
                }
                if (o$groupTrace)
                    self$results$groupTrace$get(key = key)$setState(list(d = do.call(rbind, tr), poly = poly, nm = nm))
                if (o$groupInfo)
                    self$results$groupInfo$get(key = key)$setState(list(d = do.call(rbind, inf), nm = nm))
            }

            # 9. 검사정보함수 (기준 모형)
            tif <- mirt::testinfo(mod, Theta)
            self$results$tif$setState(list(d = data.frame(theta = Theta[, 1], info = tif), nm = nm))
            self$results$tif$setTitle(paste0("검사정보함수와 조건부 측정의 표준오차(CSEM) — ", nm))
        },

        # 선 구분: 6개 이하면 회색조 + 선 모양, 많으면 색
        .lineScales = function(n) {
            if (n <= 6)
                list(ggplot2::scale_colour_grey(start = 0, end = 0.6),
                     ggplot2::scale_linetype_manual(values = c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash")[seq_len(n)]))
            else
                list(ggplot2::scale_colour_hue(), ggplot2::scale_linetype_manual(values = rep("solid", n)))
        },

        .plotItemTrace = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s))
                return(FALSE)
            d <- s$d
            d$model <- factor(d$model, levels = s$mlev)
            if (s$poly) {
                d$cat <- factor(d$cat, levels = unique(d$cat))
                p <- ggplot2::ggplot(d, ggplot2::aes(theta, p, colour = cat,
                        linetype = model, group = interaction(cat, model))) +
                    ggplot2::geom_line(linewidth = 0.8) +
                    ggplot2::scale_linetype_manual(values = c("solid", "dashed", "dotted")[seq_along(s$mlev)]) +
                    (if (nlevels(d$cat) <= 6) ggplot2::scale_colour_grey(start = 0, end = 0.7) else ggplot2::scale_colour_hue()) +
                    ggplot2::labs(colour = "Category", linetype = "Model")
            } else {
                p <- ggplot2::ggplot(d, ggplot2::aes(theta, p, colour = model, linetype = model)) +
                    ggplot2::geom_line(linewidth = 0.9) +
                    private$.lineScales(length(s$mlev)) +
                    ggplot2::labs(colour = "Model", linetype = "Model")
            }
            p <- p + ggplot2::coord_cartesian(ylim = c(0, 1)) +
                ggplot2::labs(x = expression(theta), y = expression(P(theta))) + ggtheme
            print(p)
            TRUE
        },

        .plotItemInfo = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s))
                return(FALSE)
            d <- s$d
            d$model <- factor(d$model, levels = s$mlev)
            p <- ggplot2::ggplot(d, ggplot2::aes(theta, info, colour = model, linetype = model)) +
                ggplot2::geom_line(linewidth = 0.9) +
                private$.lineScales(length(s$mlev)) +
                ggplot2::labs(x = expression(theta), y = "Information", colour = "Model", linetype = "Model") +
                ggtheme
            print(p)
            TRUE
        },

        .plotGroupTrace = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s))
                return(FALSE)
            d <- s$d
            d$item <- factor(d$item, levels = unique(d$item))
            p <- ggplot2::ggplot(d, ggplot2::aes(theta, p, colour = item, linetype = item)) +
                ggplot2::geom_line(linewidth = 0.9) +
                private$.lineScales(nlevels(d$item)) +
                ggplot2::labs(x = expression(theta), y = if (s$poly) "Expected item score" else expression(P(theta)),
                    colour = "Item", linetype = "Item", subtitle = s$nm)
            if (!s$poly)
                p <- p + ggplot2::coord_cartesian(ylim = c(0, 1))
            print(p + ggtheme)
            TRUE
        },

        .plotGroupInfo = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s))
                return(FALSE)
            d <- s$d
            d$item <- factor(d$item, levels = unique(d$item))
            p <- ggplot2::ggplot(d, ggplot2::aes(theta, info, colour = item, linetype = item)) +
                ggplot2::geom_line(linewidth = 0.9) +
                private$.lineScales(nlevels(d$item)) +
                ggplot2::labs(x = expression(theta), y = "Information", colour = "Item", linetype = "Item",
                    subtitle = s$nm) + ggtheme
            print(p)
            TRUE
        },

        .plotTif = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s))
                return(FALSE)
            d <- s$d
            d$csem <- 1/sqrt(d$info)
            k <- max(d$info)/max(d$csem[abs(d$theta) <= 3])
            p <- ggplot2::ggplot(d, ggplot2::aes(theta)) +
                ggplot2::geom_line(ggplot2::aes(y = info, linetype = "TIF"), linewidth = 1) +
                ggplot2::geom_line(ggplot2::aes(y = csem * k, linetype = "CSEM"), linewidth = 0.8) +
                ggplot2::scale_y_continuous(name = "Test information",
                    sec.axis = ggplot2::sec_axis(~./k, name = "CSEM = 1/sqrt(I)")) +
                ggplot2::scale_linetype_manual(values = c(TIF = "solid", CSEM = "dashed"), name = NULL) +
                ggplot2::coord_cartesian(xlim = c(-3, 3), ylim = c(0, max(d$info) * 1.05)) +
                ggplot2::labs(x = expression(theta)) + ggtheme
            print(p)
            TRUE
        }
    )
)
