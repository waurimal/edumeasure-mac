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
                list(fourth = list(nm = "RSM",  it = "rsm",     on = o$mrsm),
                     first  = list(nm = "PCM",  it = "Rasch",   on = o$mpcm),
                     second = list(nm = "GPCM", it = "gpcm",    on = o$mgpcm),
                     fifth  = list(nm = "NRM",  it = "nominal", on = o$mnrm),
                     third  = list(nm = "GRM",  it = "graded",  on = o$mgrm))
            else if (o$type == "choice")
                list(first  = list(nm = "NRM", it = "nominal", on = o$mcnrm),
                     second = list(nm = "2PL-NLM", it = "2PLNRM", on = o$mc2),
                     third  = list(nm = "3PL-NLM", it = "3PLNRM", on = o$mc3))
            else
                list(first  = if (o$par1 == "onepl") list(nm = "1PL", it = "2PL", on = o$m1pl, eq = TRUE)
                              else list(nm = "1PL (Rasch)", it = "Rasch", on = o$m1pl),
                     second = list(nm = "2PL", it = "2PL", on = o$m2pl),
                     third  = list(nm = "3PL", it = "3PL", on = o$m3pl),
                     fourth = list(nm = "4PL", it = "4PL", on = o$m4pl))
            spec[vapply(spec, function(s) isTRUE(s$on), logical(1))]
        },

        # 우도비 검정에서 비교할 앞 모형(위계 관계인 것만)
        .prev = function(k, mods) {
            chain <- switch(self$options$type, poly = c("fourth", "first", "second", "fifth"),
                choice = c("second", "third"), c("first", "second", "third", "fourth"))
            i <- match(k, chain)
            if (is.na(i) || i == 1) return(NA)
            p <- chain[i - 1]
            if (is.null(mods[[p]])) NA else p
        },

        # 정답 "1,1,3" / "113" → 문항 수만큼
        .parseKey = function(txt, k) {
            v <- strsplit(trimws(if (is.null(txt)) "" else txt), "[,;[:space:]]+")[[1]]
            v <- v[nzchar(v)]
            if (length(v) == 1 && k > 1 && nchar(v) == k) v <- strsplit(v, "")[[1]]
            v
        },

        # 선택지 원자료 → 문항별 1..m 부호. 정답이 있으면 정답을 마지막 범주에 둔다(θ의 방향을 정답 쪽으로 맞춤)
        .choiceData = function(d, items, key) {
            labs <- list()
            X <- lapply(seq_along(items), function(j) {
                x <- trimws(as.character(d[[items[j]]]))
                x[!is.na(x) & !nzchar(x)] <- NA
                u <- unique(x[!is.na(x)])
                n <- suppressWarnings(as.numeric(u))
                u <- if (anyNA(n)) sort(u) else u[order(n)]
                if (length(u) > 12)
                    stop("선택지가 12가지를 넘습니다. 채점 결과나 점수가 아니라 학생이 고른 선택지 변수를 넣으세요.")
                if (length(key) > 0) {
                    if (!(key[j] %in% u))
                        stop(paste0(items[j], ": 정답(", key[j], ")을 고른 학생이 없습니다. 정답 칸의 순서와 값을 확인하세요."))
                    u <- c(setdiff(u, key[j]), key[j])
                }
                labs[[j]] <<- u
                match(x, u)
            })
            X <- as.data.frame(X); names(X) <- items
            names(labs) <- items
            list(X = X, labs = labs)
        },

        # 피험자 적합도: Zh(표준화 로그우도), infit·outfit 평균제곱 — 결측은 건너뛴다
        .personfit = function(mod, X, th) {
            n <- nrow(X); z <- matrix(0, n, 3); r <- matrix(0, n, 4)
            for (j in seq_len(ncol(X))) {
                ei <- mirt::extract.item(mod, j)
                P <- pmax(pmin(mirt::probtrace(ei, matrix(th)), 1 - 1e-10), 1e-10)
                cats <- sort(unique(X[[j]][!is.na(X[[j]])]))
                x <- match(X[[j]], cats); ok <- !is.na(x)
                L <- log(P); e <- rowSums(P * L); v <- rowSums(P * L^2) - e^2
                l <- L[cbind(seq_len(n), ifelse(ok, x, 1))]
                z[ok, ] <- z[ok, ] + cbind(l, e, v)[ok, ]
                k <- seq_len(ncol(P)) - 1
                m <- as.vector(P %*% k); w <- as.vector(P %*% k^2) - m^2
                d2 <- (x - 1 - m)^2
                r[ok, ] <- r[ok, ] + cbind(d2, w, d2 / w, 1)[ok, ]
            }
            data.frame(zh = (z[, 1] - z[, 2]) / sqrt(z[, 3]), infit = r[, 1] / r[, 2], outfit = r[, 3] / r[, 4])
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
            self$results$itemTrace$setTitle(if (o$type == "choice") "선택지 반응곡선" else if (poly) "범주반응곡선" else "문항특성곡선")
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
            choice <- o$type == "choice"
            poly <- o$type != "dich"      # 범주가 셋 이상인 모형(다분·선택지)
            key <- character(); labs <- NULL
            if (choice) {
                key <- private$.parseKey(o$key, length(o$items))
                if (length(key) == 0 && (isTRUE(o$mc2) || isTRUE(o$mc3))) {
                    self$results$comp$setNote("k", "내재 로짓 모형에는 정답이 필요합니다. '정답 번호' 칸에 문항 순서대로 정답을 쉼표로 구분해 넣으세요(예: 1,1,3,4).")
                    return()
                }
                if (length(key) > 0 && length(key) != length(o$items))
                    stop(paste0("정답의 수(", length(key), "개)가 문항 수(", length(o$items), "개)와 다릅니다."))
                cd <- private$.choiceData(self$data, o$items, key)
                X <- cd$X; labs <- cd$labs
            } else {
                X <- .numdf(self$data[, o$items, drop = FALSE])
            }
            keep <- rowSums(!is.na(X)) > 0
            X <- X[keep, , drop = FALSE]
            rn <- rownames(self$data)[keep]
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
                sp <- spec[[k]]
                mm1 <- if (isTRUE(sp$eq)) mirt::mirt.model(paste0("F1 = 1-", ncol(X), "\nCONSTRAIN = (1-", ncol(X), ", a1)")) else 1
                m <- try(suppressMessages(suppressWarnings(mirt::mirt(X, mm1, itemtype = sp$it,
                    key = if (grepl("NRM$", sp$it)) vapply(labs, length, 1L) else NULL,
                    SE = isTRUE(o$parSE), verbose = FALSE, technical = list(NCYCLES = o$ncycles)))), silent = TRUE)
                if (!inherits(m, "try-error") && is.finite(mirt::extract.mirt(m, "logLik")))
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
                    ll = mirt::extract.mirt(m, "logLik"), aic = ic["aic", k], bic = ic["bic", k],
                    sabic = mirt::extract.mirt(m, "SABIC"), hq = mirt::extract.mirt(m, "HQ"))
                prevk <- private$.prev(k, mods)
                if (!is.na(prevk)) {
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
                if (choice) ". 우도비 검정은 2PL-NLM과 3PL-NLM 사이에서만 한다(NRM과는 위계 관계가 아님)."
                else if (poly) ". GRM은 PCM·GPCM과 위계 관계가 아니므로 우도비 검정을 하지 않는다." else "."))
            nc <- names(mods)[!vapply(mods, function(m) isTRUE(mirt::extract.mirt(m, "converged")), TRUE)]
            if (length(nc) > 0)
                tab$setNote("c", paste0("최대 반복 수(", o$ncycles, ")까지 수렴 기준에 닿지 않은 모형: ",
                    paste(vapply(spec[nc], `[[`, "", "nm"), collapse = ", "), ". 반복 수를 늘려 결과가 달라지는지 확인한다."))
            if (choice)
                tab$setNote("m", if (length(key) > 0) "무응답은 결측으로 처리한다." else "무응답은 결측으로 처리한다. 정답을 넣지 않아 θ의 방향(부호)은 임의로 정해진다.")
            tab$setNote("n", paste0("N = ", nrow(X), ", 문항 ", ncol(X), "개. mirt EM 추정. 기준 모형: ", nm,
                "(능력 추정·검사정보·묶음 그래프)."))
            failed <- setdiff(names(spec), names(mods))
            if ("m4pl" %in% failed || any(grepl("4PL", vapply(spec[failed], `[[`, "", "nm"))))
                tab$setNote("f4", "4PL은 위 점근선까지 추정하므로 자료가 1,000명보다 적으면 아래 점근선이 위 점근선보다 커지는 등 추정에 실패하는 일이 흔하다.")
            if (length(failed) > 0)
                tab$setNote("f", paste0("추정하지 못한 모형: ",
                    paste(vapply(spec[failed], `[[`, "", "nm"), collapse = ", "), ".",
                    if ("fourth" %in% failed && poly) " RSM은 모든 문항의 응답 범주 수가 같아야 한다." else ""))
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
                if (spec[[k]]$it %in% c("rsm", "nominal", "2PLNRM", "3PLNRM")) {
                    private$.parsSpecial(pt, mods[[k]], spec[[k]]$it, X, labs, k == rk)
                    next
                }
                cf <- as.data.frame(mirt::coef(mods[[k]], IRTpars = TRUE, simplify = TRUE)$items)
                cols <- if (poly) c("a", grep("^b[0-9]+$", names(cf), value = TRUE))
                        else c("a", "b", if (spec[[k]]$it %in% c("3PL", "4PL")) "g", if (spec[[k]]$it == "4PL") "u")
                # 표준오차: 델타 방법으로 IRT 모수화에 맞춘 값(Rasch의 a는 고정이라 SE 없음)
                ses <- NULL
                if (isTRUE(o$parSE)) {
                    ses <- try(suppressWarnings(mirt::coef(mods[[k]], IRTpars = TRUE, printSE = TRUE)), silent = TRUE)
                    if (inherits(ses, "try-error")) ses <- NULL
                }
                fixa <- spec[[k]]$it == "Rasch"
                sec <- if (is.null(ses)) character() else if (fixa) setdiff(cols, "a") else cols
                for (cc in cols) {
                    ttl <- if (cc == "g") "c" else if (cc == "u") "d" else cc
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
                    if (spec[[k]]$it %in% c("3PL", "4PL")) ", c = 추측도" else "",
                    if (spec[[k]]$it == "4PL") ", d = 위 점근선" else "", ").",
                    if (spec[[k]]$it == "Rasch") " a = 1로 고정하고 능력 분포의 분산을 추정한다."
                    else if (isTRUE(spec[[k]]$eq)) " 모든 문항의 a를 같게 두고 추정한다. 척도: θ ~ N(0, 1)."
                    else " 척도: θ ~ N(0, 1).",
                    if (k == rk) " 기준 모형." else ""))
            }

            # 4-1. Infit·Outfit (Rasch 계열: 1PL / PCM)
            nna <- anyNA(X)
            fitnote <- if (nna) paste0(" 결측이 있는 응답자는 빼고 계산한다(", sum(stats::complete.cases(X)), "명 사용).") else ""
            if (isTRUE(o$infit) && choice)
                self$results$rfit$setNote("e", "Infit·Outfit은 선택지 번호 모형에는 쓰지 않는다. 채점한 0/1 자료로 이분 모형을 추정한다.")
            else if (isTRUE(o$infit)) {
                rt <- self$results$rfit
                rt$setTitle(paste0("문항 적합도 (Infit·Outfit) — ", if (poly) "PCM" else if (o$par1 == "onepl") "1PL" else "1PL (Rasch)"))
                if (is.null(mods[["first"]])) {
                    rt$setNote("e", paste0("Infit·Outfit은 ", if (poly) "PCM" else "1PL", " 모형을 함께 골라야 나온다."))
                } else {
                    f <- try(suppressWarnings(as.data.frame(mirt::itemfit(mods[["first"]], fit_stats = "infit", na.rm = nna))), silent = TRUE)
                    if (inherits(f, "try-error")) {
                        rt$setNote("e", "Infit·Outfit을 계산할 수 없습니다(결측이 있는 자료 등).")
                    } else {
                        for (i in seq_len(nrow(f))) {
                            w <- c(f$infit[i], f$outfit[i])
                            rt$addRow(rowKey = i, values = list(item = as.character(f$item[i]), infit = f$infit[i], zin = f$z.infit[i],
                                outfit = f$outfit[i], zout = f$z.outfit[i],
                                judge = if (anyNA(w)) "" else if (any(w > 2)) "부적합" else if (any(w > 1.5)) "검토" else if (any(w < .5)) "과적합" else "적합"))
                        }
                        rt$setNote("n", paste0("MNSQ의 기댓값은 1. 0.5~1.5 적합, 1.5 초과 검토, 2.0 초과 부적합(응답이 무작위적), 0.5 미만 과적합. mirt의 EAP 능력 추정값으로 계산한다.", fitnote))
                    }
                }
            }

            # 4. 문항 적합도 (모든 모형)
            if (o$itemfit) {
                for (k in names(spec)) {
                    ft <- self$results$ifit$get(key = k)
                    if (choice) {
                        ft$setNote("e", "S-X²는 총점에 기초하므로 선택지 번호 모형에는 제공하지 않는다.")
                        next
                    }
                    f <- if (is.null(mods[[k]])) NULL
                         else try(suppressMessages(mirt::itemfit(mods[[k]], fit_stats = "S_X2", na.rm = nna)), silent = TRUE)
                    if (nna) ft$setNote("na", trimws(fitnote))
                    if (is.null(f) || inherits(f, "try-error")) {
                        ft$setNote("e", "문항 적합도를 계산할 수 없습니다.")
                        next
                    }
                    for (i in seq_len(nrow(f)))
                        ft$addRow(rowKey = i, values = list(item = as.character(f$item[i]),
                            sx2 = f$S_X2[i], df = f$df.S_X2[i], rmsea = f$RMSEA.S_X2[i], p = f$p.S_X2[i]))
                }
            }

            # 4-2. G²·Zh (기준 모형)
            if (isTRUE(o$itemfit2)) {
                gt <- self$results$ifit2
                gt$setTitle(paste0("문항 적합도 (G²·Zh) — ", nm))
                f <- if (choice) structure("", class = "try-error") else try(suppressMessages(suppressWarnings(
                    mirt::itemfit(mod, fit_stats = c("G2", "Zh"), na.rm = nna))), silent = TRUE)
                if (inherits(f, "try-error")) {
                    gt$setNote("e", if (choice) "선택지 번호 모형에는 제공하지 않는다." else "G²·Zh를 계산할 수 없습니다.")
                } else {
                    for (i in seq_len(nrow(f)))
                        gt$addRow(rowKey = i, values = list(item = as.character(f$item[i]), g2 = f$G2[i], df = f$df.G2[i],
                            rmsea = f$RMSEA.G2[i], p = f$p.G2[i], zh = f$Zh[i]))
                    gt$setNote("n", paste0("G²는 능력 추정값으로 나눈 집단에서 관찰 비율과 기대 비율을 비교한다. 표본이 크거나 문항이 적으면 과하게 유의해지기 쉬우므로 S-X²를 우선한다. ",
                        "Zh는 표준화 로그우도로, 큰 음수(-2 미만)이면 부적합을 의심한다.", fitnote))
                }
            }

            # 5. 모형 적합도 M2/C2 (모든 모형)
            if (isTRUE(o$m2) && choice)
                self$results$m2tab$setNote("e", "선택지 번호 모형에는 제공하지 않는다.")
            else if (o$m2) {
                t2 <- self$results$m2tab
                stat <- if (poly) "C2" else "M2"
                bad <- character()
                for (k in names(spec)) {
                    mm <- if (is.null(mods[[k]])) NULL
                          else try(suppressWarnings(mirt::M2(mods[[k]], type = stat, na.rm = nna)), silent = TRUE)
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
            mth <- o$thetaMethod
            est <- function(me) suppressMessages(suppressWarnings(mirt::fscores(mod, method = me, full.scores = TRUE, full.scores.SE = TRUE)))
            eap <- est("EAP")
            fs <- if (mth == "EAP") eap else est(mth)
            th <- fs[, 1]
            se <- fs[, 2]
            fin <- is.finite(th)
            tot <- if (!choice) rowSums(X, na.rm = TRUE)
                   else if (length(key) > 0) rowSums(mapply(function(x, l) x == length(l), X, labs), na.rm = TRUE) else NULL
            rel <- if (mth %in% c("EAP", "MAP")) try(mirt::empirical_rxx(fs), silent = TRUE) else structure("", class = "try-error")
            self$results$theta$setRow(rowNo = 1, values = list(n = sum(fin), mean = mean(th[fin]),
                sd = stats::sd(th[fin]), min = min(th[fin]), max = max(th[fin]), mse = mean(se[fin]),
                rsum = if (is.null(tot)) NA else stats::cor(th[fin], tot[fin]),
                rel = if (inherits(rel, "try-error")) NA else as.numeric(rel)))
            self$results$theta$setTitle(paste0("능력 추정값(", mth, ") 요약 — ", nm))
            if (!all(fin))
                self$results$theta$setNote("i", paste0("모든 문항을 맞히거나 틀리는 등으로 추정값이 ±∞인 ", sum(!fin), "명은 요약에서 뺐다."))
            if (isTRUE(o$thetaCmp) || isTRUE(o$plotTheta)) {
                sc <- list(EAP = eap)
                for (me in c("MAP", "ML", "WLE")) sc[[me]] <- if (me == mth) fs else try(est(me), silent = TRUE)
                pd <- list()
                for (me in names(sc)) {
                    z <- sc[[me]]
                    if (inherits(z, "try-error")) { self$results$thcmp$addRow(rowKey = me, values = list(m = me)); next }
                    f1 <- is.finite(z[, 1])
                    self$results$thcmp$addRow(rowKey = me, values = list(m = me, n = sum(f1), inf = sum(!f1), mean = mean(z[f1, 1]),
                        sd = stats::sd(z[f1, 1]), min = min(z[f1, 1]), max = max(z[f1, 1]), mse = mean(z[f1, 2][is.finite(z[f1, 2])]),
                        r = if (me == "EAP") NA else stats::cor(z[f1, 1], eap[f1, 1]),
                        rmsd = if (me == "EAP") NA else sqrt(mean((z[f1, 1] - eap[f1, 1])^2))))
                    if (me != "EAP") pd[[me]] <- data.frame(eap = eap[f1, 1], y = z[f1, 1], m = me)
                }
                self$results$thcmp$setNote("n", paste0("기준 모형 ", nm, ". RMSD = √평균(추정값 차이²). ML은 만점·0점인 응답자의 θ를 추정하지 못하며, 이들은 빼고 계산한다."))
                self$results$thplot$setState(list(d = do.call(rbind, pd)))
            }
            # 피험자 적합도 (EAP θ 기준)
            if (isTRUE(o$pfit) || isTRUE(o$plotPfit) || isTRUE(o$zhOut)) {
                pf <- private$.personfit(mod, X, eap[, 1])
                cutz <- o$pfitCut
                bad <- which(is.finite(pf$zh) & pf$zh < cutz)
                bad <- bad[order(pf$zh[bad])]
                zz <- pf$zh[is.finite(pf$zh)]
                self$results$pfsum$setTitle(paste0("피험자 적합도 요약 — ", nm))
                self$results$pfsum$addRow(rowKey = 1, values = list(n = length(zz), mean = mean(zz), sd = stats::sd(zz),
                    min = min(zz), max = max(zz), k = length(bad), pct = 100 * length(bad) / length(zz)))
                self$results$pfsum$setNote("n", paste0("Zh는 응답 유형이 모형에서 기대되는 정도를 표준화한 값으로, 작을수록(음수) 뜻밖의 응답이 많다. 기준 ", .fmt(cutz), " 미만을 부적합으로 셌다."))
                pl <- self$results$pflist
                ez <- order(-colMeans(X, na.rm = TRUE))
                if (poly) pl$getColumn("pat")$setVisible(FALSE)
                if (choice) { pl$getColumn("infit")$setVisible(FALSE); pl$getColumn("outfit")$setVisible(FALSE) }
                for (i in utils::head(bad, 30))
                    pl$addRow(rowKey = i, values = list(row = as.integer(rn[i]), tot = if (is.null(tot)) NA else tot[i], th = eap[i, 1],
                        zh = pf$zh[i], infit = pf$infit[i], outfit = pf$outfit[i],
                        pat = if (poly) "" else paste(ifelse(is.na(X[i, ez]), "-", as.integer(X[i, ez])), collapse = "")))
                pl$setNote("n", if (length(bad) == 0) "기준에 걸린 응답자가 없다."
                    else paste0("θ는 EAP 추정값.", if (length(bad) > 30) paste0(" 모두 ", length(bad), "명 가운데 30명만 보인다. 전체 값은 '저장'의 Zh로 데이터에 넣는다.") else ""))
                self$results$pfplot$setState(list(z = zz, cut = cutz))
                if (isTRUE(o$zhOut) && self$results$zhOut$isNotFilled()) {
                    self$results$zhOut$setRowNums(rn)
                    self$results$zhOut$setValues(pf$zh)
                }
            }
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
                            lab <- if (choice) paste0(labs[[j]], ifelse(length(key) > 0 & seq_along(labs[[j]]) == length(labs[[j]]), "*", ""))
                                   else if (length(cats) == ncol(P)) as.character(cats) else as.character(seq_len(ncol(P)))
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

            # 7-1. 관찰 비율과 모형 곡선 (기준 모형): EAP θ를 10집단으로
            if (isTRUE(o$plotEmp)) {
                g <- cut(rank(eap[, 1], ties.method = "first"), 10, labels = FALSE)
                for (j in seq_along(o$items)) {
                    ei <- mirt::extract.item(mod, j)
                    P <- mirt::probtrace(ei, Theta)
                    if (choice) {
                        y <- as.integer(X[[j]] == ncol(P)); cv <- P[, ncol(P)]
                    } else {
                        lo <- min(X[[j]], na.rm = TRUE); y <- X[[j]] - (if (poly) 0 else lo)
                        cats <- sort(unique(X[[j]][!is.na(X[[j]])])); cv <- as.vector(P %*% (if (poly) cats else seq_along(cats) - 1))
                    }
                    self$results$itemEmp$get(key = o$items[j])$setState(list(cv = data.frame(theta = Theta[, 1], y = cv),
                        pt = data.frame(theta = as.vector(tapply(eap[, 1], g, mean)), y = as.vector(tapply(y, g, mean, na.rm = TRUE))),
                        poly = poly && !choice, nm = nm))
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
                    y <- if (choice) { P <- mirt::probtrace(ei, Theta); P[, ncol(P)] }
                         else if (poly) mirt::expected.item(ei, Theta, min = min(X[[j]], na.rm = TRUE))
                         else mirt::probtrace(ei, Theta)[, 2]
                    tr[[v]] <- data.frame(theta = Theta[, 1], p = y, item = v)
                    inf[[v]] <- data.frame(theta = Theta[, 1], info = mirt::iteminfo(ei, Theta), item = v)
                }
                if (o$groupTrace)
                    self$results$groupTrace$get(key = key)$setState(list(d = do.call(rbind, tr), poly = poly && !choice, nm = nm))
                if (o$groupInfo)
                    self$results$groupInfo$get(key = key)$setState(list(d = do.call(rbind, inf), nm = nm))
            }

            # 9. 검사정보함수 (기준 모형)
            tif <- mirt::testinfo(mod, Theta)
            self$results$tif$setState(list(d = data.frame(theta = Theta[, 1], info = tif), nm = nm))
            self$results$tif$setTitle(paste0("검사정보함수와 조건부 측정의 표준오차(CSEM) — ", nm))
        },

        # RSM·NRM·내재 로짓의 문항 모수표
        .parsSpecial = function(pt, m, it, X, labs, isRef) {
            cf <- as.matrix(mirt::coef(m, IRTpars = it != "rsm", simplify = TRUE)$items)
            items <- rownames(cf)
            ref <- if (isRef) " 기준 모형." else ""
            add <- function(n, t) pt$addColumn(name = n, title = t, type = "number")
            if (it == "rsm") {
                bk <- grep("^b[0-9]+$", colnames(cf)); B <- cf[, bk, drop = FALSE]
                tau <- B[1, ] - mean(B[1, ])
                add("b", "b (위치)")
                for (i in seq_along(tau)) add(paste0("t", i), paste0("τ", i))
                for (i in seq_along(items)) {
                    v <- list(item = items[i], b = mean(B[i, ]) - cf[i, "c"])
                    for (h in seq_along(tau)) v[[paste0("t", h)]] <- tau[h]
                    pt$addRow(rowKey = i, values = v)
                }
                pt$setNote("p", paste0("b = 문항의 위치(범주 경계의 평균), τ = 모든 문항에 공통인 경계 간격(합 0). 문항 i의 h번째 경계는 b + τh. a = 1로 고정하고 능력 분산을 추정한다.", ref))
                return(invisible())
            }
            nested <- it != "nominal"
            if (nested) { add("a", "a"); add("b", "b"); if (it == "3PLNRM") add("g", "c") }
            allv <- lapply(seq_along(items), function(i) if (!is.null(labs)) labs[[items[i]]] else as.character(sort(unique(X[[i]][!is.na(X[[i]])]))))
            lv <- unique(unlist(allv)); n1 <- suppressWarnings(as.numeric(lv)); lv <- if (anyNA(n1)) sort(lv) else lv[order(n1)]
            sl <- if (nested) "오답 기울기 λ" else "기울기 a"; ic <- if (nested) "오답 절편 ζ" else "절편 c"
            for (i in seq_along(lv)) pt$addColumn(name = paste0("s", i), title = lv[i], superTitle = sl, type = "number")
            for (i in seq_along(lv)) pt$addColumn(name = paste0("i", i), title = lv[i], superTitle = ic, type = "number")
            ca <- grep("^a[0-9]+$", colnames(cf), value = TRUE); cc <- grep("^c[0-9]+$", colnames(cf), value = TRUE)
            for (i in seq_along(items)) {
                v <- list(item = items[i])
                if (nested) { v$a <- cf[i, "a"]; v$b <- cf[i, "b"]; if (it == "3PLNRM") v$g <- cf[i, "g"] }
                ops <- if (nested) utils::head(allv[[i]], -1) else allv[[i]]
                for (h in seq_along(lv)) { v[[paste0("s", h)]] <- NA; v[[paste0("i", h)]] <- NA }
                for (h in seq_along(ops)) {
                    w <- match(ops[h], lv)
                    v[[paste0("s", w)]] <- cf[i, ca[h]]; v[[paste0("i", w)]] <- cf[i, cc[h]]
                }
                for (h in names(v)) if (length(v[[h]]) == 1 && is.na(v[[h]])) v[[h]] <- ""
                pt$addRow(rowKey = i, values = v)
            }
            pt$setNote("p", paste0(if (nested) "a·b = 정답 여부에 대한 변별도와 난이도, λ·ζ = 틀린 학생이 어느 오답지를 고르는지에 대한 기울기와 절편(문항마다 합 0). 빈칸은 정답지다."
                else "범주마다 기울기와 절편이 하나씩 있고 문항마다 합이 0이다. 기울기가 가장 큰 범주가 능력이 높을수록 많이 고르는 범주다.", " 표준오차는 싣지 않았다. 척도: θ ~ N(0, 1).", ref))
        },

        .plotThetaCmp = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d; d$m <- factor(d$m, levels = c("MAP", "ML", "WLE"))
            print(ggplot2::ggplot(d, ggplot2::aes(eap, y)) + ggplot2::geom_abline(linetype = "dashed", colour = "grey50") +
                ggplot2::geom_point(size = 1, alpha = .5) + ggplot2::facet_wrap(~m) +
                ggplot2::labs(x = "EAP", y = "Estimate") + ggtheme)
            TRUE
        },

        .plotPf = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            print(ggplot2::ggplot(data.frame(z = s$z), ggplot2::aes(z)) +
                ggplot2::geom_histogram(bins = 30, fill = "grey80", colour = "grey30") +
                ggplot2::geom_vline(xintercept = s$cut, linetype = "dashed", linewidth = .9) +
                ggplot2::labs(x = "Zh (person fit)", y = "Count") + ggtheme)
            TRUE
        },

        .plotItemEmp = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            p <- ggplot2::ggplot(s$cv, ggplot2::aes(theta, y)) + ggplot2::geom_line(linewidth = .9) +
                ggplot2::geom_point(data = s$pt, size = 2.6, shape = 21, fill = "white") +
                ggplot2::labs(x = expression(theta), y = if (s$poly) "Mean item score" else "Proportion correct", subtitle = s$nm)
            if (!s$poly) p <- p + ggplot2::coord_cartesian(ylim = c(0, 1))
            print(p + ggtheme)
            TRUE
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
                if (length(unique(d$model)) == 1 && nlevels(d$cat) <= 6) {
                    # 모형이 하나면 범주를 선 모양으로도 구분한다(흑백 인쇄)
                    print(ggplot2::ggplot(d, ggplot2::aes(theta, p, colour = cat, linetype = cat)) + ggplot2::geom_line(linewidth = 0.8) +
                        ggplot2::scale_linetype_manual(values = c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash")[seq_len(nlevels(d$cat))]) +
                        ggplot2::scale_colour_grey(start = 0, end = 0.5) + ggplot2::coord_cartesian(ylim = c(0, 1)) +
                        ggplot2::labs(x = expression(theta), y = expression(P(theta)), colour = "Category", linetype = "Category") + ggtheme +
                        ggplot2::theme(legend.key.width = grid::unit(1, "cm")))
                    return(TRUE)
                }
                p <- ggplot2::ggplot(d, ggplot2::aes(theta, p, colour = cat,
                        linetype = model, group = interaction(cat, model))) +
                    ggplot2::geom_line(linewidth = 0.8) +
                    ggplot2::scale_linetype_manual(values = c("solid", "dashed", "dotted", "dotdash", "longdash")[seq_along(s$mlev)]) +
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
