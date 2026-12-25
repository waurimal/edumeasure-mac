irtmultiClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "irtmultiClass",
    inherit = irtmultiBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_irtmulti(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .init = function() .apaVis(self),

        .factors = function() {
            o <- self$options; fs <- list()
            for (i in 1:5) {
                v <- o[[paste0("f", i)]]
                if (length(v) == 0) next
                nm <- trimws(o[[paste0("f", i, "name")]])
                if (!nzchar(nm)) nm <- paste0("F", i)
                if (nm %in% names(fs)) stop(paste0("차원 이름이 겹칩니다: ", nm, ". 차원마다 다른 이름을 붙이세요."))
                fs[[nm]] <- v
            }
            fs
        },

        # mirt.model 문장. L: 문항 × 차원 논리행렬
        .syntax = function(L, cor, eq) {
            s <- vapply(seq_len(ncol(L)), function(k) paste0("D", k, " = ", paste(which(L[, k]), collapse = ",")), "")
            if (cor && ncol(L) > 1) s <- c(s, paste0("COV = ", paste0("D", seq_len(ncol(L)), collapse = "*")))
            if (eq) {
                one <- rowSums(L) == 1
                cs <- vapply(seq_len(ncol(L)), function(k) { w <- which(L[, k] & one); if (length(w) > 1) paste0("(", paste(w, collapse = ","), ",a", k, ")") else "" }, "")
                cs <- cs[nzchar(cs)]
                if (length(cs)) s <- c(s, paste0("CONSTRAIN = ", paste(cs, collapse = ", ")))
            }
            mirt::mirt.model(paste(s, collapse = "\n"))
        },

        # 이요인 모형의 EAP: 특수 차원마다 (일반, 특수) 2차원으로 나누어 적분한다
        .eapBi = function(m, X, L) {
            q <- seq(-5, 5, length.out = 41); w <- stats::dnorm(q); w <- w / sum(w); Q <- length(q)
            K <- ncol(L); n <- nrow(X); e <- expand.grid(g = q, s = q)
            V <- pmax(diag(as.matrix(mirt::coef(m, simplify = TRUE)$cov)), 1e-8)
            LL <- vector("list", K); M <- vector("list", K)
            for (k in seq_len(K)) {
                T <- matrix(0, nrow(e), K + 1); T[, 1] <- e$g * sqrt(V[1]); T[, k + 1] <- e$s * sqrt(V[k + 1])
                l <- matrix(0, n, nrow(e))
                for (j in which(L[, k])) {
                    P <- log(pmax(mirt::probtrace(mirt::extract.item(m, j), T), 1e-300))
                    x <- match(X[[j]], sort(unique(X[[j]][!is.na(X[[j]])]))); ok <- !is.na(x)
                    l[ok, ] <- l[ok, ] + t(P)[x[ok], , drop = FALSE]
                }
                LL[[k]] <- exp(l)
                M[[k]] <- vapply(seq_len(Q), function(g) as.vector(LL[[k]][, e$g == q[g], drop = FALSE] %*% w), numeric(n))
                dim(M[[k]]) <- c(n, Q)
            }
            post <- Reduce(`*`, M) * rep(w, each = n); C <- rowSums(post)
            mg <- as.vector(post %*% q) / C; out <- list(mg * sqrt(V[1])); se <- list(sqrt(pmax(as.vector(post %*% q^2) / C - mg^2, 0) * V[1]))
            for (k in seq_len(K)) {
                R <- Reduce(`*`, M[-k], matrix(1, n, Q)) * rep(w, each = n)
                f <- function(z) Reduce(`+`, lapply(seq_len(Q), function(g) R[, g] * as.vector(LL[[k]][, e$g == q[g], drop = FALSE] %*% (w * z)))) / C
                m1 <- f(q); out[[k + 1]] <- m1 * sqrt(V[k + 1]); se[[k + 1]] <- sqrt(pmax(f(q^2) - m1^2, 0) * V[k + 1])
            }
            do.call(cbind, c(out, se))
        },

        .run0 = function() {
            o <- self$options; r <- self$results
            fs <- private$.factors()
            if (length(fs) == 0) return()
            st <- o$structure
            items <- unique(unlist(fs)); items <- items[order(match(items, names(self$data)))]   # 자료의 열 순서로
            if (length(items) < 3) return()
            if (st != "efa" && length(fs) < 2) {
                r$comp$setNote("k", "차원이 둘 이상이어야 합니다. '차원 2 문항' 상자에도 문항을 넣거나 구조를 '탐색적'으로 바꾸세요.")
                return()
            }
            if (st != "efa" && any(lengths(fs) < 2)) stop("각 차원에는 문항이 2개 이상 있어야 합니다.")
            if (st == "bifactor" && any(duplicated(unlist(fs))))
                stop("이요인 모형에서는 한 문항이 특수 차원 하나에만 속해야 합니다. 두 상자에 함께 든 문항을 한쪽에서 빼세요.")
            X <- .numdf(self$data[, items, drop = FALSE])
            keep <- rowSums(!is.na(X)) > 0
            X <- X[keep, , drop = FALSE]; rn <- rownames(self$data)[keep]
            ncat <- vapply(X, function(x) length(unique(x[!is.na(x)])), 1L)
            if (any(ncat < 2)) stop(paste0("응답이 한 가지뿐인 문항은 모수를 추정할 수 없습니다. 빼고 다시 실행하세요: ", paste(items[ncat < 2], collapse = ", ")))
            bin <- ncat == 2
            if (o$model %in% c("m3pl", "pc") && !all(bin)) stop("3PL과 비보상 모형은 0/1 문항에만 쓸 수 있습니다. 문항 모형을 바꾸세요.")
            nfac <- if (st == "efa") o$nfact else length(fs)
            L <- if (st == "efa") matrix(TRUE, length(items), nfac) else vapply(fs, function(v) items %in% v, logical(length(items)))
            if (st == "efa" && o$model == "pc") stop("비보상 모형은 확인적 구조에서만 추정합니다.")
            if (st == "bifactor" && o$model == "pc") stop("비보상 모형은 이요인 구조에 쓰지 않습니다. 구조를 '확인적'으로 바꾸세요.")
            it <- ifelse(bin, switch(o$model, rasch = "Rasch", m3pl = "3PL", "2PL"), switch(o$model, rasch = "Rasch", gpcm = "gpcm", "graded"))
            itc <- it
            if (o$model == "pc") {
                if (!any(rowSums(L) > 1)) stop("비보상 모형은 두 차원에 함께 속하는 문항이 있을 때만 보상 모형과 달라집니다. 그런 문항을 두 상자에 모두 넣으세요.")
                it[rowSums(L) > 1] <- "PC2PL"
            }
            fit <- function(mod, itemtype, nd, SE = FALSE) try(suppressMessages(suppressWarnings(mirt::mirt(X, mod, itemtype = itemtype,
                SE = SE, method = if (nd > 3) "QMCEM" else "EM", quadpts = if (nd == 3) 15 else NULL,
                technical = if (nd == 3) list(theta_lim = c(-4, 4)) else list(), verbose = FALSE))), silent = TRUE)
            # 1. 모형 추정 (단순한 모형부터)
            mods <- list(); sameNest <- TRUE
            nm <- switch(st, cfa = paste0("확인적 ", nfac, "차원", if (o$model == "pc") " (비보상)" else ""), bifactor = "이요인", efa = paste0("탐색적 ", nfac, "차원"))
            st0 <- r$mstate$state      # 출력·그래프 옵션만 바꾸면 다시 추정하지 않는다
            if (!is.null(st0)) { mods <- st0; main <- mods[[nm]] } else {
            main <- switch(st,
                cfa = fit(private$.syntax(L, o$factorCor, o$eqSlope), it, nfac, isTRUE(o$parSE)),
                bifactor = try(suppressMessages(suppressWarnings(mirt::bfactor(X, apply(L, 1, which), itemtype = it, SE = isTRUE(o$parSE), verbose = FALSE))), silent = TRUE),
                efa = fit(nfac, it, nfac))
            if (inherits(main, "try-error"))
                stop(paste0("모형을 추정하지 못했습니다: ", sub("^.*?: ", "", as.character(main))))
            if (isTRUE(o$compare)) {
                if (st == "efa") { for (k in seq_len(nfac - 1)) mods[[if (k == 1) "일차원" else paste0("탐색적 ", k, "차원")]] <- fit(k, itc, k) }
                else {
                    mods[["일차원"]] <- fit(1, itc, 1)
                    if (st == "bifactor") mods[[paste0("확인적 ", nfac, "차원")]] <- fit(private$.syntax(L, TRUE, FALSE), itc, nfac)
                    if (o$model == "pc") mods[[paste0("확인적 ", nfac, "차원 (보상)")]] <- fit(private$.syntax(L, o$factorCor, FALSE), itc, nfac)
                }
            }
            mods[[nm]] <- main
            mods <- Filter(function(m) !inherits(m, "try-error"), mods)
            r$mstate$setState(mods)
            }
            g <- function(m, w) mirt::extract.mirt(m, w)
            # 위계 관계: 일차원 ⊂ 확인적(상관 1), 일차원 ⊂ 이요인, 탐색적 k ⊂ k+1. 확인적 ↔ 이요인, 보상 ↔ 비보상은 검정하지 않는다
            prev <- NULL
            for (k in names(mods)) {
                m <- mods[[k]]
                row <- list(model = k, npar = g(m, "nest"), ll = g(m, "logLik"), aic = g(m, "AIC"), bic = g(m, "BIC"), sabic = g(m, "SABIC"))
                b <- if (st == "efa") prev else if (k != "일차원" && !(k == nm && o$model == "pc") && !(st == "cfa" && (!o$factorCor || o$eqSlope))) mods[["일차원"]] else NULL
                if (!is.null(b) && g(m, "nest") > g(b, "nest")) {
                    chi <- 2 * (g(m, "logLik") - g(b, "logLik")); df <- g(m, "nest") - g(b, "nest")
                    row <- c(row, list(chisq = chi, df = df, p = stats::pchisq(max(chi, 0), df, lower.tail = FALSE)))
                }
                r$comp$addRow(rowKey = k, values = row)
                prev <- m
            }
            if (length(mods) > 1) {
                best <- function(w) names(mods)[which.min(vapply(mods, g, 1, w))]
                r$comp$setNote("b", paste0("AIC 최소: ", best("AIC"), ", BIC 최소: ", best("BIC"), ". ",
                    if (st == "efa") "우도비 검정은 차원이 하나 적은 모형과 비교한 것이다."
                    else paste0("우도비 검정은 일차원 모형과 비교한 것이다", if (st == "bifactor") "(이요인과 확인적 모형은 AIC·BIC로 비교한다)" else "", ".",
                        if (st == "cfa") " 일차원 모형은 차원 사이 상관을 1로 둔 경우여서 p는 어림값이다." else "")))
            }
            nc <- names(mods)[!vapply(mods, function(m) isTRUE(g(m, "converged")), TRUE)]
            r$comp$setNote("n", paste0("N = ", nrow(X), ", 문항 ", ncol(X), "개. mirt ", if (nfac > 3) "준몬테카를로 EM" else "EM", " 추정. 문항 모형: ",
                paste(unique(ifelse(it == "graded", "GRM", ifelse(it == "gpcm", "GPCM", ifelse(it == "Rasch" & !bin, "PCM", ifelse(it == "PC2PL", "비보상 2PL", it))))), collapse = "·"), "."))
            if (length(nc)) r$comp$setNote("c", paste0("수렴 기준에 닿지 않은 모형: ", paste(nc, collapse = ", "), "."))

            # 2. 적합도
            if (isTRUE(o$m2)) {
                stat <- if (all(bin)) "M2" else "C2"
                r$m2tab$setTitle(paste0("모형 적합도 (", stat, ")"))
                for (k in names(mods)) {
                    mm <- try(suppressMessages(suppressWarnings(mirt::M2(mods[[k]], type = stat, na.rm = anyNA(X), QMC = mirt::extract.mirt(mods[[k]], "nfact") > 2, quadpts = if (mirt::extract.mirt(mods[[k]], "nfact") > 2) 700 else NULL))), silent = TRUE)
                    if (inherits(mm, "try-error")) { r$m2tab$addRow(rowKey = k, values = list(model = k)); r$m2tab$setNote("e", paste0(stat, "를 계산할 수 없는 모형이 있다(자유도 부족 등).")) }
                    else r$m2tab$addRow(rowKey = k, values = list(model = k, stat = mm[1, 1], df = mm$df, p = mm$p, rmsea = mm$RMSEA, srmsr = mm$SRMSR, cfi = mm$CFI, tli = mm$TLI))
                }
            }

            # 3. 문항 모수
            dn <- switch(st, cfa = names(fs), bifactor = c("일반", names(fs)), efa = paste0("차원 ", seq_len(nfac)))
            nd <- length(dn)
            cf <- if (st == "efa") mirt::coef(main, rotate = o$rotate, simplify = TRUE, verbose = FALSE) else mirt::coef(main, simplify = TRUE)
            I <- as.matrix(cf$items)
            an <- paste0("a", seq_len(nd))
            dc <- grep("^d[0-9]*$", colnames(I), value = TRUE)
            dc <- dc[colSums(!is.na(I[, dc, drop = FALSE])) > 0]
            if (any(it == "PC2PL")) dc <- intersect(c("d", paste0("d", 1:9)), dc)
            ses <- if (isTRUE(o$parSE) && st != "efa") try(mirt::coef(main, printSE = TRUE), silent = TRUE) else NULL
            if (inherits(ses, "try-error")) ses <- NULL
            pt <- r$pars
            cols <- c(an, dc, if (o$model == "m3pl") "g")
            ttl <- c(paste0("a", seq_len(nd), " (", dn, ")"), dc, if (o$model == "m3pl") "c")
            for (i in seq_along(cols)) {
                pt$addColumn(name = cols[i], title = ttl[i], type = "number")
                if (!is.null(ses) && cols[i] != "g") pt$addColumn(name = paste0("se_", cols[i]), title = paste0("SE(", cols[i], ")"), type = "number")
            }
            free <- function(i, k) st == "efa" || (st == "bifactor" && (k == 1 || L[i, k - 1])) || (st == "cfa" && L[i, k])
            blank <- function(v) lapply(v, function(x) if (is.null(x) || (length(x) == 1 && is.na(x))) "" else x)
            for (i in seq_len(nrow(I))) {
                v <- list(item = items[i])
                for (cc in cols) {
                    val <- I[i, cc]
                    if (cc %in% an && !free(i, match(cc, an))) val <- NA
                    if (it[i] == "PC2PL" && cc == "d") val <- NA
                    if (it[i] != "PC2PL" && any(it == "PC2PL") && cc != "d" && cc %in% dc) val <- NA
                    v[[cc]] <- val
                    if (!is.null(ses) && cc != "g") {
                        m1 <- ses[[items[i]]]
                        v[[paste0("se_", cc)]] <- if (is.na(val) || !("SE" %in% rownames(m1)) || !(cc %in% colnames(m1))) NA else as.numeric(m1["SE", cc])
                    }
                }
                pt$addRow(rowKey = i, values = blank(v))
            }
            pt$setTitle(paste0("문항 모수 (기울기·절편) — ", nm))
            pt$setNote("p", paste0("로짓 = a1θ1 + a2θ2 + … + d. d는 절편이므로 클수록 쉬운 문항이다", if (length(dc) > 1 && !any(it == "PC2PL")) "(다분 문항은 범주 경계마다 하나)" else "", ".",
                if (any(it == "PC2PL")) " 두 차원에 속한 문항은 비보상 모형으로, 차원마다 절편(d1, d2 …)이 따로 있고 차원별 정답 확률을 곱해 정답 확률을 얻는다." else "",
                if (st == "efa") paste0(" 회전: ", o$rotate, ".") else " 빈칸은 0으로 고정한 기울기다.",
                if (o$model == "rasch") " 기울기는 1로 고정하고 차원별 분산을 추정한다." else ""))

            # 4. MDISC·MDIFF
            if (isTRUE(o$mdisc)) {
                A <- I[, an, drop = FALSE]; A[is.na(A)] <- 0
                comp <- it != "PC2PL"
                md <- sqrt(rowSums(A^2))
                dd <- setdiff(dc, if (any(!comp)) paste0("d", 1:9) else character())
                for (h in seq_along(dd)) r$mdt$addColumn(name = paste0("m", h), title = if (length(dd) == 1) "MDIFF" else paste0("MDIFF", h), type = "number")
                for (h in seq_len(nd)) r$mdt$addColumn(name = paste0("ang", h), title = dn[h], superTitle = "차원 축과의 각도(°)", type = "number")
                for (i in seq_along(items)) {
                    v <- list(item = items[i], mdisc = if (comp[i]) md[i] else NA)
                    for (h in seq_along(dd)) v[[paste0("m", h)]] <- if (comp[i] && !is.na(I[i, dd[h]])) -I[i, dd[h]] / md[i] else NA
                    for (h in seq_len(nd)) v[[paste0("ang", h)]] <- if (comp[i]) acos(max(-1, min(1, A[i, h] / md[i]))) * 180 / pi else NA
                    r$mdt$addRow(rowKey = i, values = blank(v))
                }
                r$mdt$setNote("n", paste0("MDISC = √(Σa²), MDIFF = −d/MDISC. 각도가 작은 축의 차원을 주로 잰다.", if (any(!comp)) " 비보상 문항에는 정의하지 않는다." else ""))
            }

            # 5. 표준화 부하량·상관·이요인 지수
            Phi <- as.matrix(cf$cov)[seq_len(nd), seq_len(nd), drop = FALSE]
            Fl <- if (any(it == "PC2PL")) NULL else {
                A <- I[, an, drop = FALSE]; A[is.na(A)] <- 0
                S <- sqrt(diag(Phi)); As <- sweep(A, 2, S, "*") / 1.702
                R <- stats::cov2cor(Phi); den <- sqrt(1 + rowSums((As %*% R) * As))
                As / den
            }
            R <- stats::cov2cor(Phi)
            if (isTRUE(o$load)) {
                if (is.null(Fl)) r$loadt$setNote("e", "비보상 문항이 있으면 표준화 부하량을 계산하지 않는다.")
                else {
                    for (h in seq_len(nd)) r$loadt$addColumn(name = paste0("l", h), title = dn[h], type = "number", format = "zto")
                    r$loadt$addColumn(name = "h2", title = "h²", type = "number", format = "zto")
                    h2 <- rowSums((Fl %*% R) * Fl)
                    for (i in seq_along(items)) {
                        v <- list(item = items[i])
                        for (h in seq_len(nd)) v[[paste0("l", h)]] <- if (free(i, h)) Fl[i, h] else NA
                        v$h2 <- h2[i]
                        r$loadt$addRow(rowKey = i, values = blank(v))
                    }
                    r$loadt$setNote("n", "기울기를 요인분석의 부하량으로 바꾼 값(1.702로 나누어 정규오자이브 척도로 옮김). h² = 문항이 차원들로 설명되는 비율.")
                }
            }
            if (st == "bifactor" && !is.null(Fl)) {
                h2 <- rowSums(Fl^2); u <- 1 - h2
                sp <- vapply(seq_along(fs), function(k) { w <- L[, k]; c(sum(Fl[w, k + 1]^2), sum(Fl[w, 1])^2, sum(Fl[w, k + 1])^2, sum(u[w])) }, numeric(4))
                tv <- sum(Fl[, 1])^2 + sum(sp[3, ]) + sum(u)
                r$bi$addRow(rowKey = 0, values = list(dim = "일반", ecv = sum(Fl[, 1]^2) / sum(Fl^2), omega = 1 - sum(u) / tv, omegaH = sum(Fl[, 1])^2 / tv))
                for (k in seq_along(fs)) { t1 <- sum(sp[2:4, k])
                    r$bi$addRow(rowKey = k, values = list(dim = names(fs)[k], ecv = sp[1, k] / sum(Fl^2), omega = 1 - sp[4, k] / t1, omegaH = sp[3, k] / t1)) }
                r$bi$setNote("n", "ECV = 공통분산 가운데 그 차원이 차지하는 비율(합 1). ωH는 총점(특수 차원은 하위점수)의 분산 가운데 그 차원 하나로 설명되는 비율이다. 일반 차원의 ECV와 ωH가 크면(대략 .70·.80 이상) 총점 하나로 해석해도 무리가 적다.")
            }
            fc <- r$fcor
            if (st == "bifactor") fc$setVisible(FALSE)
            else if (nd > 1) {
                if (o$model == "rasch") { fc$addColumn(name = "var", title = "분산", type = "number") }
                for (h in seq_len(nd)) fc$addColumn(name = paste0("c", h), title = dn[h], type = "number", format = "zto")
                for (i in seq_len(nd)) {
                    v <- list(dim = dn[i]); if (o$model == "rasch") v$var <- Phi[i, i]
                    for (h in seq_len(nd)) v[[paste0("c", h)]] <- if (h <= i) R[i, h] else NA
                    fc$addRow(rowKey = i, values = blank(v))
                }
                if (st == "cfa" && !o$factorCor) fc$setNote("n", "상관을 0으로 고정했다.")
                else fc$setNote("n", "측정오차를 뺀 잠재 능력 사이의 상관이다.")
            }

            # 6. 능력 추정
            mth <- o$thetaMethod
            if (st != "bifactor" && nd > 3) mth <- "MAP"     # 4차원 이상의 수치 적분은 부정확하므로
            sc <- if (st == "bifactor" && mth == "EAP") private$.eapBi(main, X, L) else suppressMessages(suppressWarnings(
                if (st == "efa") mirt::fscores(main, rotate = o$rotate, method = mth, full.scores.SE = TRUE, verbose = FALSE)
                else mirt::fscores(main, method = mth, full.scores.SE = TRUE)))
            TH <- sc[, seq_len(nd), drop = FALSE]; SE <- sc[, nd + seq_len(nd), drop = FALSE]
            for (h in seq_len(nd)) {
                v <- stats::var(TH[, h]); e <- mean(SE[, h]^2)
                r$theta$addRow(rowKey = h, values = list(dim = dn[h], n = nrow(TH), mean = mean(TH[, h]), sd = sqrt(v), min = min(TH[, h]), max = max(TH[, h]), mse = mean(SE[, h]), rel = v / (v + e)))
            }
            r$theta$setTitle(paste0("능력 추정값(", mth, ") 요약 — ", nm))
            r$theta$setNote("n", paste0(if (st == "bifactor") "특수 차원의 θ는 일반 차원으로 설명되고 남은 부분이므로 신뢰도가 낮은 것이 보통이다."
                else "여러 차원을 함께 추정하므로 상관이 높은 차원끼리는 서로의 정보를 빌려 쓴다.", if (mth != o$thetaMethod) " 차원이 넷 이상이어서 MAP으로 추정했다." else ""))
            for (w in c("thetaOut", "seOut")) if (isTRUE(o[[w]]) && r[[w]]$isNotFilled()) {
                Y <- if (w == "thetaOut") TH else SE
                ks <- paste0("d", seq_len(nd))
                r[[w]]$set(keys = ks, titles = paste0(if (w == "thetaOut") "θ_" else "SE_", dn), descriptions = rep("EduMeasure 다차원 IRT", nd), measureTypes = rep("continuous", nd))
                r[[w]]$setRowNums(rn)
                for (h in seq_len(nd)) r[[w]]$setValues(key = ks[h], Y[, h])
            }

            # 7. 그래프
            if (nd < 2) return()
            gr <- seq(-3, 3, length.out = 41)
            pair <- function(i = NULL) {
                if (is.null(i)) return(c(1, 2))
                w <- which(vapply(seq_len(nd), function(k) free(i, k), TRUE))
                if (length(w) >= 2) w[1:2] else sort(c(w, setdiff(seq_len(nd), w)[1]))
            }
            grid <- function(pp) { T <- matrix(0, length(gr)^2, nd); e <- expand.grid(gr, gr); T[, pp[1]] <- e[, 1]; T[, pp[2]] <- e[, 2]; T }
            # 45° 방향 정보: 방향 벡터 u로 투영한 로짓의 정보
            exlab <- paste0("Dimension ", seq_len(nd))
            Irot <- NULL
            prob <- function(i, T) {
                if (st == "efa") {   # 회전한 축에서 직접 계산(2PL·GRM·GPCM 등은 원래 축으로 되돌려 계산)
                    if (is.null(Irot)) { A0 <- as.matrix(mirt::coef(main, rotate = "none", simplify = TRUE, verbose = FALSE)$items)[, an, drop = FALSE]
                        Irot <<- t(solve(crossprod(A0), crossprod(A0, I[, an, drop = FALSE]))) }
                    T <- T %*% Irot
                }
                mirt::probtrace(mirt::extract.item(main, i), T)
            }
            infodir <- function(i, T, pp) {   # 수치 미분: Σ (dP)²/P, 45° 방향
                h <- 1e-3; U <- matrix(0, 1, nd); U[pp] <- 1 / sqrt(2)
                P <- prob(i, T); D <- (prob(i, T + rep(h * U, each = nrow(T))) - prob(i, T - rep(h * U, each = nrow(T)))) / (2 * h)
                rowSums(D^2 / pmax(P, 1e-12))
            }
            esc <- function(i, T) { cats <- sort(unique(stats::na.omit(X[[i]]))); as.vector(prob(i, T) %*% (if (bin[i]) c(0, 1) else cats)) }
            oth <- if (nd > 2) "Other dimensions = 0" else NULL
            for (v in o$plotItems) {
                i <- match(v, items)
                if (is.na(i)) next
                pp <- pair(i); T <- grid(pp)
                sta <- function(z, what) list(z = z, gr = gr, x = exlab[pp[1]], y = exlab[pp[2]], what = what, sub = oth)
                y <- if (o$plotSurf || o$plotCont) esc(i, T)
                wh <- if (bin[i]) "Probability" else "Expected score"
                if (o$plotSurf) r$surf$get(key = v)$setState(sta(y, wh))
                if (o$plotCont) r$cont$get(key = v)$setState(sta(y, wh))
                if (o$plotInfo) r$iinfo$get(key = v)$setState(sta(infodir(i, T, pp), "Information"))
            }
            if (o$plotTinfo || o$plotTse || o$plotTscore) {
                pp <- pair(); T <- grid(pp)
                sta <- function(z, what) list(z = z, gr = gr, x = exlab[pp[1]], y = exlab[pp[2]], what = what, sub = oth)
                if (o$plotTinfo || o$plotTse) {
                    inf <- Reduce(`+`, lapply(seq_along(items), infodir, T = T, pp = pp))
                    r$tinfo$setState(sta(inf, "Information")); r$tse$setState(sta(1 / sqrt(inf), "SE"))
                }
                if (o$plotTscore) r$tscore$setState(sta(Reduce(`+`, lapply(seq_along(items), esc, T = T)), "Expected total"))
            }
            if (isTRUE(o$plotVec) && !any(it == "PC2PL")) {
                A <- I[, an[1:2], drop = FALSE]; A[is.na(A)] <- 0
                md <- sqrt(rowSums(A^2)); d0 <- rowMeans(I[, dc, drop = FALSE], na.rm = TRUE)
                u <- A / md; b <- -d0 / md
                r$vec$setState(list(d = data.frame(item = items, x0 = b * u[, 1], y0 = b * u[, 2], x1 = (b + md) * u[, 1], y1 = (b + md) * u[, 2]), x = exlab[1], y = exlab[2]))
            }
        },

        .plotSurf = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            k <- seq(1, length(s$gr), 2); Z <- matrix(s$z, length(s$gr))[k, k]
            op <- graphics::par(mar = c(1, 1, 1, 1)); on.exit(graphics::par(op))
            graphics::persp(s$gr[k], s$gr[k], Z, theta = -35, phi = 25, expand = .7, ticktype = "detailed", nticks = 4, col = "grey90", border = "grey35",
                xlab = s$x, ylab = s$y, zlab = s$what, zlim = if (s$what == "Probability") c(0, 1) else range(Z), cex.axis = .7, cex.lab = .9)
            TRUE
        },

        .plotCont = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- expand.grid(x = s$gr, y = s$gr); d$z <- s$z
            br <- if (s$what == "Probability") seq(0, 1, .1) else unique(pretty(range(d$z), 9))
            p <- ggplot2::ggplot(d, ggplot2::aes(x, y, z = z)) + ggplot2::geom_contour_filled(breaks = br) +
                ggplot2::geom_contour(breaks = br, colour = "grey25", linewidth = .3) +
                ggplot2::coord_equal() + ggplot2::labs(x = s$x, y = s$y, subtitle = s$sub) + ggtheme +
                ggplot2::scale_fill_manual(values = grDevices::grey.colors(length(br) - 1, start = 1, end = .3), drop = FALSE, name = s$what)
            print(p)
            TRUE
        },

        .plotVec = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d; lim <- max(2, abs(unlist(d[, 2:5])))
            # 이름표가 겹치면 위로 조금씩 옮긴다
            w <- .22 * lim; h <- .055 * lim; d <- d[order(d$y1, d$x1), ]; d$ly <- d$y1 + .03 * lim; d$lx <- d$x1 + .02 * lim
            for (i in seq_len(nrow(d))[-1]) for (r in 1:40) {
                z <- seq_len(i - 1); hit <- abs(d$lx[z] - d$lx[i]) < w & abs(d$ly[z] - d$ly[i]) < h
                if (!any(hit)) break
                d$ly[i] <- max(d$ly[z][hit]) + h
            }
            p <- ggplot2::ggplot(d) + ggplot2::geom_hline(yintercept = 0, colour = "grey70") + ggplot2::geom_vline(xintercept = 0, colour = "grey70") +
                ggplot2::geom_segment(ggplot2::aes(x = x0, y = y0, xend = x1, yend = y1), arrow = grid::arrow(length = grid::unit(.18, "cm"))) +
                ggplot2::geom_text(ggplot2::aes(x = lx, y = ly, label = item), size = 2.7, hjust = 0, vjust = 0) +
                ggplot2::coord_equal(xlim = c(-lim, lim) * 1.1, ylim = c(-lim, lim) * 1.1) + ggplot2::labs(x = s$x, y = s$y) + ggtheme
            print(p)
            TRUE
        }
    )
)
