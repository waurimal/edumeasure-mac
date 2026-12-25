# 일반화가능도이론 도우미 (1.3.0): 국면 1~3개, 교차·내재, 무선·고정 설계를 하나의 규칙으로 다룬다.
# 효과 = 서로 내재 관계가 아닌 요인들의 묶음 S. 효과의 첨자 집합 A = S + S가 내재된 요인들.
.gtDesign <- function(keys, nest) {
    clo <- function(k, seen = character()) {
        if (k %in% seen) return(seen)
        out <- c(seen, k); for (z in nest[[k]]) out <- union(out, clo(z, out)); out
    }
    cl <- lapply(setNames(keys, keys), function(k) keys[keys %in% clo(k)])
    for (k in keys) for (z in setdiff(cl[[k]], k)) if (k %in% cl[[z]]) return(NULL)   # 서로 내재(순환)
    eff <- list()
    for (m in seq_along(keys)) for (S in utils::combn(keys, m, simplify = FALSE))
        if (!any(vapply(S, function(s) any(setdiff(S, s) %in% cl[[s]]), TRUE)))
            eff[[length(eff) + 1]] <- keys[keys %in% unlist(cl[S])]
    list(keys = keys, cl = cl, eff = eff)
}
# 첨자 집합 A의 이름: 교차는 "p × r", 내재는 "r:p", "(r × t):p"
.gtLabel <- function(A, cl, sym) {
    inner <- A[!vapply(A, function(a) any(vapply(setdiff(A, a), function(b) a %in% cl[[b]], TRUE)), TRUE)]
    outer <- setdiff(A, inner)
    j <- function(x) if (length(x) > 1) paste0("(", paste(sym[x], collapse = " × "), ")") else unname(sym[x])
    if (length(outer)) paste0(j(inner), ":", j(outer)) else paste(sym[inner], collapse = " × ")
}
.gtDesignLabel <- function(ds, sym) {
    leaf <- ds$keys[!vapply(ds$keys, function(a) any(vapply(setdiff(ds$keys, a), function(b) a %in% ds$cl[[b]], TRUE)), TRUE)]
    out <- vapply(leaf, function(k) paste(setdiff(ds$cl[[k]], k), collapse = ""), "")
    parts <- vapply(unique(out), function(u) { L <- leaf[out == u]; .gtLabel(.gtIn(ds$keys, unlist(ds$cl[L])), ds$cl, sym) }, "")
    if (length(parts) > 1) parts <- ifelse(grepl(":", parts), paste0("(", parts, ")"), parts)
    paste(parts, collapse = " × ")
}
.gtIn <- function(keys, x) keys[keys %in% x]
# D 연구 한 조건. v: 효과별 분산성분, n: 국면별 수준 수, fixed: 고정 국면
.gtD <- function(ds, v, n, fixed = character()) {
    div <- vapply(ds$eff, function(A) prod(n[setdiff(A, "p")]), 1)   # 국면이 없으면 prod() = 1
    role <- vapply(ds$eff, function(A) {
        f <- setdiff(A, "p")
        if (all(f %in% fixed)) { if ("p" %in% A) "u" else "x" } else if ("p" %in% A) "rel" else "abs" }, "")
    x <- v / div
    u <- sum(x[role == "u"]); rel <- sum(x[role == "rel"]); ab <- rel + sum(x[role == "abs"])
    list(div = div, role = role, x = x, u = u, rel = rel, abs = ab, g = u / (u + rel), phi = u / (u + ab))
}
# "1:5", "3-8", "10, 20, 30", "10:60:10" → 정수 벡터 (잘못 쓰면 NULL)
.gtLevels <- function(s) {
    s <- gsub("[~\u223c\uff5e\u2013-]", ":", trimws(paste0(s, "")))
    tk <- strsplit(gsub("\\s*:\\s*", ":", s), "[,;[:space:]]+")[[1]]; tk <- tk[nzchar(tk)]
    if (!length(tk) || !all(grepl("^[0-9]{1,4}(:[0-9]{1,4}){0,2}$", tk))) return(NULL)
    out <- unlist(lapply(strsplit(tk, ":"), function(z) { z <- as.integer(z)
        if (length(z) == 1) z else if (length(z) == 3 && z[3] < 1) NA else seq(min(z[1:2]), max(z[1:2]), by = if (length(z) == 3) z[3] else 1L) }))
    if (anyNA(out) || any(out < 1)) return(NULL)
    sort(unique(as.integer(out)))
}

gstudyClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "gstudyClass",
    inherit = gstudyBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_gstudy(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .init = function() { .apaVis(self); self$results$vcFixed$setVisible(any(self$options$fixed1, self$options$fixed2 && !is.null(self$options$facet2), self$options$fixed3 && !is.null(self$options$facet3))) },

        .run0 = function()
        {
            o <- self$options; R <- self$results
            if (is.null(o$person) || is.null(o$facet1) || is.null(o$score)) return()
            if (is.null(o$facet2) && !is.null(o$facet3)) stop("국면 3을 쓰려면 국면 2를 먼저 넣으세요.")
            fk <- c("f1", "f2", "f3"); fv <- list(f1 = o$facet1, f2 = o$facet2, f3 = o$facet3)
            fk <- fk[!vapply(fv, is.null, TRUE)]; keys <- c("p", fk)
            var <- c(p = o$person, unlist(fv[fk])); ko <- c(p = "측정 대상", f1 = "국면 1", f2 = "국면 2", f3 = "국면 3")
            if (anyDuplicated(c(var, o$score))) stop("같은 변수를 두 곳에 넣을 수 없습니다.")

            # 구조(내재)와 고정 국면
            nest <- list(p = character())
            for (k in fk) {
                s <- o[[paste0("struct", substr(k, 2, 2))]]
                nest[[k]] <- switch(s, crossed = character(), p = "p", f1 = "f1", f2 = "f2", f3 = "f3", pf1 = c("p", "f1"), pf2 = c("p", "f2"), pf3 = c("p", "f3"), character())
                bad <- setdiff(nest[[k]], keys)
                if (length(bad)) stop(ko[[k]], "의 구조에서 고른 ", ko[[bad[1]]], "에 변수가 없습니다.")
                if (k %in% nest[[k]]) stop(ko[[k]], "이 자기 자신에 내재될 수는 없습니다.")
            }
            ds <- .gtDesign(keys, nest)
            if (is.null(ds)) stop("국면들이 서로 내재되어 있습니다. 구조를 다시 정하세요.")
            fixed <- fk[vapply(fk, function(k) isTRUE(o[[paste0("fixed", substr(k, 2, 2))]]), TRUE)]
            if (length(fixed) == length(fk)) stop("국면을 모두 고정하면 일반화할 국면이 없습니다. 하나 이상은 무선으로 두세요.")
            for (k in fixed) if (length(setdiff(ds$cl[[k]], c(k, fixed)))) stop(ko[[k]], ": 측정 대상이나 무선 국면에 내재된 국면은 고정할 수 없습니다.")

            # 기호: 변수 이름의 첫 글자(겹치면 r, t, o …)
            sym <- c(p = "p"); pool <- c("r", "t", "o", "i", "j", "k")
            for (k in fk) { z <- tolower(substr(var[[k]], 1, 1)); if (!grepl("^[a-z]$", z) || z %in% c(sym, "e")) z <- setdiff(pool, sym)[1]; sym[k] <- z }

            # 자료
            d <- self$data; df <- data.frame(y = .num(d[[o$score]]))
            for (k in keys) df[[k]] <- as.character(d[[var[[k]]]])
            df <- df[stats::complete.cases(df), , drop = FALSE]
            if (nrow(df) < 3) stop("분석할 점수가 부족합니다.")
            cell <- do.call(paste, c(df[keys], sep = "\r")); dup <- anyDuplicated(cell) > 0
            if (dup) { m <- tapply(df$y, cell, mean); df <- df[!duplicated(cell), ]; df$y <- as.numeric(m[do.call(paste, c(df[keys], sep = "\r"))]) }
            id <- function(A) do.call(paste, c(df[A], sep = "\r"))
            one <- function(a, b) { t <- unique(data.frame(a = df[[a]], b = df[[b]])); !anyDuplicated(t$a) }   # a의 수준마다 b가 하나뿐인가
            for (i in seq_along(keys)[-1]) for (j in seq_len(i - 1)) {
                a <- keys[i]; b <- keys[j]
                if (a %in% ds$cl[[b]] || b %in% ds$cl[[a]]) next
                if (length(unique(df[[a]])) < 2 || length(unique(df[[b]])) < 2) next
                if (one(a, b)) stop(ko[[a]], "(", var[[a]], ")의 수준마다 ", ko[[b]], "(", var[[b]], ")이 하나뿐입니다. 교차 설계가 아니므로 ", ko[[a]], "의 구조를 ‘", ko[[b]], "에 내재’로 바꾸세요.")
                if (one(b, a)) stop(if (b == "p") paste0("측정 대상마다 ", ko[[a]], "(", var[[a]], ")의 수준이 하나뿐입니다. 측정 대상이 국면에 내재된 자료에서는 대상의 분산과 국면의 영향을 나눌 수 없어 분석할 수 없습니다.")
                    else paste0(ko[[b]], "(", var[[b]], ")의 수준마다 ", ko[[a]], "(", var[[a]], ")이 하나뿐입니다. ", ko[[b]], "의 구조를 ‘", ko[[a]], "에 내재’로 바꾸세요."))
            }
            np <- length(unique(df$p)); if (np < 2) stop("측정 대상이 2개 이상이어야 합니다.")
            n <- numeric(); bal <- TRUE
            for (k in fk) {
                up <- setdiff(ds$cl[[k]], k); g <- unique(data.frame(u = if (length(up)) id(up) else "", k = df[[k]]))
                c0 <- as.numeric(table(g$u)); n[k] <- 1 / mean(1 / c0); if (length(unique(c0)) > 1) bal <- FALSE
                if (max(c0) < 2) stop(ko[[k]], "(", var[[k]], ")의 수준이 ", if (length(up)) paste0(paste(ko[up], collapse = "·"), "마다 ") else "", "2개 이상이어야 합니다.")
            }
            if (nrow(df) != round(np * prod(n))) bal <- FALSE

            # G 연구: REML 분산성분
            full <- vapply(ds$eff, function(A) setequal(A, keys), TRUE); q <- length(ds$eff)
            dat <- data.frame(y = df$y); rhs <- character()
            for (i in which(!full)) { nm <- paste0("g", i); dat[[nm]] <- factor(id(ds$eff[[i]])); rhs <- c(rhs, paste0("(1 | ", nm, ")")) }
            m <- tryCatch(suppressMessages(suppressWarnings(lme4::lmer(stats::as.formula(paste("y ~ 1 +", paste(rhs, collapse = " + "))), data = dat, REML = TRUE,
                control = lme4::lmerControl(calc.derivs = FALSE)))), error = function(e) NULL)
            if (is.null(m)) stop("이 구조로는 분산성분을 추정할 수 없습니다. 국면의 구조(교차·내재)와 자료에 빠진 조합이 많은지 확인하세요.")
            vc <- as.data.frame(lme4::VarCorr(m)); v <- numeric(q)
            v[!full] <- pmax(vc$vcov[match(paste0("g", which(!full)), vc$grp)], 0); v[full] <- vc$vcov[vc$grp == "Residual"]
            key <- vapply(ds$eff, paste, "", collapse = "_")
            lab <- vapply(ds$eff, .gtLabel, "", cl = ds$cl, sym = sym)
            main <- vapply(ds$eff, function(A) { k <- A[!vapply(A, function(a) any(vapply(setdiff(A, a), function(b) a %in% ds$cl[[b]], TRUE)), TRUE)]; if (length(k) == 1) k else "" }, "")
            for (i in seq_len(q)) if (nzchar(main[i])) lab[i] <- paste0(var[[main[i]]], " (", lab[i], ")")
            lab[full] <- paste0(lab[full], ", 잔차")
            dl <- .gtDesignLabel(ds, sym)

            tb <- R$design
            tb$addRow(rowKey = "p", values = list(role = "측정 대상", name = var[["p"]], sym = "p", kind = "", struct = "", n = np))
            for (k in fk) { up <- setdiff(ds$cl[[k]], k)
                tb$addRow(rowKey = k, values = list(role = ko[[k]], name = var[[k]], sym = sym[[k]], kind = if (k %in% fixed) "고정" else "무선",
                    struct = if (length(up)) paste0(paste(sym[up], collapse = " × "), "에 내재") else "교차", n = round(n[[k]]))) }
            tb$setNote("d", paste0("설계: ", dl, if (length(fixed)) paste0(" (", paste(sym[fixed], collapse = ", "), " 고정)") else "", ". 점수 ", nrow(df), "개."))
            if (any(lengths(ds$cl) > 1)) tb$setNote("n", "내재된 국면의 수준 수는 그것을 품은 단위 하나마다의 수이다.")

            tab <- R$vc
            for (i in seq_len(q)) tab$addRow(rowKey = key[i], values = list(source = lab[i], var = v[i], sd = sqrt(v[i]), pct = 100 * v[i] / sum(v)))
            if (!bal) tab$setNote("bal", paste0("불균형 자료입니다. 분산성분은 REML 추정값이며, 균형 설계를 가정한 계수와 D 연구 결과는 근사값입니다. 계산에 쓴 수준 수(조화평균): ", paste0(var[fk], " ", .gtN(n[fk]), collapse = ", "), "."))
            if (dup) tab$setNote("dup", "같은 조건의 점수가 둘 이상 있어 평균으로 합쳤습니다. 넣지 않은 국면이 있는지 확인하세요.")
            tab$setNote("note", "점수 하나를 기준으로 모든 효과를 무선으로 본 REML 추정값(음수는 0으로 처리).")
            if (any(v == 0)) tab$setNote("zero", paste0("0으로 추정된 분산성분: ", paste(lab[v == 0], collapse = ", "), "."))

            # 고정 국면에 걸쳐 평균 낸 분산성분
            R$vcFixed$setVisible(length(fixed) > 0)
            if (length(fixed)) {
                w <- v / vapply(ds$eff, function(A) prod(n[intersect(A, fixed)]), 1)
                rest <- lapply(ds$eff, function(A) setdiff(A, fixed)); rk <- vapply(rest, paste, "", collapse = "_")
                uk <- unique(rk[rk != ""]); s <- vapply(uk, function(z) sum(w[rk == z]), 1)
                for (z in uk) { A <- rest[[match(z, rk)]]; l <- .gtLabel(A, ds$cl, sym)
                    if (length(A) == 1) l <- paste0(var[[A]], " (", l, ")"); if (setequal(A, setdiff(keys, fixed))) l <- paste0(l, ", 잔차")
                    R$vcFixed$addRow(rowKey = z, values = list(source = l, var = s[[z]], pct = 100 * s[[z]] / sum(s))) }
                R$vcFixed$setNote("f", paste0("고정 국면 ", paste0(var[fixed], "(", n[fixed], "수준)", collapse = ", "), "의 평균 점수를 기준으로 한 값이다. 측정 대상 × 고정 국면의 분산은 측정 대상의 분산에 들어간다."))
            }

            # 계수: 현재 자료, 지정한 조건
            put <- function(name, nn) { z <- .gtD(ds, v, nn, fixed); r <- list(cond = name, np = np, n1 = round(nn[["f1"]]), relErr = z$rel, absErr = z$abs, g = z$g, phi = z$phi)
                if ("f2" %in% fk) r$n2 <- round(nn[["f2"]]); if ("f3" %in% fk) r$n3 <- round(nn[["f3"]]); R$coef$addRow(rowKey = name, values = r) }
            put("현재 자료", n); sel <- n; selName <- "현재 자료"
            if (nzchar(trimws(paste0(o$cond, "")))) {
                z <- suppressWarnings(as.integer(strsplit(trimws(o$cond), "[,;[:space:]]+")[[1]]))
                if (length(z) != length(fk) || anyNA(z) || any(z < 1)) stop("‘지정 조건’에는 국면 순서대로 수준 수를 ", length(fk), "개 쓰세요(예: ", paste(rep(c("2", "5", "2"), length.out = length(fk)), collapse = ", "), ").")
                sel <- setNames(as.numeric(z), fk)
                if (length(fixed) && any(sel[fixed] != n[fixed])) { sel[fixed] <- n[fixed]; R$coef$setNote("fix", "고정 국면의 수준 수는 자료의 수로 두었다.") }
                put("지정 조건", sel); selName <- "지정 조건"
            }
            if (isTRUE(o$detail)) {
                z <- .gtD(ds, v, sel, fixed)
                for (i in seq_len(q)) R$detail$addRow(rowKey = key[i], values = list(source = lab[i], var = v[i], div = round(z$div[i]), ratio = z$x[i],
                    use = switch(z$role[i], u = "전집점수", rel = "상대오차·절대오차", abs = "절대오차", x = "포함하지 않음(고정)")))
                R$detail$setNote("c", paste0(selName, "(", paste0(var[fk], " ", .gtN(sel[fk]), collapse = ", "), "): 전집점수 분산 ", .fmt(z$u, 3), ", 상대오차 분산 ", .fmt(z$rel, 3), ", 절대오차 분산 ", .fmt(z$abs, 3), "."))
            }

            # D 연구
            lv <- list()
            for (k in c("f1", "f2", "f3")) lv[[k]] <- if (!(k %in% fk)) 1 else if (k %in% fixed) n[[k]] else {
                z <- .gtLevels(o[[paste0("lev", substr(k, 2, 2))]])
                if (is.null(z)) stop(ko[[k]], " 수준 수는 1:5, 3-8, 10, 20, 30처럼 쓰세요.")
                if (length(z) > 60) stop(ko[[k]], " 수준 수가 너무 많습니다(60개까지).")
                z }
            if (length(lv$f2) > 20) stop("국면 2 수준 수는 표의 열이 되므로 20개까지 쓸 수 있습니다. 많이 바꾸어 볼 국면을 국면 1에 넣으세요.")
            if (length(lv$f3) > 10) stop("국면 3 수준 수는 10개까지 쓸 수 있습니다.")
            grid <- expand.grid(n1 = lv$f1, n2 = lv$f2, n3 = lv$f3)
            res <- t(vapply(seq_len(nrow(grid)), function(i) { z <- .gtD(ds, v, c(f1 = grid$n1[i], f2 = grid$n2[i], f3 = grid$n3[i])[fk], fixed); c(z$g, z$phi) }, c(0, 0)))
            grid$g <- res[, 1]; grid$phi <- res[, 2]
            two <- "f2" %in% fk
            for (nm in c("dg", "dphi")) {
                t2 <- R[[nm]]
                for (j in lv$f2) t2$addColumn(name = paste0("c", .gtN(j)), title = if (two) .gtN(j) else "계수", type = "number", format = "zto", superTitle = if (two) "국면 2 수준 수" else NULL)
                for (h in lv$f3) for (i in lv$f1) {
                    vals <- list(n1 = round(i)); if ("f3" %in% fk) vals$n3 <- round(h)
                    for (j in lv$f2) vals[[paste0("c", .gtN(j))]] <- grid[[if (nm == "dg") "g" else "phi"]][grid$n1 == i & grid$n2 == j & grid$n3 == h]
                    t2$addRow(rowKey = paste(h, i), values = vals)
                }
                if (length(fixed)) t2$setNote("fix", paste0("고정 국면(", paste(ko[fixed], collapse = "·"), ")의 수준 수는 자료의 수로 두었다."))
            }
            ct <- o$coefType; cn <- if (ct == "phi") "Φ계수" else "G계수"
            grid$obs <- grid$n1 * grid$n2 * grid$n3; ok <- grid[grid[[ct]] >= o$target, ]; mt <- R$meets
            if (nrow(ok) == 0) mt$setNote("none", paste0("주어진 범위에서 ", cn, " ", o$target, " 이상인 조건이 없습니다."))
            else {
                ok <- ok[order(ok$obs, -ok[[ct]]), ]; ok <- ok[seq_len(min(5, nrow(ok))), ]
                for (i in seq_len(nrow(ok))) { r <- list(n1 = round(ok$n1[i]), obs = round(ok$obs[i]), g = ok$g[i], phi = ok$phi[i])
                    if (two) r$n2 <- round(ok$n2[i]); if ("f3" %in% fk) r$n3 <- round(ok$n3[i]); mt$addRow(rowKey = i, values = r) }
                mt$setNote("n", paste0(cn, " 기준을 넘는 조건 가운데 1인당 관찰 수(국면 수준 수의 곱)가 적은 순서로 최대 5개."))
            }
            nmPlot <- setNames(ifelse(grepl("^[ -~]+$", var[fk]), var[fk], paste("Facet", substr(fk, 2, 2))), fk)
            R$plot$setState(list(grid = grid, nm = nmPlot, target = o$target, ct = ct))

            # 원자료 살펴보기
            if (isTRUE(o$means)) {
                sk <- character(); cnt <- 0
                for (k in fk) {
                    up <- setdiff(ds$cl[[k]], k); if ("p" %in% up) { sk <- c(sk, ko[[k]]); next }
                    lvl <- unique(df[c(up, k)]); num <- suppressWarnings(lapply(lvl, function(x) if (anyNA(as.numeric(x))) x else as.numeric(x)))
                    lvl <- lvl[do.call(order, unname(num)), , drop = FALSE]; kk <- id(c(up, k)); lk <- do.call(paste, c(lvl, sep = "\r"))
                    for (i in seq_along(lk)) { if (cnt >= 200) break; cnt <- cnt + 1; y <- df$y[kk == lk[i]]
                        R$means$addRow(rowKey = paste(k, i), values = list(facet = var[[k]], level = paste(unlist(lvl[i, ]), collapse = " / "), mean = mean(y), sd = stats::sd(y), n = length(y))) }
                }
                if (length(sk)) R$means$setNote("p", paste0(paste(sk, collapse = "·"), ": 측정 대상에 내재되어 있어 뺐다."))
                if (cnt >= 200) R$means$setNote("m", "처음 200개 수준만 실었다.")
            }
            if (isTRUE(o$histP)) R$hist$setState(as.numeric(tapply(df$y, df$p, mean)))
        },

        .plotHist = function(image, ggtheme, theme, ...) {
            x <- image$state; if (is.null(x)) return(FALSE)
            print(ggplot2::ggplot(data.frame(x = x), ggplot2::aes(x = x)) + ggplot2::geom_histogram(bins = max(5, min(15, length(unique(x)))), fill = "grey60", colour = "white") +
                ggplot2::labs(x = "Mean score of each object of measurement", y = "Count") + ggtheme)
            TRUE
        },
        .plot = function (image, ggtheme, theme, ...)
        {
            s <- image$state
            if (is.null(s)) return(FALSE)
            g <- s$grid; g$y <- g[[s$ct]]
            k <- c("n1", "n2", "n3")[seq_along(s$nm)]
            vary <- k[vapply(k, function(z) length(unique(g[[z]])) > 1, TRUE)]; if (!length(vary)) vary <- "n1"
            nm <- function(z) unname(s$nm[[match(z, k)]])
            g$x <- g[[vary[1]]]
            if (length(vary) > 1) {
                g$l <- factor(g[[vary[2]]]); L <- nlevels(g$l); lt <- paste0(nm(vary[2]), " (n)")
                p <- ggplot2::ggplot(g, ggplot2::aes(x = x, y = y, linetype = l, shape = l)) + ggplot2::labs(linetype = lt, shape = lt) +
                    ggplot2::scale_linetype_manual(values = rep(1:6, length.out = L)) + ggplot2::scale_shape_manual(values = rep(c(16, 17, 15, 3, 7, 8, 1, 2, 0, 4), length.out = L))
            } else p <- ggplot2::ggplot(g, ggplot2::aes(x = x, y = y))
            if (length(vary) > 2) { g$h <- factor(paste0(nm(vary[3]), " = ", g[[vary[3]]]), levels = paste0(nm(vary[3]), " = ", sort(unique(g[[vary[3]]])))); p$data <- g; p <- p + ggplot2::facet_wrap(~h) }
            xb <- sort(unique(g$x)); if (length(xb) > 12) xb <- ggplot2::waiver()
            p <- p + ggplot2::geom_line() + ggplot2::geom_point(size = 2) + ggplot2::geom_hline(yintercept = s$target, linetype = "dotted", colour = "grey40") +
                ggplot2::scale_x_continuous(breaks = xb) + ggplot2::coord_cartesian(ylim = c(0, 1)) +
                ggplot2::labs(x = paste0(nm(vary[1]), " (number of levels)"), y = if (s$ct == "phi") "Phi coefficient" else "G coefficient") + ggtheme
            print(p)
            TRUE
        }
    )
)
.gtN <- function(x) ifelse(abs(x - round(x)) < 1e-8, as.character(round(x)), formatC(x, format = "f", digits = 2))
