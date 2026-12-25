irtexplainClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "irtexplainClass",
    inherit = irtexplainBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_irtexplain(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .init = function() .apaVis(self),

        # "제시 = 글,글,그림; 단계 = 1,2,3" → 문항 × 특성
        .design = function(txt, items) {
            ln <- trimws(strsplit(if (is.null(txt)) "" else txt, "[;\n]")[[1]]); ln <- ln[nzchar(ln)]
            out <- list()
            for (l in ln) {
                k <- regexpr("[=:]", l)
                if (k < 2) stop(paste0("문항 특성은 '특성이름 = 값1, 값2, …' 꼴로 씁니다: ", l))
                nm <- trimws(substr(l, 1, k - 1)); v <- strsplit(trimws(substr(l, k + 1, nchar(l))), "[,[:space:]]+")[[1]]; v <- v[nzchar(v)]
                if (length(v) != length(items)) stop(paste0("문항 특성 '", nm, "'의 값이 ", length(v), "개입니다. 문항 수(", length(items), "개)와 같아야 합니다."))
                if (length(unique(v)) < 2) stop(paste0("문항 특성 '", nm, "'의 값이 모든 문항에서 같습니다."))
                out[[nm]] <- v
            }
            out
        },

        # 숫자는 숫자로, 수준이 둘뿐인 숫자·문자는 범주로
        .asVar = function(x) {
            if (is.factor(x)) return(droplevels(factor(as.character(x), levels = levels(x))))
            n <- suppressWarnings(as.numeric(as.character(x)))
            u <- unique(x[!is.na(x)])
            if (anyNA(n[!is.na(x)]) ) return(factor(x, levels = unique(as.character(u))))
            if (length(u) <= 2) return(factor(n))
            n
        },

        .run0 = function() {
            o <- self$options; r <- self$results
            wide <- o$format == "wide"
            if (wide) {
                items <- o$items
                if (length(items) < 3) return()
                X <- .numdf(self$data[, items, drop = FALSE])
                n <- nrow(X); J <- length(items)
                d <- data.frame(y = as.vector(as.matrix(X)), person = rep(rownames(self$data), J), item = rep(items, each = n), stringsAsFactors = FALSE)
                des <- private$.design(o$design, items)
                pn <- names(des); P <- lapply(des, function(v) private$.asVar(v)[match(d$item, items)])
                cn <- o$covs; C <- lapply(cn, function(v) private$.asVar(self$data[[v]])[rep(seq_len(n), J)])
            } else {
                if (is.null(o$resp) || is.null(o$person) || is.null(o$item)) return()
                d <- data.frame(y = .num(self$data[[o$resp]]), person = as.character(self$data[[o$person]]), item = as.character(self$data[[o$item]]), stringsAsFactors = FALSE)
                pn <- o$iprops; P <- lapply(pn, function(v) private$.asVar(self$data[[v]]))
                cn <- o$covs; C <- lapply(cn, function(v) private$.asVar(self$data[[v]]))
                u <- unique(d$item); un <- suppressWarnings(as.numeric(u)); items <- if (anyNA(un)) u else u[order(un)]
            }
            if (any(!(d$y %in% c(0, 1, NA)))) stop("설명적 IRT는 0/1 응답 자료에만 쓸 수 있습니다. 다분 문항은 0/1로 바꾸거나 다른 IRT 분석을 쓰세요.")
            pk <- if (length(pn)) paste0("p", LETTERS[seq_along(pn)]) else character(); ck <- if (length(cn)) paste0("c", LETTERS[seq_along(cn)]) else character()
            for (i in seq_along(pk)) d[[pk[i]]] <- P[[i]]
            for (i in seq_along(ck)) d[[ck[i]]] <- C[[i]]
            miss <- !stats::complete.cases(d); d <- d[!miss, , drop = FALSE]
            for (i in c(pk, ck)) if (is.factor(d[[i]])) d[[i]] <- droplevels(d[[i]])
            one <- c(pk, ck)[vapply(c(pk, ck), function(i) length(unique(d[[i]])) < 2, TRUE)]
            if (length(one)) stop(paste0("값이 한 가지뿐인 특성은 쓸 수 없습니다: ", paste(c(pn, cn)[match(one, c(pk, ck))], collapse = ", ")))
            pv <- tapply(d$y, factor(d$item, levels = items), mean)
            if (any(pv %in% c(0, 1))) stop(paste0("모두 맞히거나 모두 틀린 문항은 난이도를 추정할 수 없습니다. 빼고 다시 실행하세요: ", paste(items[pv %in% c(0, 1)], collapse = ", ")))
            for (i in pk) if (any(tapply(as.character(d[[i]]), d$item, function(x) length(unique(x))) > 1)) stop(paste0("'", pn[match(i, pk)], "'의 값이 같은 문항 안에서 달라집니다. 문항 특성에는 문항마다 값이 하나여야 합니다."))
            # 연속형 특성은 추정이 빠르고 안정되도록 평균 0, SD 1로 바꿔 넣고, 결과는 원래 단위 1만큼의 효과로 되돌린다
            sc <- list(); for (i in c(pk, ck)) if (!is.factor(d[[i]])) { sc[[i]] <- c(mean(d[[i]]), stats::sd(d[[i]])); d[[i]] <- (d[[i]] - sc[[i]][1]) / sc[[i]][2] }
            unit <- function(w) prod(vapply(strsplit(w, ":", fixed = TRUE)[[1]], function(z) { k <- substr(z, 1, 2); if (!is.null(sc[[k]])) sc[[k]][2] else 1 }, 1))
            d$item <- factor(d$item, levels = items); d$person <- factor(d$person, levels = unique(d$person))
            lab <- function(x) {   # p1그림, c1여:p1그림 → 특성 이름으로
                vapply(strsplit(x, ":", fixed = TRUE), function(z) paste(vapply(z, function(w) {
                    if (w == "(Intercept)") return("절편")
                    k <- regmatches(w, regexpr("^[pc][A-Z]", w)); if (!length(k)) return(sub("^item", "", w))
                    nm <- c(pn, cn)[match(k, c(pk, ck))]; lv <- substring(w, nchar(k) + 1)
                    if (nzchar(lv)) paste0(nm, " [", lv, " − ", levels(d[[k]])[1], "]") else nm
                }, ""), collapse = " × "), "")
            }

            if (isTRUE(o$longHead)) {
                for (i in seq_along(c(pk, ck))) r$long$addColumn(name = c(pk, ck)[i], title = c(pn, cn)[i], type = "text")
                h <- d[order(as.integer(d$person), as.integer(d$item)), , drop = FALSE]
                for (i in seq_len(min(12, nrow(h)))) r$long$addRow(rowKey = i, values = c(list(person = as.character(h$person[i]), item = as.character(h$item[i]), y = h$y[i]),
                    stats::setNames(lapply(c(pk, ck), function(k) (if (is.null(sc[[k]])) as.character(h[[k]][i]) else as.character(round(h[[k]][i] * sc[[k]][2] + sc[[k]][1], 4)))), c(pk, ck))))
                r$long$setNote("n", paste0("모두 ", format(nrow(d), big.mark = ","), "행(", nlevels(d$person), "명 × ", nlevels(d$item), "문항). 분석은 이 형식으로 바꾼 자료로 한다."))
            }

            ctl <- lme4::glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 1e5))
            warns <- character()
            fit <- function(f, dd = d) {
                w <- FALSE
                m <- try(withCallingHandlers(suppressMessages(lme4::glmer(stats::as.formula(f), data = dd, family = stats::binomial(), control = ctl, nAGQ = if (o$est == "fast") 0 else 1)),
                    warning = function(e) { if (grepl("converge|gradient|Hessian|identif", conditionMessage(e))) w <<- TRUE; invokeRestart("muffleWarning") }), silent = TRUE)
                if (inherits(m, "try-error")) return(NULL)
                attr(m, "warned") <- w; m
            }
            pc <- function(a) paste(a, collapse = " + ")
            fg <- ck[vapply(ck, function(k) is.factor(d[[k]]), TRUE)]
            mods <- list(); bases <- c(); f <- c()
            hasP <- length(pk) > 0; hasC <- length(ck) > 0
            need <- character()
            if ((o$mLltm || o$mLltmE) && !hasP) need <- c(need, "LLTM(문항 특성이 필요)")
            if (o$mLr && !hasC) need <- c(need, "잠재 회귀(피험자 특성이 필요)")
            if (o$mInt && !(hasP && hasC)) need <- c(need, "상호작용(문항 특성과 피험자 특성이 모두 필요)")
            if ((o$mDif || nzchar(trimws(o$difItems)) || o$mLrH) && !length(fg)) need <- c(need, "DIF·집단별 분산(범주형 피험자 특성이 필요)")
            hetero <- o$mLrH && length(fg)
            difI <- trimws(strsplit(o$difItems, "[,;]")[[1]]); difI <- difI[nzchar(difI)]
            badI <- setdiff(difI, items); if (length(badI)) stop(paste0("DIF를 검정할 문항 이름을 찾지 못했습니다: ", paste(badI, collapse = ", ")))
            if (!length(fg)) difI <- character()
            wantDif <- o$mDif && length(fg)
            if (o$mRasch || wantDif || length(difI)) f["Rasch"] <- "y ~ 0 + item + (1 | person)"
            if (hasP && o$mLltm) f["LLTM"] <- paste0("y ~ ", pc(pk), " + (1 | person)")
            if (hasP && o$mLltmE) f["LLTM + 문항 오차"] <- paste0("y ~ ", pc(pk), " + (1 | person) + (1 | item)")
            if (hasC && (o$mLr || wantDif || length(difI) || hetero)) f["잠재 회귀"] <- paste0("y ~ 0 + item + ", pc(ck), " + (1 | person)")
            if (hetero) {
                lv <- levels(d[[fg[1]]]); for (i in seq_along(lv)) d[[paste0("g", i)]] <- as.numeric(d[[fg[1]]] == lv[i])
                f["잠재 회귀 (집단별 분산)"] <- paste0("y ~ 0 + item + ", pc(ck), " + ", pc(paste0("(0 + g", seq_along(lv), " | person)")))
            }
            if (hasP && hasC && o$mInt) {
                f["특성 주효과"] <- paste0("y ~ ", pc(c(pk, ck)), " + (1 | person) + (1 | item)")
                f["특성 상호작용"] <- paste0("y ~ (", pc(pk), ") * (", pc(ck), ") + (1 | person) + (1 | item)")
            }
            g1 <- if (length(fg)) fg[1] else NA
            if (length(difI)) {   # 0/1 지시변수 × 집단(기준 제외)
                lv <- levels(d[[g1]]); tm <- character()
                for (i in seq_along(difI)) for (h in seq_along(lv)[-1]) { nmx <- paste0("dz", i, "_", h); d[[nmx]] <- as.numeric(d$item == difI[i] & d[[g1]] == lv[h]); tm <- c(tm, nmx) }
                f["DIF (지정 문항)"] <- paste0("y ~ 0 + item + ", pc(ck), " + ", pc(tm), " + (1 | person)")
            }
            if (wantDif) f["DIF (모든 문항)"] <- paste0("y ~ 0 + item + item:", g1, if (length(ck) > 1) paste0(" + ", pc(setdiff(ck, g1))) else "", " + (1 | person)")
            if (length(f) == 0) { r$comp$setNote("k", paste0("추정할 모형이 없습니다. ", paste(need, collapse = ", "))); return() }
            st0 <- r$mstate$state      # 출력·그래프 옵션만 바꾸면 다시 추정하지 않는다
            if (!is.null(st0)) mods <- st0
            else { for (k in names(f)) mods[[k]] <- fit(f[[k]]); r$mstate$setState(mods) }
            fail <- setdiff(names(f), names(mods))
            if (length(mods) == 0) stop("모형을 추정하지 못했습니다. 자료 형태와 변수 지정을 확인하세요.")
            base <- c("LLTM" = "Rasch", "LLTM + 문항 오차" = "LLTM", "잠재 회귀" = "Rasch", "잠재 회귀 (집단별 분산)" = "잠재 회귀", "특성 주효과" = "LLTM + 문항 오차", "특성 상호작용" = "특성 주효과", "DIF (지정 문항)" = "잠재 회귀", "DIF (모든 문항)" = "잠재 회귀")
            for (k in names(mods)) {
                m <- mods[[k]]; ll <- as.numeric(stats::logLik(m)); np <- attr(stats::logLik(m), "df")
                row <- list(model = k, npar = np, ll = ll, aic = stats::AIC(m), bic = stats::BIC(m), base = "")
                b <- base[k]
                if (!is.na(b) && !is.null(mods[[b]])) {
                    lb <- as.numeric(stats::logLik(mods[[b]])); nb <- attr(stats::logLik(mods[[b]]), "df")
                    if (np != nb) {
                        chi <- max(0, 2 * abs(ll - lb)); if ((np > nb) != (ll > lb)) chi <- 0
                        p <- stats::pchisq(chi, abs(np - nb), lower.tail = FALSE); if (k == "LLTM + 문항 오차") p <- p / 2
                        row <- c(row[names(row) != "base"], list(base = unname(b), chisq = chi, df = abs(np - nb), p = p))
                    }
                }
                r$comp$addRow(rowKey = k, values = row)
                vc <- as.data.frame(lme4::VarCorr(m))
                for (i in seq_len(nrow(vc))) {
                    gl <- if (grepl("^person", vc$grp[i])) { if (grepl("^g[0-9]", vc$var1[i])) paste0("피험자 (", cn[match(fg[1], ck)], " = ", levels(d[[fg[1]]])[as.integer(sub("g", "", vc$var1[i]))], ")") else "피험자" } else "문항"
                    r$rand$addRow(rowKey = paste(k, i), values = list(model = k, grp = gl, var = vc$vcov[i], sd = vc$sdcor[i]))
                }
            }
            ic <- vapply(mods, stats::AIC, 1); bc <- vapply(mods, stats::BIC, 1)
            r$comp$setNote("b", paste0("AIC 최소: ", names(ic)[which.min(ic)], ", BIC 최소: ", names(bc)[which.min(bc)], "."))
            r$comp$setNote("n", paste0(nlevels(d$person), "명 × ", nlevels(d$item), "문항, 응답 ", format(nrow(d), big.mark = ","), "개", if (any(miss)) paste0("(결측 ", sum(miss), "개 제외)") else "", ". lme4 glmer, 로짓 연결, ", if (o$est == "fast") "nAGQ = 0(빠른 근사)." else "라플라스 근사.",
                if (!is.null(mods[["LLTM"]]) && !is.null(mods[["Rasch"]])) " LLTM은 Rasch 모형보다 단순하므로 유의하면 LLTM이 자료를 덜 잘 설명한다는 뜻이다." else "",
                if (!is.null(mods[["LLTM + 문항 오차"]])) " 문항 오차 분산의 검정은 분산이 0일 때가 경계여서 p를 반으로 나누었다." else ""))
            if (length(need)) r$comp$setNote("k", paste0("추정하지 않은 모형: ", paste(need, collapse = ", "), "."))
            if (length(fail)) r$comp$setNote("f", paste0("추정하지 못한 모형: ", paste(fail, collapse = ", "), "."))
            wn <- names(mods)[vapply(mods, function(m) isTRUE(attr(m, "warned")), TRUE)]
            if (length(wn)) r$comp$setNote("w", paste0("수렴 경고가 나온 모형: ", paste(wn, collapse = ", "), ". 연속형 특성을 표준화하거나 모형을 줄여 다시 확인한다."))

            # Rasch 문항·능력
            mR <- mods[["Rasch"]]
            if (!is.null(mR)) {
                b <- lme4::fixef(mR); s <- sqrt(diag(as.matrix(stats::vcov(mR))))
                for (i in seq_along(items)) r$items$addRow(rowKey = i, values = list(item = items[i], eas = b[[i]], se = s[[i]], dif = -b[[i]], pv = pv[[i]]))
                r$items$setNote("n", "용이도 = 능력이 평균(θ = 0)인 피험자의 정답 로짓, 난이도 = −용이도. θ의 평균을 0으로 둔 척도다.")
                th <- lme4::ranef(mR)$person[levels(d$person), 1]
                r$wright$setState(list(th = th, b = data.frame(item = items, b = -as.numeric(b))))
                if (wide && isTRUE(o$thetaOut) && r$thetaOut$isNotFilled()) { r$thetaOut$setRowNums(levels(d$person)); r$thetaOut$setValues(th) }
            }
            # 고정효과
            key <- 0
            for (k in setdiff(names(mods), c("Rasch", "DIF (모든 문항)"))) {
                s <- summary(mods[[k]])$coefficients; s <- s[!grepl("^item", rownames(s)), , drop = FALSE]
                for (i in seq_len(nrow(s))) { key <- key + 1
                    t <- rownames(s)[i]; s[i, 1:2] <- s[i, 1:2] / unit(t)
                    t <- if (grepl("^dz", t)) { q <- as.integer(strsplit(sub("dz", "", t), "_")[[1]]); paste0("DIF: ", difI[q[1]], " (", levels(d[[g1]])[q[2]], " − ", levels(d[[g1]])[1], ")") } else lab(t)
                    r$fix$addRow(rowKey = key, values = list(model = k, term = t, est = s[i, 1], se = s[i, 2], z = s[i, 3], p = s[i, 4])) }
            }
            if (key == 0) r$fix$setVisible(FALSE)
            nt <- if (length(sc)) "연속형 특성은 평균을 빼고 넣었으며 효과는 원래 단위 1만큼 커질 때의 변화다. " else ""
            nt <- paste0(nt, "양수면 정답 확률이 높아지는(문항이 쉬워지거나 능력이 높아지는) 방향이다. 범주형 특성은 첫 수준과의 차이다.")
            if (!is.null(mods[["잠재 회귀"]]) && !is.null(mR)) {
                v0 <- as.data.frame(lme4::VarCorr(mR))$vcov[1]; v1 <- as.data.frame(lme4::VarCorr(mods[["잠재 회귀"]]))$vcov[1]
                nt <- paste0(nt, " 피험자 특성을 넣어 능력 분산이 ", .fmt(v0), "에서 ", .fmt(v1), "로 줄었다(설명한 비율 ", .fmt(max(0, 1 - v1 / v0)), ").")
            }
            r$fix$setNote("n", nt)
            # 수준별 예측값 (범주형 특성만: 다른 연속형 특성은 평균)
            if (isTRUE(o$cells)) for (k in intersect(names(mods), c("LLTM", "LLTM + 문항 오차", "특성 상호작용"))) {
                m <- mods[[k]]; vs <- if (k == "특성 상호작용") c(pk, ck) else pk
                fc <- vs[vapply(vs, function(v) is.factor(d[[v]]), TRUE)]
                if (!length(fc)) next
                nd <- expand.grid(lapply(d[rev(fc)], levels), stringsAsFactors = FALSE); nd <- nd[, fc, drop = FALSE]
                if (nrow(nd) > 24) next
                for (v in fc) nd[[v]] <- factor(nd[[v]], levels = levels(d[[v]]))
                for (v in setdiff(vs, fc)) nd[[v]] <- 0
                Xm <- stats::model.matrix(stats::delete.response(stats::terms(lme4::nobars(stats::formula(m)))), nd)
                e <- as.vector(Xm %*% lme4::fixef(m)); s <- sqrt(rowSums((Xm %*% as.matrix(stats::vcov(m))) * Xm))
                lb <- apply(nd[, fc, drop = FALSE], 1, paste, collapse = " · ")
                for (i in seq_along(e)) r$cellt$addRow(rowKey = paste(k, i), values = list(model = k, lev = lb[i], est = e[i], se = s[i], pr = stats::plogis(e[i])))
                if (k == "특성 상호작용") {
                    p1 <- fc[fc %in% pk][1]; c1 <- fc[fc %in% ck][1]
                    if (!is.na(p1) && !is.na(c1)) {
                        q <- stats::aggregate(e, list(x = nd[[p1]], g = nd[[c1]]), mean)
                        r$intp$setState(list(d = data.frame(x = as.character(q$x), g = as.character(q$g), y = q[[3]]), lx = levels(d[[p1]]), lg = levels(d[[c1]])))
                    }
                }
            }
            if (r$cellt$rowCount == 0) r$cellt$setVisible(FALSE)
            r$cellt$setNote("n", "능력이 평균인 피험자가 그 수준의 문항을 맞힐 로짓과 확률. 연속형 특성은 평균으로 둔다.")
            # LLTM 산점도
            mL <- if (!is.null(mods[["LLTM"]])) mods[["LLTM"]] else mods[["LLTM + 문항 오차"]]
            if (!is.null(mR) && !is.null(mL)) {
                q <- d[match(items, d$item), , drop = FALSE]
                Xm <- stats::model.matrix(stats::delete.response(stats::terms(lme4::nobars(stats::formula(mL)))), q)
                pb <- -as.vector(Xm %*% lme4::fixef(mL)); rb <- -as.numeric(lme4::fixef(mR))
                r$lltm$setState(list(d = data.frame(item = items, rasch = rb, lltm = pb)))
                r$comp$setNote("r", paste0("Rasch 난이도와 LLTM 예측 난이도의 상관 r = ", .fmt(stats::cor(rb, pb)), "(r² = ", .fmt(stats::cor(rb, pb)^2), ")."))
            }
            # DIF (모든 문항): 문항별 집단 차이 − 평균 차이
            mD <- mods[["DIF (모든 문항)"]]
            if (!is.null(mD)) {
                lv <- levels(d[[g1]]); b <- lme4::fixef(mD); V <- as.matrix(stats::vcov(mD)); J <- length(items); ds <- list()
                for (h in seq_along(lv)[-1]) {
                    w <- match(paste0("item", items, ":", g1, lv[h]), names(b))
                    if (anyNA(w)) next
                    Cn <- diag(J) - 1 / J; e <- as.vector(Cn %*% b[w]); s <- sqrt(diag(Cn %*% V[w, w] %*% t(Cn)))
                    for (i in seq_len(J)) {
                        z <- e[i] / s[i]; p <- 2 * stats::pnorm(-abs(z)); a <- abs(e[i])
                        r$dif$addRow(rowKey = paste(h, i), values = list(item = if (length(lv) > 2) paste0(items[i], " (", lv[h], ")") else items[i], est = e[i], se = s[i], z = z, p = p,
                            judge = if (p >= .05 || a < .43) "A" else if (a < .64) "B" else "C"))
                    }
                    ds[[h]] <- data.frame(item = items, e = e, s = s, g = lv[h])
                }
                r$dif$setNote("n", paste0("용이도 차이 = (", paste(lv[-1], collapse = "·"), " − ", lv[1], ")에서 모든 문항의 평균 차이를 뺀 값. 양수면 능력이 같을 때 ", if (length(lv) == 2) lv[2] else "그 집단", "에 유리하다. 크기: 유의하지 않거나 |차이| < 0.43 A, 0.64 미만 B, 그 이상 C(ETS 기준을 로짓으로 옮긴 값)."))
                r$difp$setState(list(d = do.call(rbind, ds)))
            }
        },

        .plotWright = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            yl <- range(c(s$th, s$b$b)) + c(-.3, .3); h <- graphics::hist(s$th, breaks = 12, plot = FALSE)
            q <- data.frame(y = h$mids, x = -h$counts / max(h$counts)); w <- diff(h$breaks)[1]
            b <- s$b[order(s$b$b), ]; bn <- round((b$b - yl[1]) / (diff(yl) / 32)); b$k <- stats::ave(bn, bn, FUN = seq_along)
            p <- ggplot2::ggplot() + ggplot2::geom_rect(data = q, ggplot2::aes(xmin = x, xmax = 0, ymin = y - w / 2, ymax = y + w / 2), fill = "grey80", colour = "grey40") +
                ggplot2::geom_vline(xintercept = 0) + ggplot2::geom_text(data = b, ggplot2::aes(x = .05 + (k - 1) * .3, y = b, label = item), hjust = 0, size = 3) +
                ggplot2::scale_x_continuous(limits = c(-1.05, max(1.05, .35 + max(b$k) * .3)), breaks = c(-.5, .5), labels = c("Persons", "Items")) +
                ggplot2::coord_cartesian(ylim = yl) + ggplot2::labs(x = NULL, y = "Logit") + ggtheme
            print(p)
            TRUE
        },

        .plotLltm = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            lim <- range(c(s$d$rasch, s$d$lltm)) + c(-.2, .2)
            print(ggplot2::ggplot(s$d, ggplot2::aes(lltm, rasch)) + ggplot2::geom_abline(linetype = "dashed", colour = "grey50") +
                ggplot2::geom_point(size = 2.4, shape = 21, fill = "white") + ggplot2::geom_text(ggplot2::aes(label = item), size = 2.7, hjust = -.2) +
                ggplot2::coord_equal(xlim = lim, ylim = lim) + ggplot2::labs(x = "LLTM predicted difficulty", y = "Rasch difficulty") + ggtheme)
            TRUE
        },

        .plotInt = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d; en <- function(l, p) if (all(grepl("^[ -~]*$", l))) l else paste0(p, seq_along(l))
            d$x <- factor(d$x, levels = s$lx, labels = en(s$lx, "Item level ")); d$g <- factor(d$g, levels = s$lg, labels = en(s$lg, "Group "))
            print(ggplot2::ggplot(d, ggplot2::aes(x, y, group = g, linetype = g, shape = g)) + ggplot2::geom_line(linewidth = .8) + ggplot2::geom_point(size = 3) +
                ggplot2::labs(x = "Item property", y = "Easiness (logit)", linetype = "Group", shape = "Group") + ggtheme)
            TRUE
        },

        .plotDif = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s)) return(FALSE)
            d <- s$d; d$item <- factor(d$item, levels = rev(unique(d$item)))
            p <- ggplot2::ggplot(d, ggplot2::aes(e, item)) + ggplot2::geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
                ggplot2::geom_segment(ggplot2::aes(x = e - 1.96 * s, xend = e + 1.96 * s, yend = item)) + ggplot2::geom_point(size = 2.4) +
                ggplot2::labs(x = "Difference in easiness (logit)", y = NULL) + ggtheme
            if (length(unique(d$g)) > 1) p <- p + ggplot2::facet_wrap(~g)
            print(p)
            TRUE
        }
    )
)
