difanalysisClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "difanalysisClass",
    inherit = difanalysisBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_difanalysis(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .init = function() .apaVis(self),
        .run0 = function() 
        {
            o <- self$options
            if (length(o$items) < 2 || is.null(o$group)) 
                return()
            g <- as.character(self$data[[o$group]])
            X <- .numdf(self$data[, o$items, drop = FALSE])
            ok <- stats::complete.cases(X) & !is.na(g)
            X <- X[ok, , drop = FALSE]
            g <- g[ok]
            lv <- sort(unique(g))
            if (length(lv) != 2) 
                stop("집단 변수에는 집단이 정확히 2개 있어야 합니다.")
            poly <- identical(o$itemType, "poly")
            if (!poly && any(!(unlist(X) %in% c(0, 1)))) 
                stop("문항은 0/1로 채점되어 있어야 합니다. 리커트·부분점수 문항이면 '문항 유형'을 다분으로 바꾸세요.")
            const <- vapply(X, function(x) length(unique(x)) < 2, logical(1))
            if (any(const)) 
                stop(paste0(if (poly) "응답이 한 가지뿐인 문항" else "모두 맞혔거나 모두 틀린 문항", "은 DIF를 분석할 수 없습니다. 빼고 다시 실행하세요: ", paste(o$items[const], collapse = ", ")))
            focal <- if (!is.null(o$focal) && o$focal %in% lv) 
                o$focal
            else lv[2]
            ref <- setdiff(lv, focal)
            info <- paste0("기준 집단 = ", ref, " (n = ", sum(g == ref), "), 초점 집단 = ", 
                focal, " (n = ", sum(g == focal), ").")
            pa <- if (o$padjust == "none") 
                NULL
            else o$padjust
            sm <- self$results$summary
            if (o$mh && !poly) {
                r <- difR::difMH(Data = X, group = g, focal.name = focal, correct = o$correct, purify = o$purify, 
                    alpha = o$alpha, p.adjust.method = pa)
                delta <- -2.35 * log(r$alphaMH)
                ets <- ifelse(abs(delta) < 1, "A", ifelse(abs(delta) < 1.5, "B", "C"))
                padj <- if (is.null(pa)) 
                    r$p.value
                else r$adjusted.p
                sig <- padj < o$alpha
                tab <- self$results$mhtab
                for (i in seq_along(o$items)) tab$addRow(rowKey = i, values = list(item = o$items[i], 
                    stat = r$MH[i], p = r$p.value[i], padj = if (is.null(pa)) NA else r$adjusted.p[i], 
                    alpha = r$alphaMH[i], delta = delta[i], ets = ets[i], flag = if (sig[i]) "*" else ""))
                tab$setNote("e", paste0("MH D-DIF = -2.35 ln(α_MH); 음수면 초점 집단에 불리. ETS: A |Δ| < 1, B 1 ≤ |Δ| < 1.5, C |Δ| ≥ 1.5. * = 유의 (α = ", 
                    o$alpha, ")."))
                tab$setNote("g", info)
                flagged <- o$items[sig]
                sm$addRow(rowKey = "mh", values = list(method = "Mantel-Haenszel", items = if (length(flagged)) paste(flagged, 
                    collapse = ", ") else "없음", note = paste0("ETS C급: ", if (any(ets == "C" & 
                    sig)) paste(o$items[ets == "C" & sig], collapse = ", ") else "없음", if (o$purify) paste0("; 정화 반복 ", 
                    r$nrPur, "회") else "")))
                self$results$plot$setState(list(item = o$items, delta = delta, sig = sig))
            }
            if (o$lr) {
                r <- if (poly) .difOrdinal(X, as.integer(g == focal), o$lrType, o$purify, o$alpha, pa)
                else difR::difLogistic(Data = X, group = g, focal.name = focal, type = o$lrType, criterion = "LRT", 
                    purify = o$purify, alpha = o$alpha, p.adjust.method = pa)
                r2 <- r$deltaR2
                cut <- if (o$r2crit == "ZT") 
                    c(0.13, 0.26)
                else c(0.035, 0.07)
                cls <- ifelse(r2 < cut[1], "A (무시할 만함)", ifelse(r2 < cut[2], "B (중간)", 
                    "C (큼)"))
                padj <- if (is.null(pa)) 
                    r$p.value
                else r$adjusted.p
                sig <- padj < o$alpha
                df <- if (o$lrType == "both") 
                    2
                else 1
                tab <- self$results$lrtab
                for (i in seq_along(o$items)) tab$addRow(rowKey = i, values = list(item = o$items[i], 
                    stat = r$Logistik[i], df = df, p = r$p.value[i], padj = if (is.null(pa)) NA else r$adjusted.p[i], 
                    r2 = r2[i], cls = cls[i], flag = if (isTRUE(sig[i])) "*" else ""))
                tab$setNote("e", paste0("ΔR² = Nagelkerke R² 증가분, 분류 기준 ", if (o$r2crit == 
                    "ZT") 
                    "Zumbo-Thomas (A < .13 ≤ B < .26 ≤ C)"
                else "Jodoin-Gierl (A < .035 ≤ B < .07 ≤ C)", ". 검정 유형: ", switch(o$lrType, 
                    both = "균일+비균일 (df = 2)", udif = "균일 (df = 1)", nudif = "비균일 (df = 1)"), 
                    "."))
                tab$setNote("g", info)
                if (poly) {
                    tab$setTitle("순서형 로지스틱 회귀 DIF")
                    tab$setNote("o", "비례 오즈 모형(누적 로짓), 매칭 점수 = 총점.")
                    if (anyNA(r$p.value)) tab$setNote("na", "빈칸인 문항은 모형이 수렴하지 않아 검정하지 못했다.")
                }
                sig[is.na(sig)] <- FALSE
                r2[is.na(r2)] <- 0
                flagged <- o$items[sig]
                sm$addRow(rowKey = "lr", values = list(method = if (poly) "순서형 로지스틱 회귀" else "로지스틱 회귀", items = if (length(flagged)) paste(flagged, 
                    collapse = ", ") else "없음", note = paste0("ΔR² B급 이상: ", if (any(r2 >= 
                    cut[1])) paste(o$items[r2 >= cut[1]], collapse = ", ") else "없음", if (o$purify) paste0("; 정화 반복 ", 
                    r$nrPur, "회") else "")))
            }
            sm$setNote("n", if (poly) "통계적으로 유의하면서 효과 크기도 큰(ΔR² B급 이상) 문항을 우선 내용 검토한다. Mantel-Haenszel은 이분 문항에만 쓴다." else "통계적으로 유의하면서 효과 크기도 큰(ETS C급, ΔR² B급 이상) 문항을 우선 내용 검토한다.")
        },

        .plot = function (image, ggtheme, theme, ...) 
        {
            s <- image$state
            if (is.null(s)) 
                return(FALSE)
            d <- data.frame(item = factor(s$item, levels = rev(s$item)), delta = s$delta, sig = ifelse(s$sig, 
                "Significant", "n.s."))
            p <- ggplot2::ggplot(d, ggplot2::aes(delta, item, shape = sig)) + ggplot2::geom_vline(xintercept = c(-1.5, 
                1.5), linetype = "dashed") + ggplot2::geom_vline(xintercept = c(-1, 1), linetype = "dotted") + 
                ggplot2::geom_vline(xintercept = 0, colour = "grey60") + ggplot2::geom_point(size = 2.5) + 
                ggplot2::scale_shape_manual(values = c(Significant = 16, n.s. = 1), name = NULL) + 
                ggplot2::labs(x = "MH D-DIF (negative = favors reference group)", y = NULL) + ggtheme
            print(p)
            TRUE
        }
    )
)
