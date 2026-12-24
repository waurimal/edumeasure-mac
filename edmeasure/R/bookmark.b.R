bookmarkClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "bookmarkClass",
    inherit = bookmarkBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_bookmark(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .init = function() .apaVis(self),
        .run0 = function() 
        {
            o <- self$options
            if (is.null(o$b)) 
                return()
            P <- .itemPars(self$data, o)
            if (nrow(P) < 2) 
                stop("문항이 2개 이상 필요합니다.")
            P$loc <- .thetaRP(P$a, P$b, P$c, o$rp, o$D)
            if (any(is.na(P$loc))) 
                stop("RP가 추측도 c보다 커야 합니다.")
            P <- P[order(P$loc), ]
            P$page <- seq_len(nrow(P))
            tccf <- function(th) .tcc(th, P$a, P$b, P$c, o$D)
            P$tcc <- sapply(P$loc, tccf)
            ot <- self$results$oib
            for (i in seq_len(nrow(P))) ot$addRow(rowKey = i, values = list(page = i, item = P$item[i], 
                a = P$a[i], b = P$b[i], c = P$c[i], loc = P$loc[i], tcc = P$tcc[i]))
            ot$setNote("f", paste0("θ_RP = b + ln((RP − c)/(1 − RP)) / (D·a), RP = ", o$rp, ", D = ", 
                o$D, ". 기대 원점수 = 그 θ에서의 검사특성곡선 값(문항 ", nrow(P), 
                "개 만점)."))
            K <- nrow(P)
            conv <- function(pg) {
                pg <- round(pg)
                before <- if (pg <= 1) 
                    P$loc[1] - (P$loc[2] - P$loc[1])
                else P$loc[min(pg - 1, K)]
                at <- if (pg > K) 
                    P$loc[K] + (P$loc[K] - P$loc[K - 1])
                else P$loc[max(pg, 1)]
                switch(o$rule, before = before, at = at, mid = (before + at)/2)
            }
            ctr <- if (o$center == "median") 
                stats::median
            else mean
            et <- self$results$experts
            cutt <- self$results$cuts
            cutsList <- list()
            for (v in o$bookmarks) {
                pg <- .num(self$data[[v]])
                pg <- pg[!is.na(pg)]
                if (length(pg) == 0) 
                    next
                if (any(pg < 1 | pg > K + 1)) 
                    stop(paste0(v, ": 책갈피 쪽 번호는 1~", K + 1, " 사이여야 합니다."))
                th <- sapply(pg, conv)
                for (i in seq_along(pg)) et$addRow(rowKey = paste(v, i), values = list(set = v, expert = i, 
                    page = pg[i], theta = th[i]))
                cth <- ctr(th)
                tc <- tccf(cth)
                cutt$addRow(rowKey = v, values = list(set = v, j = length(pg), pages = paste(pg, collapse = ", "), 
                    theta = cth, sd = if (length(th) > 1) stats::sd(th) else NA, tcc = tc, raw = ceiling(tc - 
                        1e-09)))
                cutsList[[v]] <- cth
            }
            rl <- switch(o$rule, before = "책갈피 바로 앞 문항의 위치", at = "책갈피를 꽂은 문항의 위치", 
                mid = "책갈피 앞 문항과 책갈피 문항 위치의 중간")
            et$setNote("r", paste0("변환 규칙: ", rl, ". 1쪽에 꽂으면(모든 문항 미숙달) 첫 문항보다 한 간격 아래, ", 
                K + 1, "쪽(모든 문항 숙달)이면 마지막 문항보다 한 간격 위로 둔다."))
            cutt$setNote("c", paste0("패널 합격선 = 전문가 θ 합격선의 ", if (o$center == 
                "median") 
                "중앙값"
            else "평균", ". 원점수 합격선 = 기대 원점수를 올림."))
            self$results$plotImg$setState(list(P = P, cuts = cutsList))
        },

        .plot = function (image, ggtheme, theme, ...) 
        {
            s <- image$state
            if (is.null(s)) 
                return(FALSE)
            P <- s$P
            p <- ggplot2::ggplot(P, ggplot2::aes(page, loc)) + ggplot2::geom_point(size = 2.5) + ggplot2::scale_x_continuous(breaks = P$page) + 
                ggplot2::labs(x = "OIB page", y = "Item location (theta_RP)") + ggtheme
            if (length(s$cuts) > 0) {
                cd <- data.frame(set = names(s$cuts), y = unlist(s$cuts))
                p <- p + ggplot2::geom_hline(data = cd, ggplot2::aes(yintercept = y, linetype = set)) + 
                    ggplot2::labs(linetype = "Cut")
            }
            print(p)
            TRUE
        }
    )
)
