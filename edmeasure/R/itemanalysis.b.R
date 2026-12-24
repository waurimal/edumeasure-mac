itemanalysisClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "itemanalysisClass",
    inherit = itemanalysisBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_itemanalysis(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .init = function() .apaVis(self),
        .run0 = function() 
        {
            o <- self$options
            if (length(o$items) < 2) 
                return()
            X <- .numdf(self$data[, o$items, drop = FALSE])
            X <- X[stats::complete.cases(X), , drop = FALSE]
            n <- nrow(X)
            if (n < 10) 
                stop("응답자가 너무 적습니다(10명 이상 필요).")
            mx <- sapply(X, max)
            mx[mx <= 0] <- 1
            total <- rowSums(X)
            alpha <- .alpha(X)
            self$results$summary$setRow(rowNo = 1, values = list(n = n, k = ncol(X), mean = mean(total), 
                sd = stats::sd(total), min = min(total), max = max(total), alpha = alpha, sem = stats::sd(total) * 
                    sqrt(1 - alpha)))
            if (all(mx == 1)) 
                self$results$summary$setNote("kr", "모든 문항이 0/1이므로 α는 KR-20과 같다.")
            n27 <- floor(n * o$prop)
            ord <- order(total)
            lo <- ord[1:n27]
            up <- ord[(n - n27 + 1):n]
            judge <- character(0)
            tab <- self$results$itab
            for (v in o$items) {
                x <- X[[v]]/mx[[v]]
                p <- mean(x)
                pu <- mean(x[up])
                pl <- mean(x[lo])
                D <- pu - pl
                rpb <- suppressWarnings(stats::cor(X[[v]], total - X[[v]]))
                j <- if (p >= o$pMin && p <= o$pMax && D >= o$dGood && !is.na(rpb) && rpb >= o$dGood) 
                    "우수"
                else if (D < 0 || (!is.na(rpb) && rpb < 0)) 
                    "반드시 검토"
                else if (p < o$pMin - 0.1 || p > o$pMax + 0.1 || D < o$dPoor) 
                    "제거 고려"
                else "검토 필요"
                judge[v] <- j
                tab$setRow(rowKey = v, values = list(n = n, p = p, pu = pu, pl = pl, D = D, rpb = rpb, 
                    adel = if (o$alphaDel) .alpha(X[, setdiff(o$items, v), drop = FALSE]) else NA, 
                    judge = j))
            }
            tab$setNote("g", paste0("상·하위 집단: 총점 기준 각 ", round(100 * o$prop), 
                "% (", n27, "명). 수정 r = 해당 문항을 뺀 총점과의 상관. 부분점수 문항의 p·D는 만점 대비 비율."))
            tab$setNote("j", paste0("판정: 우수 = ", o$pMin, " ≤ p ≤ ", o$pMax, ", D ≥ ", 
                o$dGood, ", r ≥ ", o$dGood, " / 반드시 검토 = D 또는 r < 0 / 제거 고려 = p < ", 
                o$pMin - 0.1, " 또는 p > ", o$pMax + 0.1, " 또는 D < ", o$dPoor, " / 그 밖 = 검토 필요."))
            ct <- self$results$counts
            for (j in c("우수", "검토 필요", "제거 고려", "반드시 검토")) ct$addRow(rowKey = j, 
                values = list(judge = j, n = sum(judge == j), list = paste(names(judge)[judge == j], 
                    collapse = ", ")))
            if (length(o$iccItems) > 0) {
                grp <- ceiling(o$nGroups * rank(total, ties.method = "first")/n)
                for (v in o$iccItems) {
                    img <- self$results$iccs$get(key = v)
                    x <- .num(self$data[[v]])
                    x <- x[stats::complete.cases(.numdf(self$data[, o$items, drop = FALSE]))]
                    m <- max(x, 1)
                    pr <- tapply(x/m, grp, mean)
                    img$setState(list(g = as.integer(names(pr)), p = as.numeric(pr), chance = o$chance, 
                        item = v))
                }
            }
        },

        .plotIcc = function (image, ggtheme, theme, ...) 
        {
            s <- image$state
            if (is.null(s)) 
                return(FALSE)
            df <- data.frame(g = s$g, p = s$p)
            p <- ggplot2::ggplot(df, ggplot2::aes(x = g, y = p)) + ggplot2::geom_line(linewidth = 1) + 
                ggplot2::geom_point(size = 3) + ggplot2::scale_x_continuous(breaks = df$g, labels = paste0(df$g, 
                if (length(df$g)) 
                    "")) + ggplot2::coord_cartesian(ylim = c(0, 1)) + ggplot2::labs(x = "Ability group (1 = lowest total score)", 
                y = "Proportion correct", title = s$item) + ggtheme
            if (s$chance > 0) 
                p <- p + ggplot2::geom_hline(yintercept = s$chance, linetype = "dashed", colour = "grey50")
            print(p)
            TRUE
        }
    )
)
