angoffClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "angoffClass",
    inherit = angoffBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_angoff(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .init = function() .apaVis(self),
        .run0 = function() 
        {
            o <- self$options
            if (length(o$raters) < 1) 
                return()
            D <- self$data
            R <- .numdf(D[, o$raters, drop = FALSE])
            rnd <- if (!is.null(o$round)) 
                as.character(D[[o$round]])
            else rep("1", nrow(D))
            lab <- if (!is.null(o$item)) 
                as.character(D[[o$item]])
            else NULL
            w <- if (!is.null(o$weight)) 
                .num(D[[o$weight]])
            else rep(1, nrow(D))
            pv <- if (!is.null(o$pvalue)) 
                .num(D[[o$pvalue]])
            else NULL
            keep <- rowSums(!is.na(R)) > 0 & !is.na(rnd)
            R <- R[keep, , drop = FALSE]
            rnd <- rnd[keep]
            w <- w[keep]
            if (!is.null(lab)) 
                lab <- lab[keep]
            if (!is.null(pv)) 
                pv <- pv[keep]
            w[is.na(w)] <- 1
            rounds <- unique(rnd)
            if (!is.null(o$round)) {
                lv <- levels(factor(D[[o$round]]))
                rounds <- lv[lv %in% rounds]
            }
            ext <- max(R, na.rm = TRUE) > 1
            ctr <- if (o$center == "mean") 
                mean
            else stats::median
            ct <- self$results$cut
            rt <- self$results$rtab
            for (r in rounds) rt$addColumn(name = paste0("r_", r), title = if (length(rounds) > 1) 
                paste0("라운드 ", r)
            else "추천 합격선", type = "number")
            rcuts <- list()
            miss <- character()
            for (r in rounds) {
                Rr <- R[rnd == r, , drop = FALSE]
                wr <- w[rnd == r]
                # 빠진 판정이 있는 전문가는 합계를 낼 수 없으므로(0점으로 더하면 합격선이 낮아짐) 그 라운드의 패널 합격선에서 뺀다
                cuts <- colSums(Rr * wr)
                if (anyNA(cuts)) 
                    miss <- c(miss, paste0(o$raters[is.na(cuts)], if (length(rounds) > 1) paste0(" (라운드 ", r, ")") else ""))
                if (all(is.na(cuts))) 
                    stop("모든 전문가에게 빠진 판정이 있어 합격선을 구할 수 없습니다. 빈칸을 채워 주세요.")
                rcuts[[r]] <- cuts
                mx <- sum(wr)
                cuts <- cuts[!is.na(cuts)]
                J <- length(cuts)
                m <- ctr(cuts)
                s <- stats::sd(cuts)
                se <- s/sqrt(J)
                ct$addRow(rowKey = r, values = list(round = r, k = nrow(Rr), j = J, max = if (ext) NA else mx, 
                    cut = m, pct = if (ext) NA else 100 * m/mx, sd = s, se = se, min = min(cuts), maxr = max(cuts), 
                    lo = m - stats::qt(0.975, J - 1) * se, hi = m + stats::qt(0.975, J - 1) * se))
            }
            ct$setNote("f", paste0("합격선 = 전문가별 합계(판정 × 배점)의 ", if (o$center == 
                "mean") 
                "평균"
            else "중앙값", ", SE = SD / √J, 95% CI = 합격선 ± t(J−1) × SE.", if (ext) 
                " 판정값이 1을 넘어 서답형 기대 점수로 보고 만점 대비 %를 계산하지 않았다."
            else ""))
            if (length(miss) > 0) 
                ct$setNote("m", paste0("빠진 판정이 있어 패널 합격선에서 뺀 전문가: ", paste(miss, collapse = ", "), "."))
            ct$setNote("r", "원점수 합격선은 보통 합격선을 올림하여 정한다. 최종 합격선은 영향 자료(불합격 비율)와 함께 정책적으로 결정한다.")
            for (i in seq_along(o$raters)) {
                vals <- list(rater = o$raters[i])
                for (r in rounds) vals[[paste0("r_", r)]] <- rcuts[[r]][i]
                rt$addRow(rowKey = i, values = vals)
            }
            last <- tail(rounds, 1)
            sel <- rnd == last
            Rl <- R[sel, , drop = FALSE]
            it <- self$results$itab
            if (length(rounds) > 1) 
                it$setTitle(paste0("문항별 판정 요약 (라운드 ", last, ")"))
            labs <- if (!is.null(lab)) 
                lab[sel]
            else paste0("문항 ", seq_len(nrow(Rl)))
            for (i in seq_len(nrow(Rl))) {
                x <- as.numeric(Rl[i, ])
                s <- if (sum(!is.na(x)) > 1) 
                    stats::sd(x, na.rm = TRUE)
                else NA
                vals <- list(item = labs[i], mean = mean(x, na.rm = TRUE), sd = s, min = min(x, na.rm = TRUE), 
                    max = max(x, na.rm = TRUE), flag = if (!is.na(s) && s > o$sdFlag) "판단 엇갈림" else "")
                if (!is.null(pv)) {
                    p <- pv[sel][i]
                    vals$p <- p
                    vals$diff <- vals$mean - p
                    if (!is.na(p) && abs(vals$diff) > 0.2) 
                        vals$flag <- paste0(vals$flag, if (nzchar(vals$flag)) 
                          ", "
                        else "", "실제와 차이 큼")
                }
                it$addRow(rowKey = i, values = vals)
            }
            it$setNote("f", paste0("검토: 전문가 간 SD > ", o$sdFlag, if (!is.null(pv)) 
                " 또는 |판정 − 실제 정답률| > .20"
            else "", ". 다음 라운드 토론에서 우선 다룰 문항."))
            self$results$plotImg$setState(list(cuts = rcuts, raters = o$raters, rounds = rounds, center = o$center))
        },

        .plot = function (image, ggtheme, theme, ...) 
        {
            s <- image$state
            if (is.null(s)) 
                return(FALSE)
            d <- do.call(rbind, lapply(s$rounds, function(r) data.frame(round = paste0("Round ", r), 
                rater = s$raters, cut = s$cuts[[r]])))
            d$round <- factor(d$round, levels = unique(d$round))
            ctr <- if (s$center == "mean") 
                mean
            else stats::median
            m <- stats::aggregate(cut ~ round, d, ctr)
            p <- ggplot2::ggplot(d, ggplot2::aes(cut, round)) + ggplot2::geom_point(size = 3, shape = 1) + 
                ggplot2::geom_point(data = m, shape = 18, size = 5) + ggplot2::labs(x = "Recommended cut score (diamond = panel cut)", 
                y = NULL) + ggtheme
            print(p)
            TRUE
        }
    )
)
