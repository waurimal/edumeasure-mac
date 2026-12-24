masteryClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "masteryClass",
    inherit = masteryBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_mastery(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .init = function() .apaVis(self),
        .run0 = function() 
        {
            o <- self$options
            gs <- list()
            for (i in 1:5) {
                v <- o[[paste0("g", i)]]
                if (length(v) == 0) 
                    next
                nm <- trimws(o[[paste0("g", i, "name")]])
                if (!nzchar(nm)) 
                    nm <- paste0("목표 ", i)
                gs[[nm]] <- v
            }
            if (length(gs) == 0) 
                return()
            items <- unlist(gs)
            X <- .numdf(self$data[, items, drop = FALSE])
            grp <- if (!is.null(o$group)) 
                as.character(self$data[[o$group]])
            else NULL
            ok <- stats::complete.cases(X) & (if (is.null(grp)) 
                TRUE
            else !is.na(grp))
            X <- X[ok, , drop = FALSE]
            if (!is.null(grp)) 
                grp <- grp[ok]
            n <- nrow(X)
            if (n < 2) 
                stop("학생이 2명 이상 필요합니다.")
            mx <- sapply(X, max)
            mx[mx <= 0] <- 1
            M <- sapply(names(gs), function(g) {
                sc <- rowSums(X[, gs[[g]], drop = FALSE])
                full <- sum(mx[gs[[g]]])
                as.integer(sc >= o$crit * full - 1e-09)
            })
            M <- matrix(M, nrow = n, dimnames = list(NULL, names(gs)))
            gt <- self$results$goals
            for (g in names(gs)) {
                sc <- rowSums(X[, gs[[g]], drop = FALSE])
                full <- sum(mx[gs[[g]]])
                rate <- 100 * mean(M[, g])
                gt$addRow(rowKey = g, values = list(goal = g, k = length(gs[[g]]), need = ceiling(o$crit * 
                    full - 1e-09), mean = mean(sc), alpha = if (length(gs[[g]]) >= 2) .alpha(X[, gs[[g]]]) else NA, 
                    rate = rate, judge = if (rate >= o$target) "다음 단계 진행" else "전체 재지도"))
            }
            gt$setNote("c", paste0("도달 = 목표별 점수가 만점의 ", round(100 * o$crit), 
                "% 이상. 학급 도달률이 ", o$target, "% 미만이면 전체 재지도, 이상이면 미도달 학생만 소집단 보충."))
            gt$setNote("a", paste0("문항이 적은 목표의 KR-20은 낮게 나오기 쉽다. 전체 ", 
                length(items), "문항 α = ", formatC(.alpha(X), format = "f", digits = 3), ". 개인 판정은 다른 증거와 함께 쓴다."))
            unmet <- length(gs) - rowSums(M)
            G <- if (is.null(grp)) 
                rep("전체", n)
            else grp
            lvls <- if (!is.null(o$group)) {
                l <- levels(factor(self$data[[o$group]]))
                l[l %in% G]
            }
            else "전체"
            if (!is.null(grp)) {
                bg <- self$results$bygroup
                for (g in names(gs)) bg$addColumn(name = g, title = g, type = "number")
                for (l in c(lvls, "전체")) {
                    sel <- if (l == "전체") 
                        rep(TRUE, n)
                    else G == l
                    vals <- list(group = l, n = sum(sel))
                    for (g in names(gs)) vals[[g]] <- 100 * mean(M[sel, g])
                    bg$addRow(rowKey = l, values = vals)
                }
            }
            ut <- self$results$unmet
            for (k in 0:length(gs)) ut$addColumn(name = paste0("u", k), title = as.character(k), type = "integer", 
                superTitle = "미도달 목표 수")
            for (l in unique(c(lvls, "전체"))) {
                sel <- if (l == "전체") 
                    rep(TRUE, n)
                else G == l
                vals <- list(group = l)
                for (k in 0:length(gs)) vals[[paste0("u", k)]] <- sum(unmet[sel] == k)
                ut$addRow(rowKey = l, values = vals)
            }
            ut$setNote("u", "0 = 모든 목표 도달. 미도달 목표가 많은 학생은 개별 지도 대상이다.")
            if (o$itemTable) {
                itab <- self$results$items
                if (!is.null(grp)) 
                    for (l in lvls) itab$addColumn(name = paste0("g_", l), title = l, type = "number", 
                        format = "zto", superTitle = "집단별")
                for (g in names(gs)) for (v in gs[[g]]) {
                    vals <- list(goal = g, item = v, p = mean(X[[v]])/mx[[v]])
                    if (!is.null(grp)) 
                        for (l in lvls) vals[[paste0("g_", l)]] <- mean(X[[v]][G == l])/mx[[v]]
                    itab$addRow(rowKey = v, values = vals)
                }
            }
            if (isTRUE(o$unmetOut) && self$results$unmetOut$isNotFilled()) {
                self$results$unmetOut$setRowNums(rownames(self$data)[ok])
                self$results$unmetOut$setValues(as.numeric(unmet))
            }
            pd <- do.call(rbind, lapply(lvls, function(l) data.frame(group = l, goal = names(gs), rate = 100 * 
                colMeans(M[G == l, , drop = FALSE]))))
            self$results$plotImg$setState(list(d = pd, target = o$target, lv = lvls, goals = names(gs)))
        },

        .plot = function (image, ggtheme, theme, ...) 
        {
            s <- image$state
            if (is.null(s)) 
                return(FALSE)
            d <- s$d
            d$group <- factor(d$group, levels = s$lv)
            d$goal <- factor(d$goal, levels = s$goals)
            p <- ggplot2::ggplot(d, ggplot2::aes(goal, rate, fill = group)) + ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.8), 
                width = 0.7, colour = "grey20") + ggplot2::geom_hline(yintercept = s$target, linetype = "dashed") + 
                ggplot2::scale_fill_grey(start = 0.35, end = 0.9) + ggplot2::coord_cartesian(ylim = c(0, 
                100)) + ggplot2::labs(x = "Learning goal", y = "Mastery rate (%)", fill = "Group") + 
                ggtheme
            print(p)
            TRUE
        }
    )
)
