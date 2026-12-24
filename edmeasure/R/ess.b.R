essClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "essClass",
    inherit = essBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_ess(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .init = function() .apaVis(self),
        .run0 = function() 
        {
            o <- self$options
            if (is.null(o$b) || is.null(o$target)) 
                return()
            tg <- self$data[[o$target]]
            lv <- if (is.factor(tg)) 
                levels(droplevels(tg[!is.na(.num(self$data[[o$b]]))]))
            else as.character(sort(unique(tg[!is.na(tg)])))
            P <- .itemPars(self$data, o)
            tgk <- as.character(tg[!is.na(.num(self$data[[o$b]]))])
            P$tlev <- match(tgk, lv)
            P <- P[!is.na(P$tlev), ]
            L <- length(lv)
            if (L < 2) 
                stop("목표 수준이 2개 이상 있어야 합니다.")
            P$loc <- .thetaRP(P$a, P$b, P$c, o$rp, o$D)
            if (any(is.na(P$loc))) 
                stop("RP가 추측도 c보다 커야 합니다.")
            P <- P[order(P$loc), ]
            K <- nrow(P)
            tccf <- function(th) .tcc(th, P$a, P$b, P$c, o$D)
            self$results$align$addRow(rowKey = 1, values = list(k = K, levels = paste0(lv, " ", tabulate(P$tlev, 
                L), "개", collapse = ", "), rloc = suppressWarnings(stats::cor(P$tlev, P$loc, method = "spearman")), 
                rb = suppressWarnings(stats::cor(P$tlev, P$b, method = "spearman"))))
            self$results$align$setNote("a", "Spearman 순위상관. 중간 이상의 상관은 ESS 합격선을 쓰기 위한 필요조건에 가깝다(Lewis & Cook, 2020).")
            ct <- self$results$cuts
            cd <- self$results$cand
            chosen <- numeric(0)
            allcuts <- numeric(0)
            for (l in seq_len(L - 1)) {
                bl <- paste0(lv[l], " | ", lv[l + 1])
                rows <- lapply(seq_len(K), function(i) {
                    cc <- P$loc[i]
                    below <- P$loc <= cc + 1e-12
                    inc <- (below & P$tlev > l) | (!below & P$tlev <= l)
                    dist <- abs(P$loc - cc)
                    if (o$tol > 0) 
                        inc <- inc & dist > o$tol
                    list(theta = cc, item = P$item[i], n = sum(inc), dist = sum(dist[inc]), incons = if (any(inc)) paste(P$item[inc], 
                        collapse = ", ") else "없음", tcc = tccf(cc))
                })
                crit <- sapply(rows, function(r) if (o$criterion == "count") 
                    r$n
                else r$dist)
                best <- which(abs(crit - min(crit)) < 1e-09)
                for (i in seq_len(K)) cd$addRow(rowKey = paste(l, i), values = c(list(boundary = bl), 
                    rows[[i]], list(best = if (i %in% best) "◀" else "")))
                for (i in best) ct$addRow(rowKey = paste(l, i), values = c(list(boundary = bl), rows[[i]]))
                chosen[bl] <- rows[[best[1]]]$theta
                allcuts <- c(allcuts, sapply(rows[best], `[[`, "theta"))
                if (length(best) > 1) 
                    ct$setNote(paste0("tie", l), paste0("경계 '", bl, "'에서 후보 ", length(best), 
                        "개가 동점이다. 불일치 문항을 내용 전문가가 검토해 목표 수준·문항·성취수준 기술 중 무엇을 고칠지 정한 뒤 다시 분석한다."))
            }
            ct$setNote("f", paste0("후보 합격선 = 각 문항의 θ_RP(그 위치의 문항은 합격선 이하로 봄). 불일치: 위치 ≤ 합격선인데 목표 > 수준, 또는 위치 > 합격선인데 목표 ≤ 수준. ", 
                if (o$criterion == "count") 
                    "불일치 문항 수가 가장 적은 후보."
                else "불일치 문항의 거리(|θ_RP − 합격선|) 합이 가장 작은 후보(ESS-Weight).", 
                if (o$tol > 0) 
                    paste0(" 거리 ≤ ", o$tol, "인 문항은 일치로 본다.")
                else ""))
            ct$setNote("r", "합격선은 경계 기술(수준에 막 들어선 학습자)을 겨냥한 문항 목표를 가정한다. 기대 원점수 = 검사특성곡선 값.")
            emp <- 1 + sapply(P$loc, function(x) sum(x > chosen + 1e-12))
            it <- self$results$items
            for (i in seq_len(K)) it$addRow(rowKey = i, values = list(rank = i, item = P$item[i], loc = P$loc[i], 
                target = lv[P$tlev[i]], emp = lv[emp[i]], agree = if (emp[i] == P$tlev[i]) "" else "✕"))
            it$setNote("e", "경험적 수준 = 각 경계에서 첫 번째 최소 후보를 합격선으로 썼을 때 문항 위치가 속하는 수준.")
            self$results$plotImg$setState(list(P = P, lv = lv, cuts = allcuts))
        },

        .plot = function (image, ggtheme, theme, ...) 
        {
            s <- image$state
            if (is.null(s)) 
                return(FALSE)
            P <- s$P
            P$rank <- seq_len(nrow(P))
            P$level <- factor(s$lv[P$tlev], levels = s$lv)
            p <- ggplot2::ggplot(P, ggplot2::aes(rank, loc, shape = level)) + ggplot2::geom_point(size = 3) + 
                ggplot2::geom_hline(yintercept = s$cuts, linetype = "dashed") + ggplot2::scale_x_continuous(breaks = P$rank) + 
                ggplot2::labs(x = "Rank by location", y = "Item location (theta_RP)", shape = "Target level") + 
                ggtheme
            print(p)
            TRUE
        }
    )
)
