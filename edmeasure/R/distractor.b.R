distractorClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "distractorClass",
    inherit = distractorBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_distractor(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .init = function() .apaVis(self),

        # "1,1,3" / "1 1 3" / "113" / "A,B" → 문항 수만큼의 정답
        .parseKey = function(txt, k) {
            txt <- trimws(if (is.null(txt)) "" else txt)
            v <- strsplit(txt, "[,;[:space:]]+")[[1]]
            v <- v[nzchar(v)]
            if (length(v) == 1 && k > 1 && nchar(v) == k) v <- strsplit(v, "")[[1]]
            v
        },

        .run0 = function() {
            o <- self$options
            k <- length(o$items)
            if (k < 2)
                return()
            key <- private$.parseKey(o$key, k)
            if (length(key) == 0) {
                self$results$summary$setNote("k", "정답 칸에 문항 순서대로 정답을 쉼표로 구분해 넣으세요(예: 1,1,3,4).")
                return()
            }
            if (length(key) != k)
                stop(paste0("정답의 수(", length(key), "개)가 문항 수(", k, "개)와 다릅니다."))
            R <- as.data.frame(lapply(self$data[, o$items, drop = FALSE], function(x) trimws(as.character(x))), stringsAsFactors = FALSE)
            names(R) <- o$items
            R[] <- lapply(R, function(x) { x[!is.na(x) & !nzchar(x)] <- NA; x })
            R <- R[rowSums(!is.na(R)) > 0, , drop = FALSE]
            n <- nrow(R)
            if (n < 10)
                stop("응답자가 너무 적습니다(10명 이상 필요).")
            opts <- unique(c(unlist(R), key))
            opts <- opts[!is.na(opts)]
            nn <- suppressWarnings(as.numeric(opts))
            opts <- if (anyNA(nn)) sort(opts) else opts[order(nn)]
            if (length(opts) > 12)
                stop("선택지가 12가지를 넘습니다. 채점 결과나 점수가 아니라 학생이 고른 선택지 변수를 넣으세요.")
            nokey <- o$items[!vapply(seq_len(k), function(i) key[i] %in% R[[i]], logical(1))]

            # 무응답은 오답으로 채점하고 선택률의 분모에는 넣는다
            S <- vapply(seq_len(k), function(i) as.integer(!is.na(R[[i]]) & R[[i]] == key[i]), integer(n))
            total <- rowSums(S)
            ng <- floor(n * o$prop)
            ord <- order(total)
            lo <- ord[1:ng]
            up <- ord[(n - ng + 1):n]
            cc <- function(a, b) if (stats::sd(a) == 0 || stats::sd(b) == 0) NA else stats::cor(a, b)
            sm <- self$results$summary
            tab <- self$results$dist
            for (i in seq_len(k)) {
                v <- o$items[i]
                rest <- total - S[, i]
                good <- 0L; nd <- 0L; odd <- character()
                for (op in opts) {
                    ch <- as.integer(!is.na(R[[i]]) & R[[i]] == op)
                    pu <- mean(ch[up]); pl <- mean(ch[lo]); pt <- mean(ch)
                    isk <- op == key[i]
                    j <- if (isk) { if (pu < pl) "정답 (부적 변별)" else "정답" }
                    else {
                        nd <- nd + 1L
                        if (pt < o$minSel) "선택률 낮음"
                        else if (pu > pl) { odd <- c(odd, op); "상위 집단이 더 선택" }
                        else if (pu == pl) "집단 차이 없음"
                        else { good <- good + 1L; "기능" }
                    }
                    tab$addRow(rowKey = paste0(v, "|", op), values = list(item = v, opt = paste0(op, if (isk) " *" else ""),
                        pu = pu, pl = pl, pt = pt, r = cc(ch, rest), judge = j))
                }
                D <- mean(S[up, i]) - mean(S[lo, i])
                msg <- c(if (D < 0) "부적 변별: 정답 표기와 문항 오류 확인",
                    if (length(odd)) paste0("상위 집단이 더 고른 오답지: ", paste(odd, collapse = ", ")),
                    if (good < nd && length(odd) == 0) "기능하지 않는 오답지 수정")
                sm$setRow(rowKey = v, values = list(key = key[i], p = mean(S[, i]), D = D, rpb = cc(S[, i], rest),
                    nf = paste0(good, " / ", nd), note = paste(msg, collapse = "; ")))
            }
            sm$setNote("g", paste0("N = ", n, ". 상·하위 집단: 총점 기준 각 ", round(100 * o$prop), "% (", ng, "명). 총점은 정답 번호로 채점한 맞은 문항 수, 수정 r = 해당 문항을 뺀 총점과의 상관."))
            if (length(nokey) > 0)
                sm$setNote("k", paste0("정답을 고른 학생이 한 명도 없는 문항: ", paste(nokey, collapse = ", "), ". 정답 번호를 확인하세요."))
            tab$setNote("j", paste0("* = 정답. 기능 = 전체 선택률이 ", o$minSel, " 이상이고 하위 집단이 더 많이 고른 오답지. 총점과의 상관 = 그 선택지를 고른 것(1/0)과 해당 문항을 뺀 총점의 상관."))
            if (length(o$plotItems) > 0) {
                grp <- ceiling(o$nGroups * rank(total, ties.method = "first")/n)
                for (v in o$plotItems) {
                    i <- match(v, o$items)
                    if (is.na(i)) next
                    d <- do.call(rbind, lapply(opts, function(op) {
                        pr <- tapply(as.integer(!is.na(R[[i]]) & R[[i]] == op), grp, mean)
                        data.frame(g = as.integer(names(pr)), p = as.numeric(pr), opt = paste0(op, if (op == key[i]) " *" else ""))
                    }))
                    self$results$plots$get(key = v)$setState(list(d = d, item = v))
                }
            }
        },

        .plotOpt = function(image, ggtheme, theme, ...) {
            s <- image$state
            if (is.null(s))
                return(FALSE)
            d <- s$d
            lv <- unique(d$opt)
            d$opt <- factor(d$opt, levels = lv)
            key <- grepl("[*]$", lv)
            p <- ggplot2::ggplot(d, ggplot2::aes(g, p, linetype = opt, shape = opt, linewidth = opt)) +
                ggplot2::geom_line() + ggplot2::geom_point(size = 2.6) +
                ggplot2::scale_linewidth_manual(values = ifelse(key, 1.3, 0.6), name = "Option (* = key)") +
                ggplot2::scale_linetype_manual(values = ifelse(key, "solid", rep(c("dashed", "dotted", "dotdash", "longdash"), 3)[seq_along(lv)]), name = "Option (* = key)") +
                ggplot2::scale_shape_manual(values = c(16, 1, 2, 0, 5, 6, 3, 4, 8, 7, 9, 10)[seq_along(lv)], name = "Option (* = key)") +
                ggplot2::scale_x_continuous(breaks = sort(unique(d$g))) + ggplot2::coord_cartesian(ylim = c(0, 1)) +
                ggplot2::labs(x = "Ability group (1 = lowest total score)", y = "Proportion choosing", title = s$item) + ggtheme
            print(p)
            TRUE
        }
    )
)
