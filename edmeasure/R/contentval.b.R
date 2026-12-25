# 내용 타당도 지수: CVR(Lawshe, 1975), I-CVI·S-CVI(Lynn, 1986; Polit & Beck, 2006), k*(Polit, Beck, & Owen, 2007)

# Lawshe(1975) 표 1. 표에 없는 전문가 수는 그보다 적은 수의 (더 엄격한) 값을 쓴다
.cvrLawshe <- function(n) {
    N <- c(5:15, 20, 25, 30, 35, 40)
    v <- c(.99, .99, .99, .75, .78, .62, .59, .56, .54, .51, .49, .42, .37, .33, .31, .29)
    vapply(n, function(m) if (is.na(m) || m < 5) NA_real_ else v[max(which(N <= m))], 0)
}
# 우연히 '필수적'이라고 할 확률이 .5일 때 단측 .05에서 유의한 최소 CVR (Ayre & Scally, 2014)
.cvrExact <- function(n) vapply(n, function(m) {
    if (is.na(m) || m < 5) return(NA_real_)
    x <- 0:m
    k <- min(x[stats::pbinom(x - 1, m, .5, lower.tail = FALSE) <= .05])
    (2 * k - m)/m
}, 0)
# 기준은 소수 둘째 자리로 발표되었으므로(예: 9명 중 7명 = .778 → .78) 반올림한 값끼리 비교한다
.cvPass <- function(x, crit) round(x + 1e-9, 2) >= round(crit + 1e-9, 2)
.cvKword <- function(k) ifelse(is.na(k), "", ifelse(k > .74, "우수", ifelse(k >= .60, "양호", ifelse(k >= .40, "보통", "미흡"))))

contentvalClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class(
    "contentvalClass",
    inherit = contentvalBase,
    private = list(
        .run = function() { .apaVis(self); private$.run0(); private$.apaAfter() },
        .apaAfter = function() private$.apaRun(function(cn) {
            res <- .apaBuild_contentval(cn, self$results, self$options)
            private$.apaSet(res$tabs, res$figs, res$paras, res$refs)
        }),
        .plotApa = .apaPrivate$.plotApa, .apaSet = .apaPrivate$.apaSet, .apaRun = .apaPrivate$.apaRun,
        .init = function() .apaVis(self),
        .run0 = function()
        {
            o <- self$options
            nr <- length(o$rel); ne <- length(o$ess)
            if (nr + ne < 1) return()
            if (nr == 1 || ne == 1) stop("전문가는 두 명 이상이어야 합니다. 전문가마다 변수 하나씩 넣어 주세요.")
            D <- self$data
            lab <- if (!is.null(o$item)) as.character(D[[o$item]]) else paste0("문항 ", seq_len(nrow(D)))
            st <- self$results$scale
            state <- list()
            read <- function(v) as.matrix(.numdf(D[, v, drop = FALSE]))
            few <- FALSE; miss <- FALSE

            if (nr > 1) {
                R <- read(o$rel)
                keep <- rowSums(!is.na(R)) > 0
                if (!any(keep)) stop("관련성 평정에 값이 없습니다.")
                R <- R[keep, , drop = FALSE]; L <- lab[keep]
                n <- rowSums(!is.na(R)); a <- rowSums(R >= o$relMin, na.rm = TRUE)
                miss <- miss || any(n < nr); few <- few || any(n < 5)
                I <- a/n
                pc <- choose(n, a) * .5^n
                k <- (I - pc)/(1 - pc)
                cr <- ifelse(n <= 5, 1, .78)
                ok <- .cvPass(I, cr)
                tb <- self$results$cvi
                for (i in seq_along(I)) tb$addRow(rowKey = i, values = list(item = L[i], n = n[i], a = a[i], icvi = I[i],
                    k = k[i], kw = .cvKword(k[i]), crit = cr[i], res = if (ok[i]) "충족" else "수정·삭제 검토"))
                tb$setNote("f", paste0("I-CVI = ", o$relMin, "점 이상을 준 전문가의 비율. 기준: 전문가 5명 이하 1.00, 6명 이상 .78(Lynn, 1986)."))
                if (isTRUE(o$kappa)) tb$setNote("k", "k* = (I-CVI − Pc)/(1 − Pc), Pc = 우연히 그만큼 일치할 확률. 해석: .40~.59 보통, .60~.74 양호, .74 초과 우수(Polit et al., 2007).")
                ave <- mean(I); ua <- mean(a == n)
                st$addRow(rowKey = "ave", values = list(idx = "S-CVI/Ave (I-CVI의 평균)", val = ave, crit = "≥ .90", res = if (.cvPass(ave, .90)) "충족" else "미달"))
                st$addRow(rowKey = "ua", values = list(idx = "S-CVI/UA (전원이 관련 있다고 본 문항의 비율)", val = ua, crit = "", res = ""))
                if (any(!ok) && any(ok))
                    st$addRow(rowKey = "ave2", values = list(idx = paste0("기준을 충족한 ", sum(ok), "문항만의 S-CVI/Ave"), val = mean(I[ok]), crit = "≥ .90", res = if (.cvPass(mean(I[ok]), .90)) "충족" else "미달"))
                state$cvi <- list(item = L, v = I, crit = cr)
            }

            if (ne > 1) {
                R <- read(o$ess)
                keep <- rowSums(!is.na(R)) > 0
                if (!any(keep)) stop("필수성 평정에 값이 없습니다.")
                R <- R[keep, , drop = FALSE]; L <- lab[keep]
                n <- rowSums(!is.na(R)); a <- rowSums(R >= o$essMin, na.rm = TRUE)
                miss <- miss || any(n < ne); few <- few || any(n < 5)
                V <- (a - n/2)/(n/2)
                cr <- if (o$crit == "exact") .cvrExact(n) else .cvrLawshe(n)
                ok <- .cvPass(V, cr)
                tb <- self$results$cvr
                for (i in seq_along(V)) tb$addRow(rowKey = i, values = list(item = L[i], n = n[i], a = a[i], cvr = V[i],
                    crit = cr[i], res = if (is.na(ok[i])) "" else if (ok[i]) "충족" else "수정·삭제 검토"))
                tb$setNote("f", paste0("CVR = (n − N/2)/(N/2), n = ", o$essMin, "점 이상을 준 전문가 수, N = 전문가 수. 최솟값: ",
                    if (o$crit == "exact") "단측 유의수준 .05의 정확 이항검정(Ayre & Scally, 2014)." else "Lawshe(1975)의 표(표에 없는 전문가 수는 그보다 적은 수의 값)."))
                st$addRow(rowKey = "cvr", values = list(idx = "CVR의 평균 (모든 문항)", val = mean(V), crit = "", res = ""))
                if (any(ok %in% TRUE)) st$addRow(rowKey = "cvr2", values = list(idx = paste0("최솟값을 넘은 ", sum(ok, na.rm = TRUE), "문항의 CVR 평균 (Lawshe의 CVI)"),
                    val = mean(V[ok %in% TRUE]), crit = "", res = ""))
                state$cvr <- list(item = L, v = V, crit = cr)
            }
            if (miss) st$setNote("m", "빠진 평정이 있는 문항은 실제로 평정한 전문가 수로 계산하였다.")
            if (few) st$setNote("n", "전문가가 5명보다 적으면 우연히 일치하기 쉽고 CVR의 최솟값도 없다. 5명 이상을 권장한다.")
            st$setNote("d", "수치는 문항의 관련성만 보여 준다. 내용 영역을 고루 담았는지(대표성)는 이원분류표와 전문가 의견으로 따로 확인한다.")
            self$results$plotImg$setState(state)
        },

        .plot = function(image, ggtheme, theme, ...)
        {
            s <- image$state
            if (is.null(s) || length(s) == 0) return(FALSE)
            d <- do.call(rbind, lapply(names(s), function(z) data.frame(type = if (z == "cvi") "I-CVI" else "CVR",
                item = s[[z]]$item, v = s[[z]]$v, crit = s[[z]]$crit, stringsAsFactors = FALSE)))
            d$item <- factor(d$item, levels = rev(unique(d$item)))
            d$type <- factor(d$type, levels = c("I-CVI", "CVR"))
            d$ok <- !is.na(d$crit) & .cvPass(d$v, d$crit)
            p <- ggplot2::ggplot(d, ggplot2::aes(v, item)) +
                ggplot2::geom_point(ggplot2::aes(x = crit), shape = 124, size = 5, colour = "grey55", na.rm = TRUE) +
                ggplot2::geom_point(ggplot2::aes(shape = ok), size = 3) +
                ggplot2::scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 1), guide = "none") +
                ggplot2::facet_wrap(~type, scales = "free_x") +
                ggplot2::labs(x = "Index (vertical tick = criterion, open circle = below criterion)", y = NULL) + ggtheme +
                ggplot2::theme(panel.spacing.x = ggplot2::unit(1.8, "lines"))
            print(p)
            TRUE
        }
    )
)
