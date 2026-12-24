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
        .init = function() .apaVis(self),
        .v = NULL,

        .two = FALSE,

        .gcoef = function (n1, n2 = 1) 
        {
            v <- private$.v
            if (private$.two) {
                rel <- v[["pr"]]/n1 + v[["pt"]]/n2 + v[["e"]]/(n1 * n2)
                abs <- rel + v[["r"]]/n1 + v[["t"]]/n2 + v[["rt"]]/(n1 * n2)
            }
            else {
                rel <- v[["e"]]/n1
                abs <- rel + v[["r"]]/n1
            }
            c(rel = rel, abs = abs, g = v[["p"]]/(v[["p"]] + rel), phi = v[["p"]]/(v[["p"]] + abs))
        },

        .run0 = function() 
        {
            o <- self$options
            if (is.null(o$person) || is.null(o$facet1) || is.null(o$score)) 
                return()
            private$.two <- two <- !is.null(o$facet2)
            vars <- c(o$person, o$facet1, if (two) o$facet2, o$score)
            d <- jmvcore::naOmit(self$data[, vars])
            df <- data.frame(p = factor(d[[o$person]]), r = factor(d[[o$facet1]]), y = .num(d[[o$score]]))
            if (two) 
                df$t <- factor(d[[o$facet2]])
            df <- df[!is.na(df$y), ]
            if (nlevels(df$r) < 2) 
                stop("국면 1의 수준이 2개 이상이어야 합니다.")
            if (two && nlevels(df$t) < 2) 
                stop("국면 2의 수준이 2개 이상이어야 합니다.")
            if (two) {
                f <- y ~ 1 + (1 | p) + (1 | r) + (1 | t) + (1 | p:r) + (1 | p:t) + (1 | r:t)
            }
            else {
                f <- y ~ 1 + (1 | p) + (1 | r)
            }
            m <- suppressMessages(suppressWarnings(lme4::lmer(f, data = df, REML = TRUE, control = lme4::lmerControl(calc.derivs = FALSE))))
            vc <- as.data.frame(lme4::VarCorr(m))
            v <- setNames(pmax(vc$vcov, 0), vc$grp)
            names(v)[names(v) == "Residual"] <- "e"
            names(v) <- gsub(":", "", names(v))
            private$.v <- v
            np <- nlevels(df$p)
            n1 <- nlevels(df$r)
            n2 <- if (two) 
                nlevels(df$t)
            else 1
            lab <- c(p = paste0(o$person, " (p)"), r = paste0(o$facet1, " (r)"), t = if (two) paste0(o$facet2, 
                " (t)") else NA, pr = "p × r", pt = "p × t", rt = "r × t", e = if (two) "p × r × t, 잔차" else "p × r, 잔차")
            ord <- if (two) 
                c("p", "r", "t", "pr", "pt", "rt", "e")
            else c("p", "r", "e")
            tot <- sum(v[ord])
            tab <- self$results$vc
            for (k in ord) tab$addRow(rowKey = k, values = list(source = lab[[k]], var = v[[k]], pct = 100 * 
                v[[k]]/tot))
            bal <- table(table(df$p, df$r))
            if (length(bal) > 1 || (two && length(table(table(df$p, df$t))) > 1)) 
                tab$setNote("bal", "불균형 자료입니다. 분산성분은 REML 추정값이며, 균형 설계를 가정한 D 연구 결과는 근사값입니다.")
            tab$setNote("note", "모든 국면을 무선·교차로 본 REML 추정값(음수는 0으로 처리).")
            cur <- private$.gcoef(n1, n2)
            self$results$coef$setRow(rowNo = 1, values = list(np = np, n1 = n1, n2 = if (two) n2 else NA, 
                relErr = cur[["rel"]], absErr = cur[["abs"]], g = cur[["g"]], phi = cur[["phi"]]))
            m1 <- o$max1
            m2 <- if (two) 
                o$max2
            else 1
            for (nm in c("dg", "dphi")) {
                t2 <- self$results[[nm]]
                for (j in seq_len(m2)) t2$addColumn(name = paste0("c", j), title = if (two) 
                    as.character(j)
                else "계수", type = "number", format = "zto", superTitle = if (two) 
                    "국면 2 수준 수"
                else NULL)
                for (i in seq_len(m1)) {
                    vals <- list(n1 = i)
                    for (j in seq_len(m2)) {
                        cc <- private$.gcoef(i, j)
                        vals[[paste0("c", j)]] <- if (nm == "dg") 
                          cc[["g"]]
                        else cc[["phi"]]
                    }
                    t2$addRow(rowKey = i, values = vals)
                }
            }
            grid <- expand.grid(n1 = seq_len(m1), n2 = seq_len(m2))
            res <- t(apply(grid, 1, function(z) private$.gcoef(z[[1]], z[[2]])))
            grid <- cbind(grid, res)
            grid$obs <- grid$n1 * grid$n2
            ok <- grid[grid$g >= o$target, ]
            mt <- self$results$meets
            if (nrow(ok) == 0) {
                mt$setNote("none", paste0("주어진 범위에서 G계수 ", o$target, " 이상인 조건이 없습니다."))
            }
            else {
                ok <- ok[order(ok$obs, -ok$g), ]
                ok <- ok[seq_len(min(5, nrow(ok))), ]
                for (i in seq_len(nrow(ok))) mt$addRow(rowKey = i, values = list(n1 = ok$n1[i], n2 = if (two) ok$n2[i] else NA, 
                    obs = ok$obs[i], g = ok$g[i], phi = ok$phi[i]))
                mt$setNote("n", "G계수 기준을 넘는 조건 가운데 1인당 관찰 수(국면 1 × 국면 2)가 적은 순서로 최대 5개.")
            }
            self$results$plot$setState(list(grid = grid, two = two, target = o$target))
        },

        .plot = function (image, ggtheme, theme, ...) 
        {
            s <- image$state
            if (is.null(s)) 
                return(FALSE)
            g <- s$grid
            if (s$two) {
                g$n2f <- factor(g$n2)
                p <- ggplot2::ggplot(g, ggplot2::aes(x = n1, y = g, linetype = n2f, shape = n2f)) + 
                    ggplot2::labs(linetype = "Facet 2 (n)", shape = "Facet 2 (n)")
            }
            else {
                p <- ggplot2::ggplot(g, ggplot2::aes(x = n1, y = g))
            }
            p <- p + ggplot2::geom_line() + ggplot2::geom_point(size = 2) + ggplot2::geom_hline(yintercept = s$target, 
                linetype = "dotted", colour = "grey40") + ggplot2::scale_x_continuous(breaks = sort(unique(g$n1))) + 
                ggplot2::coord_cartesian(ylim = c(0, 1)) + ggplot2::labs(x = "Facet 1 (number of levels)", 
                y = "G coefficient") + ggtheme
            print(p)
            TRUE
        }
    )
)
