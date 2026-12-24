# 공통 도우미 함수 (설치본에서 복원)

`.alpha` <- function (m) 
{
    m <- as.matrix(m)
    m <- m[stats::complete.cases(m), , drop = FALSE]
    k <- ncol(m)
    if (k < 2 || nrow(m) < 3) 
        return(NA_real_)
    vt <- stats::var(rowSums(m))
    if (is.na(vt) || vt == 0) 
        return(NA_real_)
    (k/(k - 1)) * (1 - sum(apply(m, 2, stats::var))/vt)
}

`.fmt` <- function (x, d = 2) 
formatC(x, format = "f", digits = d)

`.has` <- function (x) 
!is.null(x) && length(x) > 0 && !all(is.na(x)) && nchar(x[1]) > 0

`.itemPars` <- function (data, opts) 
{
    b <- .num(data[[opts$b]])
    n <- length(b)
    a <- if (.has(opts$a)) 
        .num(data[[opts$a]])
    else rep(1, n)
    c <- if (.has(opts$c)) 
        .num(data[[opts$c]])
    else rep(0, n)
    lab <- if (.has(opts$label)) 
        as.character(data[[opts$label]])
    else paste0("item_", seq_len(n))
    keep <- !is.na(b)
    a[is.na(a)] <- 1
    c[is.na(c)] <- 0
    data.frame(item = lab[keep], a = a[keep], b = b[keep], c = c[keep], stringsAsFactors = FALSE)
}

`.num` <- function (x) 
{
    if (is.factor(x)) {
        v <- suppressWarnings(as.numeric(as.character(x)))
        if (all(is.na(v[!is.na(x)]))) 
            v <- as.numeric(x)
        return(v)
    }
    suppressWarnings(as.numeric(x))
}

`.numdf` <- function (df) 
{
    out <- as.data.frame(lapply(df, .num))
    names(out) <- names(df)
    out
}

`.p3` <- function (theta, a, b, c, D = 1) 
c + (1 - c)/(1 + exp(-D * a * (theta - b)))

`.tcc` <- function (theta, a, b, c, D = 1) 
sum(.p3(theta, a, b, c, D))

`.thetaRP` <- function (a, b, c, rp, D = 1) 
{
    out <- b + log((rp - c)/(1 - rp))/(D * a)
    out[rp <= c] <- NA
    out
}

# 다분 문항 DIF: 순서형 로지스틱 회귀(비례 오즈). grp: 0 = 기준, 1 = 초점
`.difOrdinal` <- function (X, grp, type = "both", purify = TRUE, alpha = 0.05, padj = NULL, maxit = 10) 
{
    k <- ncol(X); n <- nrow(X)
    one <- function(j, use) {
        y <- X[[j]]
        s <- rowSums(X[, union(use, j), drop = FALSE])
        s <- as.numeric(scale(s))
        d <- data.frame(y = factor(y, ordered = TRUE), s = s, g = grp)
        fit <- function(fm) suppressWarnings(
            if (nlevels(d$y) == 2) stats::glm(fm, data = d, family = stats::binomial())
            else MASS::polr(fm, data = d, method = "logistic"))
        f0 <- if (type == "nudif") y ~ s + g else y ~ s
        f1 <- if (type == "udif") y ~ s + g else y ~ s * g
        m <- try(list(fit(f0), fit(f1)), silent = TRUE)
        if (inherits(m, "try-error")) return(c(NA, NA, NA))
        L <- vapply(m, function(z) as.numeric(stats::logLik(z)), 0)
        q <- table(d$y)/n
        Ln <- sum(n * q * log(q))
        nk <- function(l) (1 - exp(2 * (Ln - l)/n))/(1 - exp(2 * Ln/n))
        G <- max(0, 2 * (L[2] - L[1]))
        c(G, stats::pchisq(G, if (type == "both") 2 else 1, lower.tail = FALSE), max(0, nk(L[2]) - nk(L[1])))
    }
    use <- seq_len(k); pur <- 0; seen <- list()
    repeat {
        R <- vapply(seq_len(k), one, numeric(3), use = use)
        p <- R[2, ]
        pa <- if (is.null(padj)) p else stats::p.adjust(p, padj)
        dif <- which(!is.na(pa) & pa < alpha)
        new <- setdiff(seq_len(k), dif)
        if (!purify || length(new) < 2 || identical(new, use) || pur >= maxit) break
        use <- new; pur <- pur + 1
    }
    list(Logistik = R[1, ], p.value = p, adjusted.p = pa, deltaR2 = R[3, ], nrPur = pur)
}
