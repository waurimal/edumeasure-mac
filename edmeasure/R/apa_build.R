# 논문용 결과 (APA) — EduMeasure 분석별 빌더 (2026-12-13)
# 각 함수는 cn(번호 카운터), r(self$results), o(self$options)를 받아 list(tabs, figs, paras, refs)를 돌려준다.
# 값은 모두 이미 채워진 결과 표(asDF)와 그래프 state에서 꺼낸다(분석을 다시 하지 않음).

.apaOut <- function(tabs = character(), figs = list(), paras = character(), refs = character())
    list(tabs = Filter(Negate(is.null), tabs), figs = Filter(Negate(is.null), figs), paras = paras, refs = refs)

# 방금 만든 표의 번호("표 N")
.apaTabNo <- function(cn, k = 0) paste0("표 ", cn$t - k)
.apaFigNo <- function(cn) paste0("그림 ", cn$f)
# 표를 붙이고 실제로 만들어졌는지 돌려준다
.apaAdd <- function(env, x) { if (is.null(x)) return(FALSE); env$tabs[[length(env$tabs) + 1]] <- x; TRUE }
.apaPct <- function(v) .apaNum(v, 1)
.apaF3z <- function(v) .apaNum(v, 3, FALSE)
.apaKappaWord <- function(k) {   # Landis & Koch (1977)
    if (is.na(k)) return("")
    if (k < 0) "일치가 우연 수준보다 낮은" else if (k <= .20) "미약한(slight)" else if (k <= .40) "보통(fair)" else if (k <= .60) "중간 정도의(moderate)"
    else if (k <= .80) "실질적(substantial)" else "거의 완전한(almost perfect)"
}
.apaIccWord <- function(x) {     # Koo & Li (2016)
    if (is.na(x)) return("") else if (x < .50) "불량한(poor)" else if (x < .75) "보통(moderate)" else if (x < .90) "양호한(good)" else "우수한(excellent)"
}
.apaTri <- function(tb) { d <- .apaDF(tb); if (is.null(d)) return(list()); cs <- names(d)[-1]
    setNames(rep(list(function(v) { x <- suppressWarnings(as.numeric(as.character(v))); ifelse(is.na(x), "", .apaN(x, 2, FALSE)) }), length(cs)), cs) }
.apaCI <- function(lo, hi, lead = FALSE) paste0("[", .apaN(lo, 2, lead), ", ", .apaN(hi, 2, lead), "]")
.apaRowKeys <- function(tb) { k <- try(unlist(tb$rowKeys), silent = TRUE); if (inherits(k, "try-error")) character() else as.character(k) }

# ================================================================ 내용 타당도 지수(CVR·CVI)
.apaBuild_contentval <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); figs <- list(); refs <- character()
    iv <- if (length(o$rel) > 1) .apaDF(r$cvi) else NULL
    rv <- if (length(o$ess) > 1) .apaDF(r$cvr) else NULL
    if (is.null(iv) && is.null(rv)) return(.apaOut())
    bad <- function(d) as.character(d$item[d$res %in% "수정·삭제 검토"])
    f2 <- function(v) .apaN(v, 2, FALSE)
    if (!is.null(iv)) {
        refs <- c(refs, "lynn", "politBeck")
        paras <- c(paras, paste0("검사 내용에 기초한 근거를 얻기 위해 전문가 ", .apaI(max(iv$n)), "명이 ", .apaI(nrow(iv)), "개 문항의 관련성을 평정하였다. ",
            .apaN(o$relMin, if (o$relMin == round(o$relMin)) 0 else 1), "점 이상을 준 전문가의 비율을 문항별 내용 타당도 지수(I-CVI)로, 그 평균을 척도 수준의 지수(S-CVI/Ave)로 삼았다(Polit &amp; Beck, 2006). I-CVI의 기준은 ",
            if (all(iv$n <= 5)) "1.00" else if (all(iv$n > 5)) ".78" else "평정한 전문가가 5명 이하인 문항은 1.00, 6명 이상인 문항은 .78", "로 하였다(Lynn, 1986)."))
        drop <- if (isTRUE(o$kappa)) character() else c("k", "kw")
        if (isTRUE(o$kappa)) refs <- c(refs, "politOwen")
        .apaAdd(E, .apaTab(cn, r$cvi, "문항별 내용 타당도 지수", drop = drop, header = list(item = "문항", n = "전문가 수", a = "관련 있음", icvi = "I-CVI", k = "<i>k</i>*", kw = "<i>k</i>* 해석", crit = "기준", res = "판정"),
            note = paste0("I-CVI = 관련 있다고 평정한 전문가의 비율.", if (isTRUE(o$kappa)) " <i>k</i>* = 우연 일치를 보정한 카파(Polit et al., 2007)." else "")))
        b <- bad(iv); ave <- mean(iv$icvi)
        paras <- c(paras, paste0("I-CVI의 범위는 ", .apaRange(iv$icvi, 2, FALSE), "이었고(", .apaTabNo(cn), "), ",
            if (length(b)) paste0("기준에 미치지 못한 문항은 ", length(b), "개(", .apaList(.apaEsc(b)), ")였다") else "모든 문항이 기준을 충족하였다",
            ". S-CVI/Ave는 ", f2(ave), "로 권장 기준 .90", if (.cvPass(ave, .90)) "을 충족하였다." else "에 미치지 못하였다.",
            if (length(b) && length(b) < nrow(iv)) paste0(" 기준을 충족한 ", nrow(iv) - length(b), "개 문항만으로 계산한 S-CVI/Ave는 ", f2(mean(iv$icvi[!iv$item %in% b])), "였다.") else ""))
    }
    if (!is.null(rv)) {
        refs <- c(refs, "lawshe", if (o$crit == "exact") "ayre")
        cr <- sort(unique(rv$crit[!is.na(rv$crit)]))
        .apaAdd(E, .apaTab(cn, r$cvr, "문항별 내용 타당도 비율", header = list(item = "문항", n = "전문가 수", a = "필수적", cvr = "CVR", crit = "최솟값", res = "판정"),
            note = paste0("최솟값은 ", if (o$crit == "exact") "정확 이항검정(Ayre &amp; Scally, 2014)" else "Lawshe(1975)", "의 기준이다.")))
        b <- bad(rv)
        paras <- c(paras, paste0("문항의 필수성은 전문가 ", .apaI(max(rv$n)), "명의 평정으로 내용 타당도 비율(CVR; Lawshe, 1975)을 구하여 검토하였다. CVR의 범위는 ", .apaRange(rv$cvr, 2, FALSE), "이었다(", .apaTabNo(cn), "). ",
            if (length(cr) == 0) "전문가가 5명보다 적어 최솟값 기준은 적용하지 않았다." else paste0("전문가 수에 따른 최솟값 ", paste(f2(cr), collapse = ", "),
                if (o$crit == "exact") "(Ayre &amp; Scally, 2014)" else "", if (length(b)) paste0("에 미치지 못한 문항은 ", length(b), "개(", .apaList(.apaEsc(b)), ")였다.") else "을 모든 문항이 충족하였다.")))
    }
    paras <- c(paras, "[전문가의 전공·경력과 선정 이유, 전문가 의견에 따라 수정하거나 삭제한 문항과 그 까닭을 여기에 적는다.]")
    st <- .apaImgState(r$plotImg)
    if (!is.null(st)) figs[[1]] <- .apaFigState(".plot", st, cn$fig(), "문항별 내용 타당도 지표", note = "세로 표시는 기준, 빈 원은 기준에 미치지 못한 문항이다.")
    .apaOut(E$tabs, figs, paras, refs)
}

# ================================================================ G 연구·D 연구
.apaBuild_gstudy <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); figs <- list(); refs <- c("brennan", "shavelsonWebb")
    vc <- .apaDF(r$vc); cf <- .apaDF(r$coef); ds <- .apaDF(r$design)
    if (is.null(vc) || is.null(cf) || is.null(ds)) return(.apaOut())
    fc <- ds[-1, , drop = FALSE]; k <- nrow(fc); fx <- fc$kind == "고정"; ns <- fc$struct != "교차"
    des <- sub("\\..*$", "", sub("^설계: ", "", r$design$notes[["d"]]$note))
    one <- paste0(.apaEsc(fc$name), "(", fc$sym, ", ", .gtN(fc$n), "수준", ifelse(ns, paste0(", ", fc$struct), ""), ifelse(fx, ", 고정", ""), ")")
    paras <- c(paras, paste0("측정 대상(p)인 ", .apaEsc(o$person), " ", .apaI(cf$np[1]), "명과 국면 ", paste(one, collapse = ", "), "의 점수를 ", des, " 설계로 보고 일반화가능도 분석을 하였다(Brennan, 2001; Shavelson &amp; Webb, 1991). ",
        "분산성분은 R의 lme4 패키지로 REML 추정하였고, 음수 추정값은 0으로 두었다."))
    if (.apaAdd(E, .apaTab(cn, r$vc, "분산성분 추정값(G 연구)", header = list(source = "분산원", var = "분산성분", sd = "표준편차", pct = "비율(%)"),
        fmt = list(var = function(v) .apaNum(v, 3), sd = function(v) .apaNum(v, 3), pct = .apaPct), note = paste0("설계: ", des, ". 점수 하나를 기준으로 모든 효과를 무선으로 본 REML 추정값이다. 음수 추정값은 0으로 두었다.")))) {
        pp <- vc$pct[1]; oth <- vc[-1, , drop = FALSE]; w <- which.max(oth$pct)
        paras <- c(paras, paste0("분산성분을 추정한 결과(", .apaTabNo(cn), "), 측정 대상(p)의 분산이 전체의 ", .apaN(pp, 1), "%였다. 측정 대상 외의 분산원 가운데 가장 큰 것은 ",
            .apaEsc(oth$source[w]), "(", .apaN(oth$pct[w], 1), "%)였다."))
    }
    if (any(fx)) .apaAdd(E, .apaTab(cn, r$vcFixed, "고정 국면을 반영한 분산성분", fmt = list(var = function(v) .apaNum(v, 3), pct = .apaPct), note = "고정 국면의 수준에 걸쳐 평균한 점수를 기준으로 한 값이다."))
    .apaAdd(E, .apaTab(cn, r$coef, "일반화가능도 계수", header = list(cond = "조건", np = "측정 대상 수", n1 = "국면 1 수준", n2 = "국면 2 수준", n3 = "국면 3 수준",
        relErr = "상대오차 분산", absErr = "절대오차 분산", g = "G계수", phi = "Φ계수"), fmt = list(n1 = .gtNa, n2 = .gtNa, n3 = .gtNa, relErr = function(v) .apaNum(v, 3), absErr = function(v) .apaNum(v, 3))))
    paras <- c(paras, paste0("현재 설계에서 상대적 결정에 쓰는 G계수는 ", .apaN(cf$g[1], 2, FALSE), ", 절대적 결정에 쓰는 Φ계수는 ", .apaN(cf$phi[1], 2, FALSE), "였다(", .apaTabNo(cn), ").",
        if (any(fx)) paste0(" 고정 국면(", paste(.apaEsc(fc$name[fx]), collapse = ", "), ")에 대해서는 분석에 쓴 수준에만 이 결과를 적용할 수 있다.") else ""))
    if (isTRUE(o$detail)) .apaAdd(E, .apaTab(cn, r$detail, "오차 분산의 계산 과정", fmt = list(var = function(v) .apaNum(v, 3), div = .gtNa, ratio = function(v) .apaNum(v, 3))))
    dn <- paste0("행은 국면 1", if (k > 1) ", 열은 국면 2" else "", "의 수준 수이다."); nf <- list(n1 = .gtNa, n3 = .gtNa)
    .apaAdd(E, .apaTab(cn, r$dg, "D 연구: 국면 수준 수에 따른 G계수", note = dn, fmt = nf))
    if (isTRUE(o$showPhi)) .apaAdd(E, .apaTab(cn, r$dphi, "D 연구: 국면 수준 수에 따른 Φ계수", note = dn, fmt = nf))
    mt <- .apaDF(r$meets); ph <- identical(o$coefType, "phi"); nm <- if (ph) "Φ계수" else "G계수"
    if (!is.null(mt)) {
        q <- vapply(seq_len(k), function(i) paste0(.apaEsc(fc$name[i]), " ", .gtN(mt[[paste0("n", i)]][1]), "수준"), "")
        paras <- c(paras, paste0("D 연구 결과, ", nm, " ", .apaN(o$target, 2, FALSE), " 이상을 얻는 가장 경제적인 조건은 ", paste(q, collapse = ", "), "(1인당 관찰 ", .gtN(mt$obs[1]), "회)으로, 이때 G계수는 ",
            .apaN(mt$g[1], 2, FALSE), ", Φ계수는 ", .apaN(mt$phi[1], 2, FALSE), "였다."))
    } else paras <- c(paras, paste0("D 연구에서 살펴본 범위 안에서는 ", nm, " ", .apaN(o$target, 2, FALSE), " 이상을 얻는 조건이 없었다."))
    st <- .apaImgState(r$plot); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plot", st, cn$fig(), paste0("국면 수준 수에 따른 ", nm, "(D 연구)"),
        note = paste0("점선은 목표 ", nm, "이다."))
    .apaOut(E$tabs, figs, paras, refs)
}
.gtNa <- function(v) .gtN(as.numeric(v))

# ================================================================ 채점자 일치도
.apaBuild_agreement <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); refs <- c("landis")
    pr <- .apaDF(r$pairs)
    if (is.null(pr)) return(.apaOut())
    wt <- if (o$weight == "equal") "선형" else "이차"
    .apaAdd(E, .apaTab(cn, r$pairs, "기준 채점자와의 채점 일치도", header = list(comp = "비교 채점자", n = "<i>n</i>", exact = "정확 일치(%)", adj = "인접 일치(%)",
        kappa = "κ", wkappa = "가중 κ"), fmt = list(exact = .apaPct, adj = .apaPct),
        note = paste0("기준 채점자: ", .apaEsc(o$ref), ". 인접 일치는 점수 차가 ", o$adj, "점 이하인 비율이다. 가중 κ는 ", wt, " 가중치를 썼다.")))
    s <- paste0(.apaEsc(pr$comp), "의 정확 일치율은 ", .apaN(pr$exact, 1), "%, 인접 일치율은 ", .apaN(pr$adj, 1), "%였고, 가중 κ = ",
        .apaN(pr$wkappa, 2, FALSE), "로 ", vapply(pr$wkappa, .apaKappaWord, ""), " 일치를 보였다")
    paras <- c(paras, paste0("기준 채점자(", .apaEsc(o$ref), ")와 비교 채점자의 채점 일치도를 정확 일치율, 인접 일치율, Cohen의 κ와 가중 κ로 살펴보았다(", .apaTabNo(cn), "). ",
        paste(s, collapse = "; "), ". κ의 해석은 Landis와 Koch(1977)의 기준을 따랐다."))
    bt <- .apaDF(r$bias)
    if (!is.null(bt)) {
        .apaAdd(E, .apaTab(cn, r$bias, "채점자 간 평균 차이(관대화·엄격화)", header = list(comp = "비교 채점자", mref = "기준 평균", mcomp = "비교 평균", diff = "차이",
            t = "<i>t</i>", d = "<i>d</i>"), note = "차이 = 비교 채점자 평균 − 기준 채점자 평균(대응표본 <i>t</i> 검정). <i>d</i> = 차이 평균 / 차이 표준편차."))
        s <- vapply(seq_len(nrow(bt)), function(i) paste0(.apaEsc(bt$comp[i]), "는 기준 채점자보다 평균 ", .apaN(abs(bt$diff[i])), "점 ",
            if (bt$diff[i] >= 0) "높게" else "낮게", " 채점하였고, <i>t</i>(", .apaI(bt$df[i]), ") = ", .apaN(bt$t[i]), ", ", .apaPtxt(bt$p[i]),
            ", <i>d</i> = ", .apaN(bt$d[i]), if (!is.na(bt$p[i]) && bt$p[i] < .05) paste0("로 유의한 ", if (bt$diff[i] >= 0) "관대화" else "엄격화", " 경향이 있었다") else "로 차이가 유의하지 않았다"), "")
        paras <- c(paras, paste0("채점자 간 평균 차이를 대응표본 <i>t</i> 검정으로 확인한 결과(", .apaTabNo(cn), "), ", paste(s, collapse = "; "), "."))
    }
    ic <- .apaDF(r$icctab)
    if (!is.null(ic)) {
        refs <- c(refs, "shrout", "koo")
        .apaAdd(E, .apaTab(cn, r$icctab, "급내상관계수(ICC)", header = list(type = "형태", desc = "모형", icc = "ICC", f = "<i>F</i>", df1 = "<i>df</i><sub>1</sub>",
            df2 = "<i>df</i><sub>2</sub>", lo = "하한", hi = "상한"), note = "Shrout와 Fleiss(1979)의 분류. 95% 신뢰구간."))
        k <- which(ic$type == "ICC(2,1)")[1]
        if (!is.na(k)) paras <- c(paras, paste0("전체 채점자의 급내상관계수(2요인 무선, 절대 일치, 단일 측정)는 ICC(2,1) = ", .apaN(ic$icc[k], 2, FALSE), ", 95% CI ",
            .apaCI(ic$lo[k], ic$hi[k]), "로 Koo와 Li(2016)의 기준에서 ", .apaIccWord(ic$icc[k]), " 신뢰도에 해당하였다(", .apaTabNo(cn), ")."))
    }
    .apaOut(E$tabs, list(), paras, refs)
}

# ================================================================ CFA 타당도·측정동일성
.apaBuild_cfavalid <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); refs <- c("rosseel", "huBentler")
    ft <- .apaDF(r$fit)
    if (is.null(ft)) return(.apaOut())
    est <- if (o$estimator == "MLR") "강건 최대우도(MLR)" else "최대우도(ML)"
    paras <- c(paras, paste0("측정 모형의 구인 타당도를 확인적 요인분석으로 검증하였다. 추정에는 R의 lavaan 패키지(Rosseel, 2012)와 ", est,
        " 추정법을 사용하였고, 적합도는 χ², CFI, TLI, RMSEA, SRMR로 평가하였다(Hu &amp; Bentler, 1999)."))
    .apaAdd(E, .apaTab(cn, r$fit, "확인적 요인분석 모형의 적합도", header = list(model = "모형", chisq = "χ²", rlo = "하한", rhi = "상한"),
        fmt = list(cfi = .apaF3z, tli = .apaF3z, rmsea = .apaF3z, rlo = .apaF3z, rhi = .apaF3z, srmr = .apaF3z),
        note = paste0(if (o$estimator == "MLR") "χ²·CFI·TLI·RMSEA는 척도 보정 값이다. " else "", "RMSEA의 신뢰구간은 90%이다.")))
    f1 <- ft[1, ]
    good <- !is.na(f1$cfi) && f1$cfi >= .95 && !is.na(f1$rmsea) && f1$rmsea <= .06 && (is.na(f1$srmr) || f1$srmr <= .08)
    ok <- !is.na(f1$cfi) && f1$cfi >= .90 && !is.na(f1$rmsea) && f1$rmsea <= .08
    paras <- c(paras, paste0(.apaEsc(f1$model), "의 적합도는 χ²(", .apaI(f1$df), ") = ", .apaN(f1$chisq), ", ", .apaPtxt(f1$p), ", CFI = ", .apaN(f1$cfi, 3, FALSE),
        ", TLI = ", .apaN(f1$tli, 3, FALSE), ", RMSEA = ", .apaN(f1$rmsea, 3, FALSE), " [", .apaN(f1$rlo, 3, FALSE), ", ", .apaN(f1$rhi, 3, FALSE), "], SRMR = ", .apaN(f1$srmr, 3, FALSE),
        "로 ", if (good) "양호하였다" else if (ok) "수용할 만한 수준이었다" else "좋지 않았다", "(", .apaTabNo(cn), ")."))
    cp <- .apaDF(r$comp)
    if (!is.null(cp) && nrow(ft) > 1)
        paras <- c(paras, paste0("모든 문항을 한 요인으로 묶은 1요인 모형과 비교하면 Δχ²(", .apaI(cp$ddf[1]), ") = ", .apaN(cp$dchisq[1]), ", ", .apaPtxt(cp$p[1]), "로 ",
            if (!is.na(cp$p[1]) && cp$p[1] < .05) paste0(.apaEsc(f1$model), "이 유의하게 더 적합하였다.") else "두 모형의 차이가 유의하지 않았다."))
    ld <- .apaDF(r$loads)
    if (!is.null(ld)) {
        .apaAdd(E, .apaTab(cn, r$loads, "표준화 요인부하량", header = list(factor = "요인", item = "문항", est = "λ", se = "<i>SE</i>", r2 = "<i>R</i><sup>2</sup>")))
        paras <- c(paras, paste0("표준화 요인부하량은 ", .apaRange(ld$est, 2, FALSE), "였", if (all(ld$est >= .50, na.rm = TRUE)) "으며 모두 .50 이상이었다" else
            paste0("으며, .50 미만인 문항은 ", .apaList(.apaEsc(ld$item[ld$est < .50])), "였다"), "(", .apaTabNo(cn), ")."))
    }
    cv <- .apaDF(r$conv)
    if (!is.null(cv)) {
        refs <- c(refs, "fornell")
        .apaAdd(E, .apaTab(cn, r$conv, "수렴 타당도와 신뢰도", header = list(factor = "요인", k = "문항 수", alpha = "α"),
            note = "AVE = 평균분산추출, CR = 개념 신뢰도. 기준: AVE ≥ .50, CR ≥ .70(Fornell &amp; Larcker, 1981)."))
        bad <- cv$factor[cv$ave < .50 | cv$cr < .70]
        paras <- c(paras, paste0("수렴 타당도를 보면 AVE는 ", .apaRange(cv$ave, 2, FALSE), ", CR은 ", .apaRange(cv$cr, 2, FALSE), "였다(", .apaTabNo(cn), "). ",
            if (length(bad) == 0) "모든 요인이 AVE .50, CR .70 기준을 충족하여 수렴 타당도가 지지되었다(Fornell &amp; Larcker, 1981)."
            else paste0(.apaList(.apaEsc(bad)), " 요인은 기준(AVE ≥ .50, CR ≥ .70)에 미치지 못하였다.")))
    }
    fl <- .apaDF(r$fl)
    if (!is.null(fl)) {
        .apaAdd(E, .apaTab(cn, r$fl, "Fornell-Larcker 판별 타당도 기준", header = list(factor = ""), fmt = .apaTri(r$fl), note = "대각선은 √AVE, 대각선 아래는 요인 간 상관이다."))
        nt <- try(r$fl$notes, silent = TRUE)
        msg <- if (!inherits(nt, "try-error") && !is.null(nt$fl)) nt$fl$note else ""
        paras <- c(paras, paste0("판별 타당도를 Fornell–Larcker 기준으로 확인한 결과(", .apaTabNo(cn), "), ",
            if (grepl("지지", msg)) "모든 요인 쌍에서 √AVE가 요인 간 상관보다 커 판별 타당도가 지지되었다." else paste0(.apaEsc(sub("^√AVE ≤ \\|상관\\|인 쌍: ", "", sub(" → .*$", "", msg))), " 요인 쌍에서 요인 간 상관이 √AVE 이상이어서 판별 타당도를 검토할 필요가 있었다.")))
    }
    ht <- .apaDF(r$ht)
    if (!is.null(ht)) {
        refs <- c(refs, "henseler")
        .apaAdd(E, .apaTab(cn, r$ht, "HTMT 비율", header = list(factor = ""), fmt = .apaTri(r$ht), note = "기준: HTMT &lt; .85(엄격) 또는 &lt; .90(Henseler et al., 2015)."))
        v <- suppressWarnings(as.numeric(unlist(ht[, -1]))); v <- v[is.finite(v)]
        if (length(v) > 0) paras <- c(paras, paste0("HTMT 비율은 ", .apaRange(v, 2, FALSE), "로 ", if (max(v) < .85) "모두 .85 미만이었다" else if (max(v) < .90) "엄격한 기준 .85는 넘는 쌍이 있으나 모두 .90 미만이었다" else "일부 쌍이 .90 이상이었다",
            "(Henseler et al., 2015; ", .apaTabNo(cn), ")."))
    }
    iv <- .apaDF(r$inv)
    if (!is.null(iv)) {
        refs <- c(refs, "chen", "cheung", "byrne")
        .apaAdd(E, .apaTab(cn, r$inv, "집단 간 측정동일성 검증", header = list(model = "모형", chisq = "χ²", dchisq = "Δχ²", ddf = "Δ<i>df</i>"),
            fmt = list(cfi = .apaF3z, rmsea = .apaF3z, srmr = .apaF3z, dcfi = .apaF3z, drmsea = .apaF3z),
            note = paste0("각 모형은 바로 앞 단계 모형과 비교하였다. 판정: ΔCFI ≥ −", o$dcfi, "이고 ΔRMSEA ≤ ", o$drmsea, "이면 지지(Chen, 2007; Cheung &amp; Rensvold, 2002).")))
        s <- character()
        for (i in seq_len(nrow(iv))) if (!is.na(iv$dcfi[i]))
            s <- c(s, paste0(.apaEsc(iv$model[i]), "은 ΔCFI = ", .apaN(iv$dcfi[i], 3, FALSE), ", ΔRMSEA = ", .apaN(iv$drmsea[i], 3, FALSE), "로 ", if (iv$judge[i] == "지지") "지지되었다" else "기각되었다"))
        paras <- c(paras, paste0("집단 간 측정동일성을 형태, 측정단위, 절편 동일성 순으로 검증하였다(", .apaTabNo(cn), "). 형태 동일성 모형의 적합도는 CFI = ", .apaN(iv$cfi[1], 3, FALSE),
            ", RMSEA = ", .apaN(iv$rmsea[1], 3, FALSE), "였다. χ² 차이 검정은 표본 크기에 민감하므로 ΔCFI와 ΔRMSEA를 기준으로 판단하였다(Chen, 2007; Cheung &amp; Rensvold, 2002). ",
            paste(s, collapse = "; "), "."))
        if (any(grepl("^부분", iv$model))) paras[length(paras)] <- paste0(paras[length(paras)], " 부분 동일성 모형은 일부 모수의 동일성 제약을 풀어 추정하였다(Byrne et al., 1989).")
    }
    .apaOut(E$tabs, list(), paras, refs)
}

# ================================================================ 고전 문항분석
.apaBuild_itemanalysis <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); figs <- list(); refs <- c("cronbach", "ebel")
    sm <- .apaDF(r$summary); it <- .apaDF(r$itab)
    if (is.null(sm) || is.null(it)) return(.apaOut())
    .apaAdd(E, .apaTab(cn, r$summary, "검사 총점의 기술통계와 신뢰도", header = list(n = "<i>N</i>", k = "문항 수", mean = "<i>M</i>", sd = "<i>SD</i>", alpha = "α", sem = "<i>SEM</i>"),
        note = "α = Cronbach α(0/1 문항이면 KR-20과 같다). <i>SEM</i> = <i>SD</i> × √(1 − α)."))
    paras <- c(paras, paste0("응답자 ", .apaI(sm$n[1]), "명의 ", .apaI(sm$k[1]), "문항 응답으로 고전검사이론 문항분석을 하였다. 총점의 평균은 ", .apaN(sm$mean[1]), "(<i>SD</i> = ", .apaN(sm$sd[1]),
        "), 내적 일관성 신뢰도는 α = ", .apaN(sm$alpha[1], 2, FALSE), "(Cronbach, 1951), 측정의 표준오차는 ", .apaN(sm$sem[1]), "였다(", .apaTabNo(cn), ")."))
    .apaAdd(E, .apaTab(cn, r$itab, "문항 난이도·변별도와 판정", drop = "n", header = list(item = "문항", p = "<i>p</i>", pu = "상위", pl = "하위", D = "<i>D</i>", rpb = "수정 <i>r</i>",
        adel = "제외 시 α", judge = "판정"),
        note = paste0("<i>p</i> = 정답률(부분점수 문항은 만점 대비 평균), 상위·하위 = 총점 상·하위 ", round(100 * o$prop), "% 집단의 정답률, <i>D</i> = 상위 − 하위, 수정 <i>r</i> = 해당 문항을 뺀 총점과의 상관. ",
            "판정: 우수 = ", .apaN(o$pMin, 2, FALSE), " ≤ <i>p</i> ≤ ", .apaN(o$pMax, 2, FALSE), "이고 <i>D</i>와 수정 <i>r</i>이 ", .apaN(o$dGood, 2, FALSE), " 이상, 반드시 검토 = <i>D</i> 또는 수정 <i>r</i>이 음수.")))
    j <- as.character(it$judge)
    lst <- function(lb) { x <- as.character(it$item[j == lb]); if (length(x)) paste0(lb, " ", length(x), "개(", if (length(x) > 8) paste0(paste(.apaEsc(x[1:8]), collapse = ", "), " 등") else paste(.apaEsc(x), collapse = ", "), ")") else NULL }
    parts <- Filter(Negate(is.null), lapply(c("우수", "검토 필요", "제거 고려", "반드시 검토"), lst))
    paras <- c(paras, paste0("문항 난이도(<i>p</i>)는 ", .apaRange(it$p, 2, FALSE), ", 상·하위 ", round(100 * o$prop), "% 집단으로 구한 변별도(<i>D</i>)는 ", .apaRange(it$D, 2, FALSE),
        ", 수정 문항-총점 상관은 ", .apaRange(it$rpb, 2, FALSE), "였다(", .apaTabNo(cn), "). 변별도의 해석은 Ebel과 Frisbie(1991)를 참고하였다. 판정 결과는 ", paste(parts, collapse = ", "), "였다."))
    if (any(j == "반드시 검토")) paras <- c(paras, paste0("반드시 검토 문항(", .apaList(.apaEsc(as.character(it$item[j == "반드시 검토"]))), ")은 변별도 또는 문항-총점 상관이 음수이므로 정답 키 오류나 문항 결함을 먼저 확인해야 한다."))
    keys <- try(r$iccs$itemKeys, silent = TRUE)
    if (!inherits(keys, "try-error") && length(keys) > 0) {
        st <- .apaImgState(r$iccs$get(key = keys[[1]]))
        if (!is.null(st)) figs[[1]] <- .apaFigState(".plotIcc", st, cn$fig(), paste0(.apaEsc(keys[[1]]), "의 경험적 문항특성곡선"),
            note = paste0("가로축은 총점 기준 능력 집단(1 = 가장 낮음)이다.", if (o$chance > 0) " 점선은 추측 확률이다." else ""))
    }
    .apaOut(E$tabs, figs, paras, refs)
}

# ================================================================ DIF 분석
.apaBuild_difanalysis <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); figs <- list(); poly <- identical(o$itemType, "poly"); refs <- if (poly) character() else c("magisDif")
    mh <- .apaDF(r$mhtab); lr <- .apaDF(r$lrtab)
    if (is.null(mh) && is.null(lr)) return(.apaOut())
    info <- ""
    nt <- try((if (!is.null(mh)) r$mhtab else r$lrtab)$notes$g$note, silent = TRUE)
    if (!inherits(nt, "try-error") && !is.null(nt)) info <- nt
    pa <- if (o$padjust == "none") "" else paste0(" 다중비교는 ", o$padjust, " 방법으로 보정하였다.")
    paras <- c(paras, paste0("집단 변수 ", .apaEsc(o$group), "에 따른 차별기능문항(DIF)을 ", if (identical(o$itemType, "poly")) "R의 MASS 패키지로 순서형 로지스틱 회귀(비례 오즈 모형)를 적합하여" else "R의 difR 패키지(Magis et al., 2010)로", " 분석하였다", if (nzchar(info)) paste0("(", sub(", 초점", "; 초점", gsub(" \\(n = ([0-9]+)\\)", ", <i>n</i> = \\1", .apaEsc(sub("\\.$", "", info)))), ")") else "", ".",
        if (o$purify) " 매칭 점수는 DIF 문항을 반복해 빼는 정화 절차로 구하였다." else "", pa))
    if (!is.null(mh)) {
        refs <- c(refs, "hollandThayer", "dorans", "zieky")
        .apaAdd(E, .apaTab(cn, r$mhtab, "Mantel-Haenszel DIF 분석 결과", drop = "flag", header = list(item = "문항", stat = "MH χ²", padj = "보정 <i>p</i>", alpha = "α<sub>MH</sub>",
            delta = "MH D-DIF", ets = "ETS 등급"),
            note = "MH D-DIF = −2.35 ln(α<sub>MH</sub>); 음수면 초점 집단에 불리하다. ETS 등급: A |Δ| &lt; 1, B 1 ≤ |Δ| &lt; 1.5, C |Δ| ≥ 1.5(Dorans &amp; Holland, 1993; Zieky, 1993)."))
        sig <- mh$flag %in% "*"
        cC <- as.character(mh$item[sig & mh$ets == "C"]); cB <- as.character(mh$item[sig & mh$ets == "B"])
        paras <- c(paras, paste0("Mantel-Haenszel 방법(Holland &amp; Thayer, 1988)으로 분석한 결과(", .apaTabNo(cn), "), ",
            if (!any(sig)) "유의한 DIF를 보인 문항은 없었다." else paste0(sum(sig), "개 문항(", .apaList(.apaEsc(as.character(mh$item[sig]))), ")이 유의하였다. ETS 분류로 C급(큰 DIF)은 ",
                if (length(cC)) .apaList(.apaEsc(cC)) else "없었고", if (length(cC)) ", " else ", ", "B급(중간 DIF)은 ", if (length(cB)) .apaList(.apaEsc(cB)) else "없었다", if (length(cB)) "였다." else ".")))
        st <- .apaImgState(r$plot); if (!is.null(st)) figs[[1]] <- .apaFigState(".plot", st, cn$fig(), "문항별 MH D-DIF",
            note = "점선은 ETS 기준 ±1, 파선은 ±1.5이다. 채운 점은 유의한 문항이다.")
    }
    if (!is.null(lr)) {
        refs <- c(refs, if (!poly) "swaminathan", "jodoin")
        crit <- if (o$r2crit == "ZT") "Zumbo–Thomas 기준(A &lt; .13 ≤ B &lt; .26 ≤ C)" else "Jodoin–Gierl 기준(A &lt; .035 ≤ B &lt; .07 ≤ C)"
        .apaAdd(E, .apaTab(cn, r$lrtab, if (poly) "순서형 로지스틱 회귀 DIF 분석 결과" else "로지스틱 회귀 DIF 분석 결과", drop = "flag", header = list(item = "문항", stat = "LR χ²", padj = "보정 <i>p</i>", r2 = "Δ<i>R</i><sup>2</sup>", cls = "효과 크기"),
            fmt = list(r2 = .apaF3z), note = paste0("Δ<i>R</i><sup>2</sup> = Nagelkerke <i>R</i><sup>2</sup> 증가분. 효과 크기 분류: ", crit, " (Jodoin &amp; Gierl, 2001).")))
        sig <- lr$flag %in% "*"; big <- !grepl("^A", lr$cls)
        typ <- switch(o$lrType, both = "균일·비균일 DIF를 함께", udif = "균일 DIF를", nudif = "비균일 DIF를")
        paras <- c(paras, paste0(if (poly) "순서형 로지스틱 회귀로 " else "로지스틱 회귀 방법(Swaminathan &amp; Rogers, 1990)으로 ", typ, " 검정한 결과(", .apaTabNo(cn), "), ",
            if (!any(sig)) "유의한 문항은 없었다" else paste0(sum(sig), "개 문항(", .apaList(.apaEsc(as.character(lr$item[sig]))), ")이 유의하였다"),
            ". 효과 크기(Δ<i>R</i><sup>2</sup>)는 ", .apaRange(lr$r2, 3, FALSE), "였고, ",
            if (any(big)) paste0("B급 이상인 문항은 ", .apaList(.apaEsc(as.character(lr$item[big]))), "였다.") else "모든 문항이 A급(무시할 만한 크기)이었다."))
    }
    paras <- c(paras, "통계적으로 유의하면서 효과 크기도 큰 문항은 내용 전문가가 문항 내용을 검토하여 편향 여부를 판단해야 한다.")
    .apaOut(E$tabs, figs, paras, refs)
}

# ================================================================ IRT 모형 비교
.apaBuild_irtcompare <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); figs <- list(); refs <- c("chalmers")
    cp <- .apaDF(r$comp)
    if (is.null(cp)) return(.apaOut())
    keys <- .apaRowKeys(r$comp); if (length(keys) != nrow(cp)) keys <- c("first", "second", "third")[seq_len(nrow(cp))]
    choice <- o$type == "choice"; poly <- o$type != "dich"
    rk <- switch(o$report, bic = keys[which.min(cp$bic)], aic = keys[which.min(cp$aic)], o$report)
    if (!(rk %in% keys)) rk <- keys[which.min(cp$bic)]
    nm <- as.character(cp$model[match(rk, keys)])
    thd <- .apaDF(r$theta)
    paras <- c(paras, paste0(if (!is.null(thd)) paste0("응답자 ", .apaI(thd$n[1]), "명의 ") else "", length(o$items), "문항 ", if (choice) "선다형" else if (poly) "다분" else "이분",
        " 응답에 ", .apaList(.apaEsc(as.character(cp$model))), " 모형을 적합하고 비교하였다. 모수는 R의 mirt 패키지(Chalmers, 2012)로 EM 알고리즘을 써서 추정하였다."))
    .apaAdd(E, .apaTab(cn, r$comp, "IRT 모형 비교", header = list(model = "모형", npar = "모수 수", ll = "로그우도", chisq = "χ²"),
        note = if (choice) "χ²는 2PL-NLM과 3PL-NLM의 우도비 검정이다. NRM은 내재 로짓 모형과 위계 관계가 아니다." else if (poly) "χ²는 바로 앞 모형과의 우도비 검정이다. GRM은 PCM·GPCM과 위계 관계가 아니어서 검정하지 않았다." else "χ²는 바로 앞 모형과의 우도비 검정이다."))
    s <- character()
    for (i in seq_len(nrow(cp))) if (!is.na(cp$chisq[i]))
        s <- c(s, paste0(.apaEsc(cp$model[i]), " 모형은 앞 모형보다 χ²(", .apaI(cp$df[i]), ") = ", .apaN(cp$chisq[i]), ", ", .apaPtxt(cp$p[i]), "로 ",
            if (!is.na(cp$p[i]) && cp$p[i] < .05) "유의하게 더 적합하였다" else "유의하게 더 적합하지 않았다"))
    ba <- as.character(cp$model[which.min(cp$aic)]); bb <- as.character(cp$model[which.min(cp$bic)])
    paras <- c(paras, paste0("모형을 비교한 결과(", .apaTabNo(cn), "), ", if (length(s)) paste0(paste(s, collapse = "; "), ". ") else "",
        "AIC는 ", .apaEsc(ba), ", BIC는 ", .apaEsc(bb), " 모형에서 가장 작았다. 이에 따라 ", .apaEsc(nm), " 모형을 기준 모형으로 삼았다."))
    m2 <- .apaDF(r$m2tab)
    if (!is.null(m2) && any(!is.na(m2$stat))) {
        refs <- c(refs, "maydeu")
        st <- if (poly) "<i>C</i><sub>2</sub>" else "<i>M</i><sub>2</sub>"
        .apaAdd(E, .apaTab(cn, r$m2tab, "모형 적합도", header = list(model = "모형", stat = st), fmt = list(rmsea = .apaF3z, srmsr = .apaF3z, cfi = .apaF3z, tli = .apaF3z),
            note = paste0(st, "는 제한정보 적합도 통계량이다(Maydeu-Olivares &amp; Joe, 2014).")))
        k <- match(nm, m2$model)
        if (!is.na(k) && !is.na(m2$stat[k])) paras <- c(paras, paste0(.apaEsc(nm), " 모형의 적합도는 ", st, "(", .apaI(m2$df[k]), ") = ", .apaN(m2$stat[k]), ", ", .apaPtxt(m2$p[k]),
            ", RMSEA = ", .apaN(m2$rmsea[k], 3, FALSE), ", SRMSR = ", .apaN(m2$srmsr[k], 3, FALSE), ", CFI = ", .apaN(m2$cfi[k], 3, FALSE), "였다(", .apaTabNo(cn), ")."))
    }
    pt <- try(r$pars$get(key = rk), silent = TRUE)
    pd <- if (inherits(pt, "try-error")) NULL else .apaFromTable(pt, drop = if (poly && !(grepl("RSM|NRM|NLM", nm))) c("se_a", paste0("se_b", 1:20)) else character())
    if (!is.null(pd)) {
        hdr <- attr(pd, "header"); hdr[1] <- "문항"
        hdr <- ifelse(hdr %in% c("a", "b", "c"), paste0("<i>", hdr, "</i>"), sub("^b([0-9]+)$", "<i>b</i><sub>\\1</sub>", hdr))
        sp <- NULL; note <- if (grepl("RSM|NRM|NLM", nm)) (if (nm == "RSM") "<i>b</i> = 문항 위치, τ = 모든 문항에 공통인 범주 경계 간격." else if (choice && nm != "NRM") "<i>a</i>·<i>b</i> = 정답에 대한 변별도와 난이도, 이어지는 열은 오답지별 기울기(λ)와 절편(ζ)이다." else "범주별 기울기와 절편이며 문항마다 합이 0이다.") else paste0("IRT 모수화(", if (poly) "<i>a</i> = 변별도, <i>b<sub>k</sub></i> = 범주 경계" else "<i>a</i> = 변별도, <i>b</i> = 난이도", if (grepl("3PL|4PL", nm)) ", <i>c</i> = 추측도" else "", if (nm == "4PL") ", <i>d</i> = 위 점근선" else "", "). 능력 척도는 <i>N</i>(0, 1)로 고정하였다.")
        ft <- try(r$ifit$get(key = rk), silent = TRUE)
        fd <- if (isTRUE(o$itemfit) && !inherits(ft, "try-error")) .apaDF(ft) else NULL
        if (!is.null(fd)) {
            n0 <- ncol(pd); pd$sx2 <- .apaN(fd$sx2[match(pd$item, fd$item)]); pd$sdf <- .apaI(fd$df[match(pd$item, fd$item)]); pd$sp <- .apaP(fd$p[match(pd$item, fd$item)])
            hdr <- c(hdr, "<i>S</i>-<i>X</i><sup>2</sup>", "<i>df</i>", "<i>p</i>"); sp <- list(c("문항 적합도", n0 + 1, n0 + 3))
            refs <- c(refs, "orlando"); note <- paste0(note, " <i>S</i>-<i>X</i><sup>2</sup>는 Orlando와 Thissen(2000)의 문항 적합도 통계량이다.")
        }
        E$tabs[[length(E$tabs) + 1]] <- .apaTable(cn$tab(), paste0("문항 모수 추정값(", .apaEsc(nm), ")", if (!is.null(fd)) "과 문항 적합도" else ""), pd, hdr, note = note, spanner = sp)
        av <- suppressWarnings(as.numeric(pd$a)); bv <- suppressWarnings(as.numeric(gsub("−", "-", pd$b)))
        paras <- c(paras, paste0(.apaEsc(nm), " 모형의 문항 모수(", .apaTabNo(cn), ")를 보면 ", if (any(is.finite(av)) && !grepl("1PL|PCM", nm)) paste0("변별도는 ", .apaRange(av), ", ") else "",
            if (any(is.finite(bv))) paste0("난이도는 ", .apaRange(bv), "였다.") else "범주 경계 모수는 표와 같다.",
            if (!is.null(fd)) { bad <- as.character(fd$item[!is.na(fd$p) & fd$p < .05]); paste0(" 문항 적합도에서 ", if (length(bad)) paste0(length(bad), "개 문항(", .apaList(.apaEsc(bad)), ")이 <i>p</i> &lt; .05로 부적합 가능성이 있었다.") else "유의하게 부적합한 문항은 없었다(<i>p</i> ≥ .05).") } else ""))
    }
    if (!is.null(thd)) paras <- c(paras, paste0(o$thetaMethod, " 능력 추정값의 평균은 ", .apaN(thd$mean[1]), "(<i>SD</i> = ", .apaN(thd$sd[1]), "), 평균 표준오차는 ", .apaN(thd$mse[1]),
        if (!is.na(thd$rel[1])) paste0(", 경험적 신뢰도는 ", .apaN(thd$rel[1], 2, FALSE)) else "", if (!is.na(thd$rsum[1])) paste0(", 총점과의 상관은 ", .apaN(thd$rsum[1], 2, FALSE)) else "", "였다."))
    ps <- if (isTRUE(o$pfit)) .apaDF(r$pfsum) else NULL
    if (!is.null(ps)) paras <- c(paras, paste0("피험자 적합도 Zh의 평균은 ", .apaN(ps$mean[1]), "(<i>SD</i> = ", .apaN(ps$sd[1]), ")였고, 기준(", .apaN(o$pfitCut), ") 미만으로 응답 유형이 모형과 어긋난 응답자는 ", .apaI(ps$k[1]), "명(", .apaN(ps$pct[1], 1), "%)이었다."))
    st <- .apaImgState(r$tif); if (!is.null(st)) figs[[1]] <- .apaFigState(".plotTif", st, cn$fig(), paste0("검사정보함수와 조건부 측정의 표준오차(", .apaEsc(nm), ")"),
        note = "실선은 검사정보, 파선은 조건부 표준오차(CSEM = 1/√<i>I</i>(θ))이다.")
    .apaOut(E$tabs, figs, paras, refs)
}

# ================================================================ CAT 시뮬레이션
.apaBuild_catsim <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); figs <- list(); refs <- c("magisBarrada", "chalmers", "weiss")
    sm <- .apaDF(r$sim)
    if (is.null(sm)) return(.apaOut())
    sel <- switch(o$select, MFI = "최대 피셔 정보", bOpt = "난이도 근접", o$select)
    paras <- c(paras, paste0(length(o$items), "문항의 응답 자료로 ", o$calib, " 모수를 추정해(mirt; Chalmers, 2012) 문항 풀을 만들고, R의 catR 패키지(Magis &amp; Barrada, 2017)로 컴퓨터화 적응검사(CAT)를 시뮬레이션하였다. ",
        "문항 선택은 ", .apaEsc(sel), ", 능력 추정은 ", o$estimator, ", 종료 규칙은 <i>SE</i> ≤ ", .apaN(o$seThr), " 또는 최대 ", o$maxItems, "문항이었다. 가상 피험자 ", o$nSim, "명의 참 능력은 <i>N</i>(",
        .apaN(o$simMean), ", ", .apaN(o$simSD), "<sup>2</sup>)에서 뽑았다."))
    .apaAdd(E, .apaTab(cn, r$bank, "문항 풀의 모수 분포", header = list(par = "모수", mean = "<i>M</i>", sd = "<i>SD</i>"), fmt = list(par = function(v) paste0("<i>", .apaEsc(as.character(v)), "</i>"))))
    .apaAdd(E, .apaTab(cn, r$sim, "CAT와 고정형 검사의 측정 정확도", header = list(method = "검사", items = "평균 문항 수", itemsSd = "문항 수 <i>SD</i>", range = "범위",
        se = "평균 <i>SE</i>", r = "<i>r</i>", rmse = "RMSE", bias = "편향"), fmt = list(se = .apaF3z, r = .apaF3z, rmse = .apaF3z, bias = .apaF3z),
        note = "<i>r</i> = 참 능력과 추정 능력의 상관. RMSE = 평균제곱근오차. 편향 = 추정 − 참값의 평균."))
    c1 <- sm[1, ]
    paras <- c(paras, paste0("시뮬레이션 결과(", .apaTabNo(cn), "), CAT는 평균 ", .apaN(c1$items, 1), "문항(<i>SD</i> = ", .apaN(c1$itemsSd, 1), ", 범위 ", .apaEsc(c1$range), ")을 실시하여 평균 <i>SE</i> ",
        .apaN(c1$se, 3, FALSE), ", 참 능력과의 상관 <i>r</i> = ", .apaN(c1$r, 3, FALSE), ", RMSE = ", .apaN(c1$rmse, 3, FALSE), "로 나타났다",
        if (nrow(sm) > 1) paste0(". 같은 피험자에게 ", .apaEsc(sm$method[2]), "을 실시한 경우 <i>r</i> = ", .apaN(sm$r[2], 3, FALSE), ", RMSE = ", .apaN(sm$rmse[2], 3, FALSE),
            "로, CAT가 ", if (c1$items <= sm$items[2]) "같거나 적은 문항으로 " else "", if (c1$rmse < sm$rmse[2]) "더 정확하게 측정하였다." else "정확도에서 앞서지 않았다.") else "."))
    mr <- which(grepl("^MST", sm$method))
    if (length(mr) == 1 && isTRUE(o$mst)) {
        refs <- c(refs, "yanMst")
        mo <- .apaDF(r$mstMod)
        .apaAdd(E, .apaTab(cn, r$mstMod, paste0(.apaEsc(sm$method[mr]), "의 모듈 구성"), header = list(stage = "단계", mod = "모듈", k = "문항 수", ma = "평균 <i>a</i>", mb = "평균 <i>b</i>",
            peak = "정보 최대 θ", use = "응시 비율(%)"), fmt = list(use = .apaPct), note = "모듈 이름의 숫자는 단계, E·M·H는 쉬움·중간·어려움을 뜻한다."))
        paras <- c(paras, paste0("같은 문항 풀에서 모듈마다 ", o$mstLen, "문항인 단계적 적응형 검사(", .apaEsc(sm$method[mr]), ")를 구성하여(", .apaTabNo(cn), "; Yan et al., 2014) 같은 응답으로 시뮬레이션하였다. 다음 모듈은 ",
            if (o$mstRoute == "nc") "맞힌 개수로" else "잠정 능력에서의 최대 정보로", " 정하였다. ", .apaN(sm$items[mr], 0), "문항을 실시하여 평균 <i>SE</i> ", .apaN(sm$se[mr], 3, FALSE),
            ", <i>r</i> = ", .apaN(sm$r[mr], 3, FALSE), ", RMSE = ", .apaN(sm$rmse[mr], 3, FALSE), "로 나타났다."))
    }
    ex <- .apaDF(r$expo)
    if (!is.null(ex)) paras <- c(paras, paste0("문항 노출을 보면 최대 노출률은 ", .apaN(ex$maxr[1], 2, FALSE), "였고, 노출률 .20을 넘는 문항이 ", .apaI(ex$over[1]), "개, 한 번도 쓰이지 않은 문항이 ",
        .apaI(ex$unused[1]), "개였다. 많이 쓰인 문항은 ", .apaEsc(ex$top[1]), "였다."))
    st <- .apaImgState(r$scatter); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotScatter", st, cn$fig(), "참 능력과 추정 능력", note = "파선은 추정값 = 참값인 선이다.")
    st <- .apaImgState(r$hist); if (!is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotHist", st, cn$fig(), "CAT에서 실시된 문항 수의 분포")
    .apaOut(E$tabs, figs, paras, refs)
}

# ================================================================ 규준표·SEM
.apaBuild_normtable <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); figs <- list(); refs <- character()
    ds <- .apaDF(r$desc)
    if (is.null(ds)) return(.apaOut())
    .apaAdd(E, .apaTab(cn, r$desc, "점수의 기술통계와 측정의 표준오차", header = list(n = "<i>N</i>", mean = "<i>M</i>", sd = "<i>SD</i>", rel = "신뢰도", sem = "<i>SEM</i>", half = "신뢰구간 반폭"),
        note = paste0("<i>SEM</i> = <i>SD</i> × √(1 − 신뢰도). 신뢰구간은 ", o$ci, "%이다.")))
    paras <- c(paras, paste0(.apaEsc(o$score), " 점수(<i>N</i> = ", .apaI(ds$n[1]), ")의 평균은 ", .apaN(ds$mean[1]), ", 표준편차는 ", .apaN(ds$sd[1]), "였다. 신뢰도 ", .apaN(ds$rel[1], 2, FALSE),
        "를 적용한 측정의 표준오차는 ", .apaN(ds$sem[1]), "점이므로, 관찰 점수 ±", .apaN(ds$half[1]), "점이 진점수의 ", o$ci, "% 신뢰구간이 된다(", .apaTabNo(cn), ")."))
    .apaAdd(E, .apaTab(cn, r$norm, "규준표", header = list(raw = "원점수", f = "빈도", cum = "누적 %", pr = "백분위", z = "<i>z</i>", t = "<i>T</i>", lo = "하한", hi = "상한"),
        fmt = list(raw = function(v) .apaNum(v, if (all(abs(v - round(v)) < 1e-9, na.rm = TRUE)) 0 else 1), cum = .apaPct, pr = .apaPct, t = .apaPct, lo = .apaPct, hi = .apaPct),
        note = paste0(if (o$pr == "normal") "백분위는 정규분포를 가정한 값이다." else "백분위 = (그 점수 미만 인원 + 같은 점수 인원/2) / <i>N</i> × 100.",
            " 스테나인 경계는 백분위 4·11·23·40·60·77·89·96이다. 진점수 신뢰구간 = 원점수 ± ", .apaN(ds$half[1]), ".")))
    paras <- c(paras, paste0("원점수를 백분위, <i>z</i>점수, <i>T</i>점수(평균 50, 표준편차 10), 스테나인으로 변환한 규준표는 ", .apaTabNo(cn), "와 같다."))
    ct <- .apaDF(r$cutTab)
    if (!is.null(ct)) {
        .apaAdd(E, .apaTab(cn, r$cutTab, paste0("합격선 ", .apaN(o$cut, 1), "점 적용 결과"), header = list(group = "구분", n = "인원", pct = "%"), fmt = list(pct = .apaPct),
            note = "판정 불확실 구간 = 합격선 ± 신뢰구간 반폭. 이 구간의 학생은 측정오차만으로 판정이 바뀔 수 있다."))
        paras <- c(paras, paste0("합격선 ", .apaN(o$cut, 1), "점을 적용하면 ", .apaI(ct$n[1]), "명(", .apaN(ct$pct[1], 1), "%)이 합격하였다. 그러나 합격선 ±", .apaN(ds$half[1]),
            "점 안에 든 ", .apaI(ct$n[3]), "명(", .apaN(ct$pct[3], 1), "%)은 측정오차를 고려하면 판정이 불확실하므로, 이 학생들의 판정에는 추가 증거를 함께 검토해야 한다(", .apaTabNo(cn), ")."))
    }
    st <- .apaImgState(r$plotImg); if (!is.null(st)) figs[[1]] <- .apaFigState(".plot", st, cn$fig(), "점수 분포",
        note = paste0("점선은 평균", if (!is.null(st$cut)) ", 굵은 파선은 합격선, 회색 띠는 판정 불확실 구간" else "", "이다."))
    .apaOut(E$tabs, figs, paras, refs)
}

# ================================================================ Angoff
.apaBuild_angoff <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); figs <- list(); refs <- c("angoff", "cizekBunch")
    ct <- .apaDF(r$cut)
    if (is.null(ct)) return(.apaOut())
    ctr <- if (o$center == "mean") "평균" else "중앙값"
    paras <- c(paras, paste0("전문가 ", .apaI(ct$j[1]), "명이 ", .apaI(ct$k[1]), "개 문항마다 최소 능력 수준 피험자(경계선 학습자)가 정답을 맞힐 확률을 판정하는 수정된 Angoff 방법(Angoff, 1971; Cizek &amp; Bunch, 2007)으로 합격선을 설정하였다",
        if (nrow(ct) > 1) paste0(". 판정은 ", nrow(ct), "라운드에 걸쳐 이루어졌다") else "", ". 전문가별 판정을 합해 추천 합격선을 구하고, 패널 합격선은 그 ", ctr, "으로 정하였다."))
    .apaAdd(E, .apaTab(cn, r$cut, "Angoff 방법의 패널 합격선", header = list(round = "라운드", k = "문항 수", j = "전문가 수", max = "만점", cut = "합격선", pct = "만점 대비 %",
        sd = "<i>SD</i>", se = "<i>SE</i>", maxr = "최대", lo = "하한", hi = "상한"), fmt = list(pct = .apaPct),
        note = paste0("합격선 = 전문가별 추천 합격선의 ", ctr, ". <i>SE</i> = <i>SD</i> / √<i>J</i>. 95% 신뢰구간.")))
    s <- vapply(seq_len(nrow(ct)), function(i) paste0(if (nrow(ct) > 1) paste0(.apaEsc(ct$round[i]), "라운드 ") else "", "합격선은 ", .apaN(ct$cut[i]), "점",
        if (!is.na(ct$pct[i])) paste0("(만점 대비 ", .apaN(ct$pct[i], 1), "%)") else "", ", <i>SD</i> = ", .apaN(ct$sd[i]), ", <i>SE</i> = ", .apaN(ct$se[i]), ", 95% CI ",
        .apaCI(ct$lo[i], ct$hi[i], TRUE)), "")
    paras <- c(paras, paste0("분석 결과(", .apaTabNo(cn), "), ", paste(s, collapse = "; "), "로 나타났다.",
        if (nrow(ct) > 1) paste0(" 라운드가 진행되면서 전문가 간 표준편차가 ", .apaN(ct$sd[1]), "에서 ", .apaN(ct$sd[nrow(ct)]), "로 ", if (ct$sd[nrow(ct)] < ct$sd[1]) "줄어 판정이 수렴하였다." else "줄지 않았다.") else "",
        " 원점수 합격선은 보통 이 값을 올림하여 정하며, 최종 합격선은 영향 자료(불합격 비율)와 함께 정책적으로 결정한다."))
    if (isTRUE(o$raterTable)) .apaAdd(E, .apaTab(cn, r$rtab, "전문가별 추천 합격선", header = list(rater = "전문가")))
    if (isTRUE(o$itemTable)) {
        it <- .apaDF(r$itab)
        if (.apaAdd(E, .apaTab(cn, r$itab, if (nrow(ct) > 1) paste0("문항별 판정 요약(", .apaEsc(ct$round[nrow(ct)]), "라운드)") else "문항별 판정 요약",
            header = list(item = "문항", mean = "평균 판정", sd = "<i>SD</i>", p = "실제 정답률", diff = "판정 − 실제", flag = "검토"),
            note = paste0("검토: 전문가 간 <i>SD</i> &gt; ", .apaN(o$sdFlag, 2, FALSE), if (!is.null(o$pvalue)) " 또는 |판정 − 실제 정답률| &gt; .20" else "", ".")))) {
            fl <- as.character(it$item[nzchar(as.character(it$flag)) & !is.na(it$flag)])
            paras <- c(paras, paste0("문항별로는 ", if (length(fl)) paste0(.apaList(.apaEsc(fl)), "에서 전문가 판단이 엇갈리거나 실제 정답률과 차이가 커 다음 라운드 토론에서 우선 다룰 필요가 있었다") else "판단이 크게 엇갈린 문항이 없었다", "(", .apaTabNo(cn), ")."))
        }
    }
    st <- .apaImgState(r$plotImg); if (!is.null(st)) figs[[1]] <- .apaFigState(".plot", st, cn$fig(), "전문가별 추천 합격선", note = paste0("빈 원은 전문가, 마름모는 패널 합격선(", ctr, ")이다."))
    .apaOut(E$tabs, figs, paras, refs)
}

# ================================================================ Bookmark
.apaBuild_bookmark <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); figs <- list(); refs <- c("mitzel", "cizekBunch")
    ob <- .apaDF(r$oib)
    if (is.null(ob)) return(.apaOut())
    rl <- switch(o$rule, before = "책갈피 바로 앞 문항의 위치", at = "책갈피를 꽂은 문항의 위치", mid = "책갈피 앞 문항과 책갈피 문항 위치의 중간")
    paras <- c(paras, paste0("Bookmark 방법(Mitzel et al., 2001)으로 합격선을 설정하였다. ", .apaI(nrow(ob)), "개 문항을 응답 확률 RP = ", .apaN(o$rp, 2, FALSE),
        "에 해당하는 능력 위치(θ<sub>RP</sub>) 순으로 배열한 문항순서집을 만들고, 전문가가 꽂은 책갈피마다 ", .apaJ(rl, "을", "를"), " θ 합격선으로 삼았다. 원점수 합격선은 그 θ에서의 검사특성곡선 값(기대 원점수)을 올림하여 정하였다."))
    .apaAdd(E, .apaTab(cn, r$oib, "문항순서집(OIB)", header = list(page = "쪽", item = "문항", a = "<i>a</i>", b = "<i>b</i>", c = "<i>c</i>", loc = "θ<sub>RP</sub>", tcc = "기대 원점수"),
        note = paste0("θ<sub>RP</sub> = <i>b</i> + ln((RP − <i>c</i>)/(1 − RP)) / (<i>D</i>·<i>a</i>), RP = ", .apaN(o$rp, 2, FALSE), ", <i>D</i> = ", o$D, ".")))
    ct <- .apaDF(r$cuts)
    if (!is.null(ct)) {
        .apaAdd(E, .apaTab(cn, r$cuts, "Bookmark 방법의 패널 합격선", header = list(set = "책갈피 변수", j = "전문가 수", pages = "책갈피 쪽", theta = "θ 합격선", sd = "<i>SD</i>"),
            note = paste0("패널 합격선 = 전문가 θ 합격선의 ", if (o$center == "median") "중앙값" else "평균", ". 원점수 합격선 = 기대 원점수를 올림한 값.")))
        s <- vapply(seq_len(nrow(ct)), function(i) paste0(if (nrow(ct) > 1) paste0(.apaEsc(ct$set[i]), ": ") else "", "전문가 ", .apaI(ct$j[i]), "명의 θ 합격선 ",
            if (o$center == "median") "중앙값" else "평균", "은 ", .apaN(ct$theta[i]), if (!is.na(ct$sd[i])) paste0("(<i>SD</i> = ", .apaN(ct$sd[i]), ")") else "",
            ", 이에 대응하는 기대 원점수는 ", .apaN(ct$tcc[i]), "점으로 원점수 합격선은 ", .apaI(ct$raw[i]), "점"), "")
        paras <- c(paras, paste0("분석 결과(", .apaTabNo(cn), "), ", paste(s, collapse = "; "), "이었다."))
    }
    st <- .apaImgState(r$plotImg); if (!is.null(st)) figs[[1]] <- .apaFigState(".plot", st, cn$fig(), "문항순서집의 문항 위치와 합격선", note = "가로선은 패널 θ 합격선이다.")
    .apaOut(E$tabs, figs, paras, refs)
}

# ================================================================ 내재적 준거설정 (ESS)
.apaBuild_ess <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); figs <- list(); refs <- c("lewisCook")
    al <- .apaDF(r$align); ct <- .apaDF(r$cuts)
    if (is.null(al) || is.null(ct)) return(.apaOut())
    crit <- if (o$criterion == "count") "불일치 문항 수" else "불일치 문항의 거리 합"
    paras <- c(paras, paste0("내재적 준거설정(embedded standard setting, ESS; Lewis &amp; Cook, 2020)으로 합격선을 정하였다. 문항 ", .apaI(al$k[1]), "개(", .apaEsc(al$levels[1]),
        ")를 응답 확률 RP = ", .apaN(o$rp, 2, FALSE), "의 능력 위치(θ<sub>RP</sub>) 순으로 놓고, 각 문항의 위치를 후보 합격선으로 하여 ", crit, "가 가장 작은 후보를 합격선으로 골랐다. ",
        "불일치 문항은 위치가 합격선 이하인데 목표 수준이 경계보다 높거나, 위치가 합격선보다 높은데 목표 수준이 경계 이하인 문항이다",
        if (o$tol > 0) paste0("(거리 ", .apaN(o$tol), " 이하는 일치로 봄)") else "", "."))
    .apaAdd(E, .apaTab(cn, r$align, "문항 목표 수준과 문항 위치의 정렬", header = list(k = "문항 수", levels = "수준별 문항 수", rloc = "ρ(목표, θ<sub>RP</sub>)", rb = "ρ(목표, <i>b</i>)"),
        note = "ρ = Spearman 순위상관."))
    paras <- c(paras, paste0("문항 목표 수준과 문항 위치의 순위상관은 ρ = ", .apaN(al$rloc[1], 2, FALSE), "였다(", .apaTabNo(cn), "). ",
        if (!is.na(al$rloc[1]) && al$rloc[1] >= .65) "목표 수준이 높은 문항일수록 어려운 경향이 뚜렷하여 ESS 합격선을 쓸 근거가 있었다." else "정렬이 약하므로 ESS 합격선을 쓰기 전에 문항 목표 수준과 성취수준 기술을 검토할 필요가 있다."))
    .apaAdd(E, .apaTab(cn, r$cuts, "ESS 합격선", header = list(boundary = "경계", theta = "θ 합격선", item = "후보 문항", n = "불일치 수", dist = "거리 합", incons = "불일치 문항", tcc = "기대 원점수"),
        note = "동점 후보가 있으면 모두 실었다. 기대 원점수 = 검사특성곡선 값."))
    bl <- unique(as.character(ct$boundary))
    s <- vapply(bl, function(b) {
        d <- ct[ct$boundary == b, , drop = FALSE]
        if (nrow(d) == 1) paste0("'", .apaEsc(b), "' 경계의 합격선은 θ = ", .apaN(d$theta[1]), "(기대 원점수 ", .apaN(d$tcc[1]), "점)이며 불일치 문항은 ", .apaI(d$n[1]), "개",
            if (d$n[1] > 0) paste0("(", .apaEsc(d$incons[1]), ")") else "", "였다")
        else paste0("'", .apaEsc(b), "' 경계에서는 후보 ", nrow(d), "개(θ = ", paste(.apaN(d$theta), collapse = ", "), ")가 불일치 ", .apaI(d$n[1]), "개로 동점이었다")
    }, "")
    paras <- c(paras, paste0("분석 결과(", .apaTabNo(cn), "), ", paste(s, collapse = "; "), ".",
        if (any(duplicated(ct$boundary))) " 동점인 경계는 불일치 문항을 내용 전문가가 검토하여 문항 목표 수준, 문항, 성취수준 기술 가운데 무엇을 고칠지 정한 뒤 다시 분석해야 한다(Lewis &amp; Cook, 2020)." else ""))
    it <- .apaDF(r$items)
    if (.apaAdd(E, .apaTab(cn, r$items, "문항별 위치와 목표 수준", header = list(rank = "위치 순", item = "문항", loc = "θ<sub>RP</sub>", target = "목표 수준", emp = "경험적 수준", agree = "불일치"),
        note = "경험적 수준 = 각 경계의 첫 번째 최소 후보를 합격선으로 썼을 때 문항 위치가 속하는 수준. ✕ = 목표 수준과 다름."))) {
        nd <- sum(nzchar(as.character(it$agree)) & !is.na(it$agree))
        paras <- c(paras, paste0("이 합격선에서 목표 수준과 경험적 수준이 일치한 문항은 ", .apaI(nrow(it) - nd), "개(", .apaN(100 * (nrow(it) - nd) / nrow(it), 1), "%)였다(", .apaTabNo(cn), ")."))
    }
    st <- .apaImgState(r$plotImg); if (!is.null(st)) figs[[1]] <- .apaFigState(".plot", st, cn$fig(), "문항 위치·목표 수준과 ESS 합격선", note = "점 모양은 문항 목표 수준, 파선은 합격선(동점 후보 포함)이다.")
    .apaOut(E$tabs, figs, paras, refs)
}

# ================================================================ 학습 목표별 도달 분석
.apaBuild_mastery <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); figs <- list(); refs <- c("cronbach", "wiliam")
    gt <- .apaDF(r$goals)
    if (is.null(gt)) return(.apaOut())
    paras <- c(paras, paste0("형성평가 결과를 학습 목표 ", nrow(gt), "개(", .apaList(.apaEsc(as.character(gt$goal))), ")별로 분석하였다. 목표별 점수가 만점의 ", round(100 * o$crit),
        "% 이상이면 도달로 보았고, 학급 도달률이 ", o$target, "% 미만인 목표는 전체 재지도, 그 이상인 목표는 미도달 학생 보충 지도 대상으로 보아 형성평가 결과를 다음 수업 결정에 활용하였다(Wiliam, 2011)."))
    .apaAdd(E, .apaTab(cn, r$goals, "학습 목표별 도달 결과", header = list(goal = "목표", k = "문항 수", need = "도달 기준(개)", mean = "평균 점수", alpha = "KR-20", rate = "도달률(%)", judge = "학급 수준 결정"),
        fmt = list(rate = .apaPct), note = "KR-20 = 목표별 내적 일관성 신뢰도(Cronbach, 1951). 문항이 적은 목표는 신뢰도가 낮게 나오기 쉬우므로 개인 판정은 다른 증거와 함께 쓴다."))
    low <- as.character(gt$goal[gt$rate < o$target])
    paras <- c(paras, paste0("목표별 도달률은 ", paste0(.apaEsc(as.character(gt$goal)), " ", .apaN(gt$rate, 1), "%", collapse = ", "), "였다(", .apaTabNo(cn), "). ",
        if (length(low)) paste0(.apaList(.apaEsc(low)), "은 도달률이 ", o$target, "%에 미치지 못해 전체 재지도가 필요하였다. ") else paste0("모든 목표의 도달률이 ", o$target, "% 이상이었다. "),
        "목표별 신뢰도(KR-20)는 ", .apaRange(gt$alpha, 2, FALSE), "였다."))
    bg <- .apaDF(r$bygroup)
    if (!is.null(bg)) .apaAdd(E, .apaTab(cn, r$bygroup, "집단별 목표 도달률(%)", header = list(group = "집단", n = "<i>n</i>"), fmt = setNames(rep(list(.apaPct), nrow(gt)), as.character(gt$goal))))
    if (!is.null(bg)) {
        b2 <- bg[bg$group != "전체", , drop = FALSE]
        if (nrow(b2) > 1) {
            gap <- vapply(as.character(gt$goal), function(g) { v <- suppressWarnings(as.numeric(b2[[g]])); if (all(is.na(v))) NA else max(v, na.rm = TRUE) - min(v, na.rm = TRUE) }, 1)
            k <- which.max(gap)
            if (length(k)) paras <- c(paras, paste0("집단별로 보면 집단 간 도달률 차이가 가장 큰 목표는 ", .apaEsc(names(gap)[k]), "(", .apaN(gap[k], 1), "%포인트)였다(", .apaTabNo(cn), ")."))
        }
    }
    ut <- .apaDF(r$unmet)
    if (.apaAdd(E, .apaTab(cn, r$unmet, "미도달 목표 수별 학생 수", header = list(group = "집단"), note = "0 = 모든 목표 도달."))) {
        tot <- ut[ut$group == "전체", , drop = FALSE][1, ]
        v <- suppressWarnings(as.numeric(unlist(tot[, -1]))); n <- sum(v, na.rm = TRUE)
        if (n > 0) paras <- c(paras, paste0("전체 ", .apaI(n), "명 가운데 모든 목표에 도달한 학생은 ", .apaI(v[1]), "명(", .apaN(100 * v[1] / n, 1), "%), 모든 목표에 도달하지 못한 학생은 ",
            .apaI(v[length(v)]), "명(", .apaN(100 * v[length(v)] / n, 1), "%)이었다(", .apaTabNo(cn), ")."))
    }
    st <- .apaImgState(r$plotImg); if (!is.null(st)) figs[[1]] <- .apaFigState(".plot", st, cn$fig(), "학습 목표별 도달률", note = paste0("파선은 학급 도달률 기준(", o$target, "%)이다."))
    .apaOut(E$tabs, figs, paras, refs)
}

# ================================================================ 오답지 분석
.apaBuild_distractor <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); figs <- list()
    sm <- .apaDF(r$summary); d <- .apaDF(r$dist)
    if (is.null(sm) || is.null(d)) return(.apaOut())
    pc <- round(100 * o$prop)
    .apaAdd(E, .apaTab(cn, r$summary, "문항별 난이도·변별도와 기능하는 오답지 수", drop = "note", header = list(item = "문항", key = "정답", p = "<i>p</i>", D = "<i>D</i>", rpb = "수정 <i>r</i>", nf = "기능하는 오답지"),
        note = paste0("<i>D</i> = 총점 상위 ", pc, "%와 하위 ", pc, "% 집단의 정답률 차이. 기능하는 오답지 = 전체 선택률이 ", .apaN(o$minSel, 2, FALSE), " 이상이고 하위 집단이 더 많이 고른 오답지(기능하는 수 / 전체 오답지 수).")))
    nf <- do.call(rbind, strsplit(as.character(sm$nf), " / ", fixed = TRUE)); full <- nf[, 1] == nf[, 2]
    neg <- as.character(sm$item[!is.na(sm$D) & sm$D < 0])
    odd <- unique(as.character(sm$item[grepl("상위 집단이 더 고른", sm$note)]))
    paras <- c(paras, paste0(nrow(sm), "문항의 선택지 응답을 분석한 결과(", .apaTabNo(cn), "), 모든 오답지가 기능한 문항은 ", sum(full), "개였다.",
        if (length(neg)) paste0(" 변별도가 음수인 문항(", .apaList(.apaEsc(neg)), ")은 정답 표기와 문항 내용을 먼저 확인해야 한다.") else "",
        if (length(odd)) paste0(" 상위 집단이 하위 집단보다 더 많이 고른 오답지가 있는 문항은 ", .apaList(.apaEsc(odd)), "이다.") else ""))
    keys <- try(r$plots$itemKeys, silent = TRUE)
    if (!inherits(keys, "try-error") && length(keys) > 0) {
        st <- .apaImgState(r$plots$get(key = keys[[1]]))
        if (!is.null(st)) figs[[1]] <- .apaFigState(".plotOpt", st, cn$fig(), paste0(.apaEsc(keys[[1]]), "의 능력 집단별 선택지 선택률"),
            note = "가로축은 총점 기준 능력 집단(1 = 가장 낮음)이고, 별표(*)가 정답이다.")
    }
    .apaOut(E$tabs, figs, paras, character())
}

.apaBuild_irtmulti <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); figs <- list(); refs <- c("chalmers", "reckase")
    cp <- .apaDF(r$comp)
    if (is.null(cp) || !nrow(cp)) return(.apaOut())
    last <- nrow(cp); nm <- .apaEsc(as.character(cp$model[last]))
    paras <- c(paras, paste0(nm, " 문항반응모형을 R의 mirt 패키지(Chalmers, 2012)로 추정하였다."))
    if (last > 1) {
        .apaAdd(E, .apaTab(cn, r$comp, "차원 구조에 따른 모형 비교", header = list(model = "모형", npar = "모수 수", ll = "로그우도", chisq = "χ²"),
            note = if (o$structure == "efa") "χ²는 차원이 하나 적은 모형과의 우도비 검정이다." else "χ²는 일차원 모형과의 우도비 검정이다."))
        paras <- c(paras, paste0("모형을 비교한 결과(", .apaTabNo(cn), ") AIC는 ", .apaEsc(cp$model[which.min(cp$aic)]), ", BIC는 ", .apaEsc(cp$model[which.min(cp$bic)]), " 모형에서 가장 작았다.",
            if (!is.na(cp$chisq[last])) paste0(" ", nm, " 모형은 ", if (o$structure == "efa") "차원이 하나 적은" else "일차원", " 모형보다 ", if (cp$p[last] < .05) "유의하게 더 적합하였다" else "유의하게 더 적합하지 않았다", ", χ²(", .apaI(cp$df[last]), ") = ", .apaN(cp$chisq[last]), ", ", .apaPtxt(cp$p[last]), ".") else ""))
    }
    m2 <- if (isTRUE(o$m2)) .apaDF(r$m2tab) else NULL
    if (!is.null(m2) && any(!is.na(m2$stat))) {
        refs <- c(refs, "maydeu"); k <- nrow(m2)
        .apaAdd(E, .apaTab(cn, r$m2tab, "모형 적합도", header = list(model = "모형"), fmt = list(rmsea = .apaF3z, srmsr = .apaF3z, cfi = .apaF3z, tli = .apaF3z), note = "제한정보 적합도 통계량이다(Maydeu-Olivares &amp; Joe, 2014)."))
        if (!is.na(m2$stat[k])) paras <- c(paras, paste0(nm, " 모형의 적합도는 RMSEA = ", .apaN(m2$rmsea[k], 3, FALSE), ", SRMSR = ", .apaN(m2$srmsr[k], 3, FALSE), ", CFI = ", .apaN(m2$cfi[k], 3, FALSE), "였다(", .apaTabNo(cn), ")."))
    }
    .apaAdd(E, .apaTab(cn, r$pars, paste0("문항 모수 추정값(", nm, ")"), note = "로짓 = Σ<i>a<sub>k</sub></i>θ<sub><i>k</i></sub> + <i>d</i>."))
    no <- .apaTabNo(cn)
    ld <- if (isTRUE(o$load)) .apaDF(r$loadt) else NULL
    paras <- c(paras, paste0("문항 모수는 ", no, "와 같다.", if (!is.null(ld) && !is.null(ld$h2)) paste0(" 문항의 공통분산은 ", .apaRange(suppressWarnings(as.numeric(ld$h2))), "였다.") else ""))
    fc <- .apaDF(r$fcor)
    if (!is.null(fc) && o$structure != "bifactor") {
        v <- unlist(lapply(seq_len(nrow(fc)), function(i) if (i > 1) suppressWarnings(as.numeric(unlist(fc[i, paste0("c", seq_len(i - 1))]))) else NULL))
        if (length(v) && any(is.finite(v))) paras <- c(paras, paste0("차원 사이의 잠재 상관은 ", if (length(v) == 1) .apaN(v, 2, FALSE) else .apaRange(v), "였다."))
    }
    if (o$structure == "bifactor") {
        b <- .apaDF(r$bi); refs <- c(refs, "reise")
        if (!is.null(b)) { .apaAdd(E, .apaTab(cn, r$bi, "이요인 모형의 일반 차원과 특수 차원", note = "ECV = 공통분산 비율, ωH = 위계적 오메가(Reise, 2012)."))
            paras <- c(paras, paste0("일반 차원은 공통분산의 ", .apaN(100 * b$ecv[1], 1), "%를 설명하였고(ECV = ", .apaN(b$ecv[1], 2, FALSE), "), 위계적 오메가는 ", .apaN(b$omegaH[1], 2, FALSE), "였다(", .apaTabNo(cn), ").")) }
    }
    td <- .apaDF(r$theta)
    if (!is.null(td)) paras <- c(paras, paste0(o$thetaMethod, " 능력 추정값의 경험적 신뢰도는 ", paste0(.apaEsc(as.character(td$dim)), " ", vapply(td$rel, .apaN, "", 2, FALSE), collapse = ", "), "였다."))
    st <- .apaImgState(r$vec); if (!is.null(st)) figs[[1]] <- .apaFigState(".plotVec", st, cn$fig(), "문항 벡터 그림", note = "화살표의 길이는 다차원 변별도, 시작점은 다차원 난이도, 방향은 문항이 가장 잘 재는 능력의 조합을 나타낸다.")
    .apaOut(E$tabs, figs, paras, refs)
}

.apaBuild_irtexplain <- function(cn, r, o) {
    E <- new.env(); E$tabs <- list(); paras <- character(); figs <- list(); refs <- c("deboeck", "bates")
    cp <- .apaDF(r$comp)
    if (is.null(cp) || !nrow(cp)) return(.apaOut())
    paras <- c(paras, paste0("문항반응을 일반화 선형 혼합모형으로 나타낸 설명적 문항반응모형(De Boeck &amp; Wilson, 2004)을 R의 lme4 패키지(Bates et al., 2015)로 추정하였다. 비교한 모형은 ", .apaList(.apaEsc(as.character(cp$model))), "이다."))
    .apaAdd(E, .apaTab(cn, r$comp, "설명적 문항반응모형의 비교", header = list(model = "모형", npar = "모수 수", ll = "로그우도", base = "비교 모형", chisq = "χ²"), note = "χ²는 비교 모형과의 우도비 검정이다."))
    no <- .apaTabNo(cn)
    s <- character()
    for (i in seq_len(nrow(cp))) if (!is.na(cp$chisq[i])) s <- c(s, paste0(.apaEsc(cp$model[i]), " 모형과 ", .apaEsc(cp$base[i]), " 모형의 차이는 χ²(", .apaI(cp$df[i]), ") = ", .apaN(cp$chisq[i]), ", ", .apaPtxt(cp$p[i]), "였다"))
    paras <- c(paras, paste0("AIC는 ", .apaEsc(cp$model[which.min(cp$aic)]), ", BIC는 ", .apaEsc(cp$model[which.min(cp$bic)]), " 모형에서 가장 작았다(", no, "). ", if (length(s)) paste0(paste(s, collapse = ". "), ".") else ""))
    fx <- .apaDF(r$fix)
    if (!is.null(fx) && nrow(fx)) {
        .apaAdd(E, .apaTab(cn, r$fix, "문항 특성과 피험자 특성의 효과", header = list(model = "모형", term = "항"), note = "추정값은 로짓이며 양수면 정답 확률이 높아진다. 범주형 특성은 첫 수준과의 차이다."))
        k <- fx[as.character(fx$term) != "절편" & as.character(fx$model) == as.character(utils::tail(fx$model, 1)), , drop = FALSE]
        if (nrow(k)) paras <- c(paras, paste0(.apaEsc(k$model[1]), " 모형에서 ", paste0(.apaEsc(as.character(k$term)), "의 효과는 ", vapply(k$est, .apaN, ""), "(<i>SE</i> = ", vapply(k$se, .apaN, ""), ", ", vapply(k$p, .apaPtxt, ""), ")", collapse = ", "), "였다(", .apaTabNo(cn), ")."))
    }
    dd <- if (isTRUE(o$mDif)) .apaDF(r$dif) else NULL
    if (!is.null(dd) && nrow(dd)) {
        .apaAdd(E, .apaTab(cn, r$dif, "문항별 집단 차이", header = list(item = "문항"), note = "모든 문항의 평균 차이를 뺀 로짓 차이이다."))
        b <- as.character(dd$item[as.character(dd$judge) != "A"])
        paras <- c(paras, paste0("집단 차이가 B 수준 이상인 문항은 ", if (length(b)) paste0(length(b), "개(", .apaList(.apaEsc(b)), ")였다") else "없었다", "(", .apaTabNo(cn), ")."))
    }
    st <- .apaImgState(r$wright); if (!is.null(st)) figs[[1]] <- .apaFigState(".plotWright", st, cn$fig(), "피험자·문항 지도", note = "왼쪽은 능력 추정값의 분포, 오른쪽은 문항의 난이도이다.")
    st <- .apaImgState(r$lltm); if (isTRUE(o$plotLltm) && !is.null(st)) figs[[length(figs) + 1]] <- .apaFigState(".plotLltm", st, cn$fig(), "Rasch 난이도와 LLTM 예측 난이도", note = "점선은 두 값이 같은 선이다.")
    .apaOut(E$tabs, figs, paras, refs)
}
