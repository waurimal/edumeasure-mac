# 논문용 결과 (APA 7판) — 모든 분석 공통 도우미 (2026-12-13; EduIRT apa.R에서 가져옴)
# 표: HTML(가로선만, 표 번호 굵게·제목 기울임, 주석), 그림: ggplot에 APA 테마와 '그림 N' 캡션,
# 결과 설명: 분석마다 자동 문단(초안). 결과 항목은 r$apa$tabs(Html), r$apa$fig1·fig2(Image), r$apa$text(Html).

# ---------------------------------------------------------------- 숫자 서식
# d자리 소수, 앞자리 0 생략(lead = FALSE: 상관·신뢰도·p처럼 1을 넘지 않는 값)
.apaN <- function(x, d = 2, lead = TRUE) {
    if (length(x) == 0) return(character(0))
    out <- ifelse(is.na(x) | !is.finite(x), "—", formatC(round(x, d), format = "f", digits = d))
    if (!lead) out <- sub("^(-?)0\\.", "\\1.", out)
    out <- sub("^-", "−", out)
    out
}
.apaI <- function(x) ifelse(is.na(x), "—", formatC(round(x), format = "d", big.mark = ","))
.apaP <- function(p) {
    if (length(p) == 0) return(character(0))
    ifelse(is.na(p), "—", ifelse(p < .001, "&lt; .001", ifelse(p > .999, "&gt; .999", sub("^0\\.", ".", formatC(p, format = "f", digits = 3)))))
}
# 문장 안의 p: "p < .001" 또는 "p = .034"
.apaPtxt <- function(p) if (is.na(p)) "p = —" else if (p < .001) "<i>p</i> &lt; .001" else if (p > .999) "<i>p</i> &gt; .999" else paste0("<i>p</i> = ", .apaP(p))
.apaEsc <- function(x) { x <- gsub("&", "&amp;", x, fixed = TRUE); x <- gsub("<", "&lt;", x, fixed = TRUE); gsub(">", "&gt;", x, fixed = TRUE) }
.apaList <- function(x, max = 8) {
    x <- as.character(x)
    if (length(x) == 0) return("")
    if (length(x) > max) return(paste0(paste(x[seq_len(max)], collapse = ", "), " 등 ", length(x), "개"))
    paste(x, collapse = ", ")
}
.apaRange <- function(x, d = 2, lead = TRUE) {
    x <- x[is.finite(x)]
    if (length(x) == 0) return("—")
    lo <- .apaN(min(x), d, lead); hi <- .apaN(max(x), d, lead)
    if (lo == hi) lo else paste0(lo, "~", hi)
}

# 한국어 조사: 앞말(태그 제거)의 끝소리로 고른다. a = 받침 있을 때, b = 없을 때, rieul = ㄹ 받침일 때(으로/로)
.apaJ <- function(x, a, b, rieul = a) {
    t <- gsub("<[^>]+>", "", x)
    for (k in 1:3) t <- sub("[[:space:]]*(\\([^()]*\\)|\\[[^]]*\\])[[:space:]]*$", "", t)   # 괄호 앞 낱말 기준
    t <- sub("[[:space:]]+$", "", t)
    ch <- substr(t, nchar(t), nchar(t))
    if (!nzchar(ch)) return(paste0(x, b))
    cp <- utf8ToInt(ch)
    fin <- if (cp >= 0xAC00 && cp <= 0xD7A3) (cp - 0xAC00) %% 28 else NA
    jong <- if (!is.na(fin)) fin > 0 else if (grepl("[013678]", ch)) TRUE else if (grepl("[LMNRlmnr]", ch)) TRUE else FALSE
    isR <- if (!is.na(fin)) fin == 8 else grepl("[178LRlr]", ch)
    paste0(x, if (!jong) b else if (isR) rieul else a)
}
.apaIda <- function(x) .apaJ(x, "이었다", "였다")   # 이었다/였다
.apaRo <- function(x) .apaJ(x, "으로", "로", "로")      # 으로/로
.apaEun <- function(x) .apaJ(x, "은", "는")                        # 은/는
.apaI2 <- function(x) .apaJ(x, "이", "가")                         # 이/가
.apaGwa <- function(x) .apaJ(x, "과", "와")                        # 과/와

# 문단 전체의 조사 고치기: 숫자·영문 뒤의 이었다/였다, 으로/로, 은/는을 끝소리에 맞춘다(한글 뒤는 그대로)
.apaFixJosa <- function(x) {
    pat <- "(이었다|였다|이었고|였고|이었으며|였으며|으로|로|은|는)(?=[[:space:].,;:()<—]|$)"
    vapply(x, function(t) {
        m <- gregexpr(pat, t, perl = TRUE)[[1]]
        if (m[1] < 0) return(t)
        for (i in rev(seq_along(m))) {
            st <- m[i]; len <- attr(m, "match.length")[i]
            pre <- substr(t, 1, st - 1)
            p2 <- gsub("<[^>]+>", "", pre)
            for (k in 1:3) p2 <- sub("[[:space:]]*(\\([^()]*\\)|\\[[^]]*\\])[[:space:]]*$", "", p2)
            ch <- substr(p2, nchar(p2), nchar(p2))
            if (!grepl("[0-9A-Za-z]", ch) || grepl("[[:space:]]$", pre)) next
            w <- substr(t, st, st + len - 1)
            rep <- if (w %in% c("이었다", "였다")) .apaIda(ch) else if (w %in% c("이었고", "였고")) .apaJ(ch, "이었고", "였고")
                else if (w %in% c("이었으며", "였으며")) .apaJ(ch, "이었으며", "였으며") else if (w %in% c("으로", "로")) .apaRo(ch) else .apaEun(ch)
            t <- paste0(pre, substring(rep, 2), substr(t, st + len, nchar(t)))
        }
        t
    }, "", USE.NAMES = FALSE)
}

# ---------------------------------------------------------------- 표
.APA_FONT <- "font-family:'Times New Roman','바탕',Batang,serif; color:#000;"

# 열 너비 어림(px): 태그를 뺀 글자 수 기준, 한글은 두 배
.apaColPx <- function(x) {
    t <- gsub("&[a-z]+;", "x", gsub("<[^>]+>", "", as.character(x)))
    n <- nchar(t) * 6.3 + nchar(gsub("[ -~]", "", t)) * 9   # 12pt Times 어림, 한글은 거의 두 배
    max(c(n, 6), na.rm = TRUE) + 16
}

# df: 문자 데이터 프레임(첫 열은 왼쪽, 나머지 가운데 정렬). header: 열 제목(HTML 허용), spanner: list(c(제목, 시작열, 끝열), ...)
# 가로로 긴 표(어림 너비 > maxPx): 열을 몇 묶음으로 나눠 한 표 안에 위아래로 쌓는다(왼쪽 열은 묶음마다 되풀이).
# 그래도 넓으면 결과창에서 가로 스크롤.
.apaTable <- function(num, title, df, header = names(df), note = NULL, spanner = NULL, left = 1, maxPx = 680) {
    th <- "padding:3px 8px; font-weight:normal; text-align:center; vertical-align:bottom;"
    td <- "padding:2px 8px; text-align:center; white-space:nowrap;"
    nc <- ncol(df); left <- min(left, nc)
    wpx <- vapply(seq_len(nc), function(j) max(.apaColPx(df[[j]]), min(.apaColPx(header[j]), 160)), 0)
    # 열 묶음 나누기
    idL <- seq_len(left); rest <- setdiff(seq_len(nc), idL)
    budget <- max(maxPx - sum(wpx[idL]), 200)
    tot <- sum(wpx[rest])
    # 조금 넘는 표(1.15배 이하)는 나누지 않고 스크롤, 나눌 때는 단 너비를 고르게
    budget <- if (tot <= budget * 1.15) Inf else tot / ceiling(tot / budget) * 1.08
    # 행이 1~3개뿐인 넓은 표(적합도 표 등)는 나누는 대신 행과 열을 바꾼다
    if (is.finite(budget) && nrow(df) <= 3 && left == 1 && is.null(spanner)) {
        tdf <- data.frame(a = header[-1], stringsAsFactors = FALSE)
        for (i in seq_len(nrow(df))) tdf[[paste0("v", i)]] <- as.character(unlist(df[i, -1]))
        nt <- paste0(if (is.null(note) || !nzchar(note)) "" else paste0(note, " "), "열이 많아 행과 열을 바꾸어 실었다.")
        return(.apaTable(num, title, tdf, c("", as.character(df[[1]])), note = nt, left = 1, maxPx = Inf))
    }
    groups <- list(); cur <- integer(); w <- 0
    for (j in rest) {
        # 스패너 시작 열에서 그 스패너가 남은 너비에 다 안 들어가면 미리 나눈다(스패너 중간에서 끊기는 일을 줄임)
        spW <- 0
        for (s in spanner) if (as.integer(s[2]) == j) spW <- sum(wpx[intersect(as.integer(s[2]):as.integer(s[3]), rest)])
        if (length(cur) > 0 && (w + wpx[j] > budget || (spW > 0 && spW <= budget && w + spW > budget))) {
            groups[[length(groups) + 1]] <- cur; cur <- integer(); w <- 0
        }
        cur <- c(cur, j); w <- w + wpx[j]
    }
    if (length(cur) > 0 || length(groups) == 0) groups[[length(groups) + 1]] <- cur
    split <- length(groups) > 1

    h <- paste0('<div style="', .APA_FONT, ' margin:14px 0 18px 0; font-size:12pt;">',
        '<div style="font-weight:bold;">', num, '</div>',
        '<div style="font-style:italic; margin-bottom:6px;">', title, '</div>',
        '<div style="overflow-x:auto; max-width:100%; padding-bottom:2px;">',
        '<table style="border-collapse:collapse; border-top:1.5px solid #000; border-bottom:1.5px solid #000;">')
    ncell <- left + max(vapply(groups, length, 0L))
    for (g in seq_along(groups)) {
        cols <- c(idL, groups[[g]])
        pad <- ncell - length(cols)   # 마지막 묶음이 짧으면 빈 칸으로 채움
        sec <- if (g == 1) '<thead>' else '<tbody>'
        top <- if (g > 1) ' border-top:1.5px solid #000;' else ''
        # 스패너(이 묶음 안으로 잘라서)
        sps <- Filter(function(s) any(cols %in% as.integer(s[2]):as.integer(s[3])), spanner)
        if (length(sps) > 0) {
            sec <- paste0(sec, '<tr>')
            k <- 1
            while (k <= length(cols)) {
                sp <- Filter(function(s) cols[k] %in% as.integer(s[2]):as.integer(s[3]), sps)
                if (length(sp) > 0) {
                    rng <- as.integer(sp[[1]][2]):as.integer(sp[[1]][3])
                    wd <- 1; while (k + wd <= length(cols) && cols[k + wd] %in% rng) wd <- wd + 1
                    sec <- paste0(sec, '<th colspan="', wd, '" style="', th, top, ' border-bottom:1px solid #000;">', sp[[1]][1], '</th>')
                    k <- k + wd
                } else {
                    sec <- paste0(sec, '<th style="', th, top, '"></th>'); k <- k + 1
                }
            }
            if (pad > 0) sec <- paste0(sec, '<th colspan="', pad, '" style="', th, top, '"></th>')
            sec <- paste0(sec, '</tr>')
            top <- ''
        }
        sec <- paste0(sec, '<tr>')
        for (k in seq_along(cols))
            sec <- paste0(sec, '<th style="', th, if (k <= left) ' text-align:left;' else '', top, ' border-bottom:1px solid #000;">', header[cols[k]], '</th>')
        if (pad > 0) sec <- paste0(sec, '<th colspan="', pad, '" style="', th, top, ' border-bottom:1px solid #000;"></th>')
        sec <- paste0(sec, '</tr>', if (g == 1) '</thead><tbody>' else '')
        for (i in seq_len(nrow(df))) {
            sec <- paste0(sec, '<tr>')
            for (k in seq_along(cols))
                sec <- paste0(sec, '<td style="', td, if (k <= left) ' text-align:left;' else '', '">', df[i, cols[k]], '</td>')
            if (pad > 0) sec <- paste0(sec, '<td colspan="', pad, '"></td>')
            sec <- paste0(sec, '</tr>')
        }
        h <- paste0(h, sec, '</tbody>')
    }
    h <- paste0(h, '</table></div>')
    if (split) note <- paste0(if (is.null(note) || !nzchar(note)) "" else paste0(note, " "),
        "열이 많아 표를 ", length(groups), "단으로 나누어 실었다(왼쪽 열은 단마다 되풀이).")
    if (!is.null(note) && nzchar(note))
        h <- paste0(h, '<div style="margin-top:4px; font-size:11pt; max-width:640px;"><i>주.</i> ', note, '</div>')
    paste0(h, '</div>')
}

.apaWrap <- function(parts) paste0('<div style="', .APA_FONT, '">', paste(parts, collapse = ""), '</div>')

# 결과 설명 HTML: 문단 벡터
.apaText <- function(paras, head = "결과 기술 예시", refs = character()) {
    p <- paste0('<p style="text-indent:2em; line-height:1.8; margin:0 0 8px 0; font-size:12pt; max-width:680px;">', .apaFixJosa(paras), '</p>', collapse = "")
    paste0('<div style="', .APA_FONT, '">',
        '<div style="font-weight:bold; margin:6px 0 8px 0;">', head, '</div>', p, .apaRefs(refs),
        '<div style="font-family:sans-serif; font-size:9pt; color:#666; margin-top:10px;">',
        '자동으로 만든 초안입니다. 기준값과 해석은 연구 목적·분야 관례에 맞게 고치고, 인용한 기준의 출처를 확인하세요. ',
        '표는 결과창에서 복사해 워드프로세서에 붙여 넣을 수 있습니다.</div></div>')
}

# 참고문헌 목록(APA) — 키는 아래 .APA_REFS
.APA_REFS <- list(
    lawshe = "Lawshe, C. H. (1975). A quantitative approach to content validity. <i>Personnel Psychology, 28</i>(4), 563–575. https://doi.org/10.1111/j.1744-6570.1975.tb01393.x",
    lynn = "Lynn, M. R. (1986). Determination and quantification of content validity. <i>Nursing Research, 35</i>(6), 382–385.",
    politBeck = "Polit, D. F., &amp; Beck, C. T. (2006). The content validity index: Are you sure you know what’s being reported? Critique and recommendations. <i>Research in Nursing &amp; Health, 29</i>(5), 489–497. https://doi.org/10.1002/nur.20147",
    politOwen = "Polit, D. F., Beck, C. T., &amp; Owen, S. V. (2007). Is the CVI an acceptable indicator of content validity? Appraisal and recommendations. <i>Research in Nursing &amp; Health, 30</i>(4), 459–467. https://doi.org/10.1002/nur.20199",
    ayre = "Ayre, C., &amp; Scally, A. J. (2014). Critical values for Lawshe’s content validity ratio: Revisiting the original methods of calculation. <i>Measurement and Evaluation in Counseling and Development, 47</i>(1), 79–86. https://doi.org/10.1177/0748175613513808",
    bates = "Bates, D., Mächler, M., Bolker, B., &amp; Walker, S. (2015). Fitting linear mixed-effects models using lme4. <i>Journal of Statistical Software, 67</i>(1), 1–48. https://doi.org/10.18637/jss.v067.i01",
    deboeck = "De Boeck, P., &amp; Wilson, M. (Eds.). (2004). <i>Explanatory item response models: A generalized linear and nonlinear approach</i>. Springer. https://doi.org/10.1007/978-1-4757-3990-9",
    reckase = "Reckase, M. D. (2009). <i>Multidimensional item response theory</i>. Springer. https://doi.org/10.1007/978-0-387-89976-3",
    reise = "Reise, S. P. (2012). The rediscovery of bifactor measurement models. <i>Multivariate Behavioral Research, 47</i>(5), 667–696. https://doi.org/10.1080/00273171.2012.715555",
    angoff = "Angoff, W. H. (1971). Scales, norms, and equivalent scores. In R. L. Thorndike (Ed.), <i>Educational measurement</i> (2nd ed., pp. 508–600). American Council on Education.",
    brennan = "Brennan, R. L. (2001). <i>Generalizability theory</i>. Springer. https://doi.org/10.1007/978-1-4757-3456-0",
    byrne = "Byrne, B. M., Shavelson, R. J., &amp; Muthén, B. (1989). Testing for the equivalence of factor covariance and mean structures: The issue of partial measurement invariance. <i>Psychological Bulletin, 105</i>(3), 456–466. https://doi.org/10.1037/0033-2909.105.3.456",
    chalmers = "Chalmers, R. P. (2012). mirt: A multidimensional item response theory package for the R environment. <i>Journal of Statistical Software, 48</i>(6), 1–29. https://doi.org/10.18637/jss.v048.i06",
    chen = "Chen, F. F. (2007). Sensitivity of goodness of fit indexes to lack of measurement invariance. <i>Structural Equation Modeling, 14</i>(3), 464–504. https://doi.org/10.1080/10705510701301834",
    cheung = "Cheung, G. W., &amp; Rensvold, R. B. (2002). Evaluating goodness-of-fit indexes for testing measurement invariance. <i>Structural Equation Modeling, 9</i>(2), 233–255. https://doi.org/10.1207/S15328007SEM0902_5",
    cizekBunch = "Cizek, G. J., &amp; Bunch, M. B. (2007). <i>Standard setting: A guide to establishing and evaluating performance standards on tests</i>. Sage.",
    cronbach = "Cronbach, L. J. (1951). Coefficient alpha and the internal structure of tests. <i>Psychometrika, 16</i>(3), 297–334. https://doi.org/10.1007/BF02310555",
    dorans = "Dorans, N. J., &amp; Holland, P. W. (1993). DIF detection and description: Mantel-Haenszel and standardization. In P. W. Holland &amp; H. Wainer (Eds.), <i>Differential item functioning</i> (pp. 35–66). Lawrence Erlbaum.",
    ebel = "Ebel, R. L., &amp; Frisbie, D. A. (1991). <i>Essentials of educational measurement</i> (5th ed.). Prentice Hall.",
    fornell = "Fornell, C., &amp; Larcker, D. F. (1981). Evaluating structural equation models with unobservable variables and measurement error. <i>Journal of Marketing Research, 18</i>(1), 39–50. https://doi.org/10.1177/002224378101800104",
    hambletonPlake = "Hambleton, R. K., &amp; Plake, B. S. (1995). Using an extended Angoff procedure to set standards on complex performance assessments. <i>Applied Measurement in Education, 8</i>(1), 41–55. https://doi.org/10.1207/s15324818ame0801_4",
    henseler = "Henseler, J., Ringle, C. M., &amp; Sarstedt, M. (2015). A new criterion for assessing discriminant validity in variance-based structural equation modeling. <i>Journal of the Academy of Marketing Science, 43</i>(1), 115–135. https://doi.org/10.1007/s11747-014-0403-8",
    hollandThayer = "Holland, P. W., &amp; Thayer, D. T. (1988). Differential item performance and the Mantel-Haenszel procedure. In H. Wainer &amp; H. I. Braun (Eds.), <i>Test validity</i> (pp. 129–145). Lawrence Erlbaum.",
    huBentler = "Hu, L., &amp; Bentler, P. M. (1999). Cutoff criteria for fit indexes in covariance structure analysis: Conventional criteria versus new alternatives. <i>Structural Equation Modeling, 6</i>(1), 1–55. https://doi.org/10.1080/10705519909540118",
    jodoin = "Jodoin, M. G., &amp; Gierl, M. J. (2001). Evaluating Type I error and power rates using an effect size measure with the logistic regression procedure for DIF detection. <i>Applied Measurement in Education, 14</i>(4), 329–349. https://doi.org/10.1207/S15324818AME1404_2",
    koo = "Koo, T. K., &amp; Li, M. Y. (2016). A guideline of selecting and reporting intraclass correlation coefficients for reliability research. <i>Journal of Chiropractic Medicine, 15</i>(2), 155–163. https://doi.org/10.1016/j.jcm.2016.02.012",
    landis = "Landis, J. R., &amp; Koch, G. G. (1977). The measurement of observer agreement for categorical data. <i>Biometrics, 33</i>(1), 159–174. https://doi.org/10.2307/2529310",
    lewisCook = "Lewis, D., &amp; Cook, R. (2020). Embedded standard setting: Aligning standard-setting methodology with contemporary assessment design principles. <i>Educational Measurement: Issues and Practice, 39</i>(1), 8–21. https://doi.org/10.1111/emip.12318",
    yanMst = "Yan, D., von Davier, A. A., &amp; Lewis, C. (Eds.). (2014). <i>Computerized multistage testing: Theory and applications</i>. CRC Press.",
    magisBarrada = "Magis, D., &amp; Barrada, J. R. (2017). Computerized adaptive testing with R: Recent updates of the package catR. <i>Journal of Statistical Software, 76</i>(Code Snippet 1), 1–19. https://doi.org/10.18637/jss.v076.c01",
    magisDif = "Magis, D., Béland, S., Tuerlinckx, F., &amp; De Boeck, P. (2010). A general framework and an R package for the detection of dichotomous differential item functioning. <i>Behavior Research Methods, 42</i>(3), 847–862. https://doi.org/10.3758/BRM.42.3.847",
    maydeu = "Maydeu-Olivares, A., &amp; Joe, H. (2014). Assessing approximate fit in categorical data analysis. <i>Multivariate Behavioral Research, 49</i>(4), 305–328. https://doi.org/10.1080/00273171.2014.911075",
    mitzel = "Mitzel, H. C., Lewis, D. M., Patz, R. J., &amp; Green, D. R. (2001). The Bookmark procedure: Psychological perspectives. In G. J. Cizek (Ed.), <i>Setting performance standards: Concepts, methods, and perspectives</i> (pp. 249–281). Lawrence Erlbaum.",
    orlando = "Orlando, M., &amp; Thissen, D. (2000). Likelihood-based item-fit indices for dichotomous item response theory models. <i>Applied Psychological Measurement, 24</i>(1), 50–64. https://doi.org/10.1177/01466216000241003",
    rosseel = "Rosseel, Y. (2012). lavaan: An R package for structural equation modeling. <i>Journal of Statistical Software, 48</i>(2), 1–36. https://doi.org/10.18637/jss.v048.i02",
    shavelsonWebb = "Shavelson, R. J., &amp; Webb, N. M. (1991). <i>Generalizability theory: A primer</i>. Sage.",
    shrout = "Shrout, P. E., &amp; Fleiss, J. L. (1979). Intraclass correlations: Uses in assessing rater reliability. <i>Psychological Bulletin, 86</i>(2), 420–428. https://doi.org/10.1037/0033-2909.86.2.420",
    swaminathan = "Swaminathan, H., &amp; Rogers, H. J. (1990). Detecting differential item functioning using logistic regression procedures. <i>Journal of Educational Measurement, 27</i>(4), 361–370. https://doi.org/10.1111/j.1745-3984.1990.tb00754.x",
    weiss = "Weiss, D. J. (1982). Improving measurement quality and efficiency with adaptive testing. <i>Applied Psychological Measurement, 6</i>(4), 473–492. https://doi.org/10.1177/014662168200600408",
    wiliam = "Wiliam, D. (2011). <i>Embedded formative assessment</i>. Solution Tree Press.",
    zieky = "Zieky, M. (1993). Practical questions in the use of DIF statistics in test development. In P. W. Holland &amp; H. Wainer (Eds.), <i>Differential item functioning</i> (pp. 337–347). Lawrence Erlbaum."
)
.apaRefs <- function(keys) {
    keys <- unique(keys[keys %in% names(.APA_REFS)])
    if (length(keys) == 0) return("")
    txt <- vapply(.APA_REFS[keys], function(x) x, "")
    txt <- txt[order(gsub("<[^>]+>", "", txt))]
    paste0('<div style="font-weight:bold; margin:14px 0 6px 0;">참고문헌</div>',
        paste0('<p style="padding-left:2em; text-indent:-2em; margin:0 0 4px 0; font-size:11pt;">', txt, '</p>', collapse = ""))
}

# 표·그림 번호 붙이기
.apaCounter <- function(start = 1) {
    e <- new.env(); e$t <- start - 1; e$f <- start - 1
    e$tab <- function() { e$t <- e$t + 1; paste0("표 ", e$t) }
    e$fig <- function() { e$f <- e$f + 1; paste0("그림 ", e$f) }
    e
}

# ---------------------------------------------------------------- 적합도 판단 문구
.apaFitWord <- function(rmsea, srmsr = NA) {
    if (is.na(rmsea)) return("")
    good <- rmsea <= .05 && (is.na(srmsr) || srmsr <= .05)
    ok <- rmsea <= .08 && (is.na(srmsr) || srmsr <= .08)
    if (good) "양호하였다" else if (ok) "수용할 만한 수준이었다" else "좋지 않았다"
}
.apaAword <- function(a) {   # Baker(2001), 로지스틱 척도
    cut(a, c(-Inf, 0, .35, .65, 1.35, 1.70, Inf), right = FALSE,
        labels = c("음수", "매우 낮음", "낮음", "보통", "높음", "매우 높음"))
}

# ---------------------------------------------------------------- 그림
.apaGgTheme <- function() {
    ggplot2::theme_classic(base_size = 12) +
        ggplot2::theme(
            text = ggplot2::element_text(colour = "black"),
            axis.text = ggplot2::element_text(colour = "black", size = 10),
            axis.line = ggplot2::element_line(colour = "black", linewidth = 0.5),
            axis.ticks = ggplot2::element_line(colour = "black"),
            plot.title = ggplot2::element_text(face = "bold", size = 12, hjust = 0, margin = ggplot2::margin(b = 2)),
            plot.subtitle = ggplot2::element_text(face = "italic", size = 12, hjust = 0, margin = ggplot2::margin(b = 8)),
            plot.title.position = "plot",
            legend.position = "bottom", legend.title = ggplot2::element_blank(),
            legend.key = ggplot2::element_blank(), legend.background = ggplot2::element_blank(),
            strip.background = ggplot2::element_blank(), strip.text = ggplot2::element_text(face = "plain", size = 11),
            panel.grid = ggplot2::element_blank(),
            plot.margin = ggplot2::margin(8, 12, 8, 8))
}

# jmvtools는 Group의 visible 식을 생성 코드에 넣지 않으므로, 논문용 결과 묶음은 옵션에 따라 직접 숨긴다
# Group의 visible은 하위 항목이 하나라도 보이면 TRUE이므로(jmvcore), 끌 때는 하위 항목도 모두 숨긴다
.apaVis <- function(self) try({
    r <- self$results$apa
    if (is.null(r)) return(invisible())
    on <- isTRUE(self$options$apaOut)
    r$setVisible(on)
    if (!on) for (it in r$items) it$setVisible(FALSE)
}, silent = TRUE)

# 진단 기록: %TEMP%/eduirt_apa_log.txt (실패해도 무시)
.apaLog <- function(...) try({
    f <- file.path(Sys.getenv("TEMP", tempdir()), "eduirt_apa_log.txt")
    cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " ", paste0(...), "
", sep = "", file = f, append = TRUE)
}, silent = TRUE)

# 그림 상태: 기존 그래프 함수 이름(fun)과 그 함수가 쓰는 state, 그리고 번호·제목
.apaFigState <- function(fun, state, num, title, note = NULL) list(fun = fun, state = state, num = num, title = title, note = note)

# 모든 분석 클래스의 private에 넣는 그림 렌더러
.apaPrivate <- list(
    .plotApa = function(image, ggtheme, theme, ...) {
        s <- image$state
        if (is.null(s) || is.null(s$fun)) return(FALSE)
        fun <- private[[s$fun]]
        if (is.null(fun)) return(FALSE)
        # 기존 렌더러는 마지막에 '+ ggtheme'을 붙이므로 APA 테마를 대신 넘긴다(그림 번호·제목은 위 Html 캡션)
        fake <- list(state = s$state, width = image$width, height = image$height)
        fun(fake, ggtheme = .apaGgTheme(), theme = theme, ...)
    },

    # 결과 항목 채우기(실패해도 본 분석에 영향을 주지 않음)
    .apaSet = function(tabs = NULL, figs = list(), paras = NULL, refs = character()) {
        r <- self$results$apa
        if (is.null(r)) return()
        if (length(tabs) > 0) r$tabs$setContent(.apaWrap(tabs)) else r$tabs$setVisible(FALSE)
        figs <- Filter(Negate(is.null), figs)
        for (k in 1:2) {
            im <- r[[paste0("fig", k)]]
            cp <- r[[paste0("cap", k)]]
            nt <- r[[paste0("note", k)]]
            if (length(figs) >= k) {
                im$setState(figs[[k]])
                cp$setContent(paste0('<div style="', .APA_FONT, ' font-size:12pt; margin-top:10px;"><b>', figs[[k]]$num,
                    '</b><br><i>', figs[[k]]$title, '</i></div>'))
                if (!is.null(figs[[k]]$note)) nt$setContent(paste0('<div style="', .APA_FONT, ' font-size:11pt; max-width:640px;"><i>주.</i> ', figs[[k]]$note, '</div>'))
                else nt$setVisible(FALSE)
            } else { im$setVisible(FALSE); cp$setVisible(FALSE); nt$setVisible(FALSE) }
        }
        if (length(paras) > 0) r$text$setContent(.apaText(paras, refs = refs)) else r$text$setVisible(FALSE)
    },

    .apaRun = function(builder) {
        o <- self$options
        if (is.null(o$apaOut) || !isTRUE(o$apaOut)) return()
        res <- try(builder(.apaCounter(if (is.null(o$apaNum)) 1 else o$apaNum)), silent = TRUE)
        r0 <- self$results$apa
        # 아무것도 채워지지 않았으면 빈 묶음 대신 까닭을 보여 준다
        if (!inherits(res, "try-error") && !is.null(r0) && !nzchar(r0$tabs$content) && !nzchar(r0$text$content)) {
            r0$tabs$setVisible(TRUE)
            r0$tabs$setContent('<p style="color:#666">변수를 넣고 분석이 끝나면 논문용 결과(표·그림·결과 기술)가 여기에 나타납니다.</p>')
        }
        if (inherits(res, "try-error")) {
            r <- self$results$apa
            if (!is.null(r)) {
                r$tabs$setContent(paste0('<p style="color:#a00">논문용 결과를 만들지 못했습니다: ', .apaEsc(as.character(res)), '</p>'))
                r$fig1$setVisible(FALSE); r$fig2$setVisible(FALSE); r$cap1$setVisible(FALSE); r$cap2$setVisible(FALSE); r$note1$setVisible(FALSE); r$note2$setVisible(FALSE); r$text$setVisible(FALSE)
            }
        }
    }
)

# jamovi 결과 표 → 문자 데이터 프레임(보이는 열만). fmt: 열 이름별 서식 함수 목록(없으면 자동)
.apaFromTable <- function(tb, fmt = list(), drop = character()) {
    df <- try(tb$asDF, silent = TRUE)
    if (inherits(df, "try-error") || is.null(df) || nrow(df) == 0) return(NULL)
    cols <- tb$columns
    keep <- character(); hdr <- character(); sup <- character()
    for (cn in names(df)) {
        cc <- cols[[cn]]
        if (cn %in% drop || is.null(cc) || !isTRUE(cc$visible)) next
        if (all(is.na(df[[cn]]))) next
        keep <- c(keep, cn)
        hdr <- c(hdr, cc$title)
        sup <- c(sup, if (!is.null(cc$superTitle) && nzchar(cc$superTitle)) cc$superTitle else "")
    }
    out <- df[, keep, drop = FALSE]
    for (j in seq_along(keep)) {
        cn <- keep[j]; v <- out[[cn]]; cc <- cols[[cn]]
        out[[cn]] <- if (!is.null(fmt[[cn]])) fmt[[cn]](v)
            else if (is.character(v) || is.factor(v)) { v <- as.character(v); ifelse(is.na(v) | v == "NA", "", .apaEsc(v)) }
            else if (grepl("pvalue", paste(cc$format, collapse = ","))) .apaP(v)
            else if (grepl("zto", paste(cc$format, collapse = ","))) .apaNum(v, 2, FALSE)
            else if (identical(cc$type, "integer")) .apaI(v)
            else .apaNum(v, 2)
    }
    out <- as.data.frame(lapply(out, as.character), stringsAsFactors = FALSE)
    attr(out, "header") <- hdr
    attr(out, "super") <- sup
    out
}

# ---------------------------------------------------------------- 결과 표에서 꺼내기
.apaNum <- function(v, d = 2, lead = TRUE) {
    x <- suppressWarnings(as.numeric(as.character(v)))
    blank <- is.na(x) & !is.na(v) & as.character(v) == ""
    out <- .apaN(x, d, lead); out[blank] <- ""; out
}
.apaF3 <- function(v) .apaN(v, 3, FALSE)
.apaF2z <- function(v) .apaN(v, 2, FALSE)
# 표 항목 → APA 표 HTML (행이 없으면 NULL)
.apaTab <- function(cn, tb, title, note = NULL, fmt = list(), drop = character(), header = NULL, maxRows = 60) {
    if (is.null(tb)) return(NULL)
    df <- .apaFromTable(tb, fmt, drop)
    if (is.null(df) || nrow(df) == 0 || ncol(df) < 2) return(NULL)
    if (nrow(df) > maxRows) {
        note <- paste0(if (is.null(note)) "" else paste0(note, " "), "전체 ", nrow(df), "행 중 처음 ", maxRows, "행만 실었다.")
        df <- df[seq_len(maxRows), , drop = FALSE]
    }
    h <- attr(df, "header")
    if (!is.null(header)) for (k in names(header)) if (k %in% names(df)) h[match(k, names(df))] <- header[[k]]
    h <- gsub("\\bp\\b", "<i>p</i>", gsub("\\bdf\\b", "<i>df</i>", h))
    sup <- attr(df, "super"); sp <- NULL
    if (!is.null(sup) && any(nzchar(sup))) {
        k <- 1
        while (k <= length(sup)) {
            if (nzchar(sup[k])) { e <- k; while (e < length(sup) && sup[e + 1] == sup[k]) e <- e + 1
                sp[[length(sp) + 1]] <- c(sup[k], k, e); k <- e + 1 } else k <- k + 1
        }
    }
    .apaTable(cn$tab(), title, df, h, note = note, spanner = sp)
}
.apaDF <- function(tb) { d <- try(tb$asDF, silent = TRUE); if (inherits(d, "try-error") || is.null(d) || nrow(d) == 0) NULL else d }
.apaInfo <- function(tb, name) {
    d <- .apaDF(tb); if (is.null(d)) return(NA_character_)
    k <- which(as.character(d$name) == name)[1]
    if (is.na(k)) NA_character_ else as.character(d$value[k])
}
.apaImgState <- function(im) { s <- try(im$state, silent = TRUE); if (inherits(s, "try-error")) NULL else s }
