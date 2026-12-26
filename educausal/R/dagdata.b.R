dagdataClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("dagdataClass", inherit = dagdataBase, private = list(
    .run = function() {
        o <- self$options; R <- self$results
        g <- tryCatch(.dagMake(o), error = function(e) { .ecErr(self, e); NULL })
        if (is.null(g)) { if (!nzchar(trimws(o$code))) .ecMsg(self, "그래프에 나오는 변수를 넣고, 화살표를 적은 다음 <b>실행</b>을 누르세요."); return() }
        R$dplot$setState(list(g = g[c("nodes", "edges", "pos", "x", "y", "u")]))
        obs <- setdiff(g$nodes, g$u); miss <- setdiff(obs, o$vars)
        if (length(miss)) return(.ecErr(self, simpleError(paste0("자료에서 넣지 않은 변수입니다: ", .join(miss), ". 변수 상자에 넣거나 '관찰하지 못한 변수'에 적으세요."))))
        D <- list(); for (v in obs) { x <- .num(self$data[[v]]); if (is.null(x)) return(.ecErr(self, simpleError(paste0(v, "는 범주가 셋 이상인 명목 변수입니다. 0·1 변수로 나누어 넣으세요.")))); D[[v]] <- x }
        D <- as.data.frame(D, check.names = FALSE, optional = TRUE); names(D) <- obs
        n0 <- nrow(D); D <- D[stats::complete.cases(D), , drop = FALSE]; n <- nrow(D)
        const <- obs[vapply(D, function(x) stats::sd(x) == 0, NA)]
        if (n < length(obs) + 5) return(.ecErr(self, simpleError("결측이 없는 사례가 너무 적습니다.")))
        if (length(const)) return(.ecErr(self, simpleError(paste0("값이 한 가지뿐인 변수입니다: ", .join(const)))))
        if (n < n0) .ecMsg(self, paste0("결측이 있는 ", n0 - n, "명을 빼고 ", n, "명으로 분석하였다."))
        both <- length(g$x) && length(g$y)
        if (o$test) {
            ci <- .dagCI(g); if (!length(ci)) R$ttab$setNote("n", "이 그래프에는 관찰한 변수만으로 검증할 수 있는 독립성이 없다.")
            else {
                res <- lapply(ci, function(k) {
                    rs <- function(v) if (length(k$z)) stats::lm.fit(cbind(1, as.matrix(D[k$z])), D[[v]])$residuals else D[[v]]
                    r <- stats::cor(rs(k$x), rs(k$y)); df <- n - 2 - length(k$z); z <- atanh(r); s <- 1 / sqrt(n - 3 - length(k$z))
                    c(r = r, lo = tanh(z - 1.96 * s), hi = tanh(z + 1.96 * s), p = 2 * stats::pt(-abs(r * sqrt(df / (1 - r^2))), df)) })
                M <- do.call(rbind, res); pa <- stats::p.adjust(M[, "p"], "holm")
                for (i in order(-abs(M[, "r"]))) R$ttab$addRow(i, list(ind = paste(ci[[i]]$x, "\u22a5", ci[[i]]$y), z = .join(ci[[i]]$z), r = M[i, "r"], lo = M[i, "lo"], hi = M[i, "hi"], p = M[i, "p"], padj = pa[i],
                    res = if (pa[i] >= .05) "어긋난다는 증거 없음" else if (abs(M[i, "r"]) < o$rmin) "작은 어긋남" else "어긋남"))
                R$ttab$setNote("r", paste0("그래프가 맞다면 편상관은 0이어야 한다. '어긋남' = Holm p < .05이고 |r| ≥ ", o$rmin, ". 표본이 크면 아주 작은 상관도 유의하므로 크기를 함께 본다."))
                R$ttab$setNote("l", "편상관은 직선 관계를 가정한 점검이다. 어긋남이 없다고 그래프가 옳다고 증명되는 것은 아니다.")
            }
        }
        if (o$est) {
            if (!both) R$estt$setNote("n", "처치 변수와 결과 변수의 이름을 적으세요.")
            else {
                add <- function(k, lab, Z) { r <- .reg1(D[[g$y]], D[c(g$x, Z)]); R$estt$addRow(k, c(list(set = lab), r)) }
                add("raw", "없음(단순 비교)", character())
                s <- .dagSets(g); s <- s[lengths(s) > 0 ]
                for (i in seq_along(s)) add(i, .join(s[[i]]), s[[i]])
                if (!length(.dagSets(g))) R$estt$setNote("n", "이 그래프에서는 관찰한 변수를 통제하는 것만으로 총효과를 식별할 수 없다. 단순 비교를 효과로 읽지 않는다.")
                R$estt$setNote("o", paste0(g$x, "가 1만큼 클 때 ", g$y, "의 차이(선형 회귀)."))
            }
        }
        if (o$path) {
            if (length(g$u)) R$fit$setNote("n", "관찰하지 못한 변수가 있는 그래프는 경로모형으로 추정하지 않는다. 공통 원인을 A <-> B로 바꾸어 적으면 잔차 상관으로 추정한다.")
            else tryCatch({
                E <- g$edges; Z <- D; names(Z) <- unname(g$id[obs])
                m <- paste(ifelse(E[, 3] == "->", paste(g$id[E[, 2]], "~", g$id[E[, 1]]), paste(g$id[E[, 1]], "~~", g$id[E[, 2]])), collapse = "\n")
                f <- lavaan::sem(m, Z, fixed.x = FALSE); q <- lavaan::fitMeasures(f, c("chisq", "df", "pvalue", "cfi", "rmsea", "srmr"))
                R$fit$addRow(1, list(chisq = q[[1]], df = q[[2]], p = if (q[[2]] > 0) q[[3]] else "", cfi = q[[4]], rmsea = q[[5]], srmr = q[[6]]))
                if (q[[2]] == 0) R$fit$setNote("s", "자유도가 0인 포화모형이라 적합도로 그래프를 평가할 수 없다.")
                P <- lavaan::parameterEstimates(f, standardized = TRUE)
                for (i in seq_len(nrow(E))) {
                    a <- g$id[[E[i, 1]]]; b <- g$id[[E[i, 2]]]
                    k <- if (E[i, 3] == "->") which(P$lhs == b & P$op == "~" & P$rhs == a) else which(P$op == "~~" & ((P$lhs == a & P$rhs == b) | (P$lhs == b & P$rhs == a)))
                    R$ptab$addRow(i, list(edge = paste(E[i, 1], if (E[i, 3] == "->") "\u2192" else "\u2194", E[i, 2]), est = P$est[k], se = P$se[k], lo = P$ci.lower[k], hi = P$ci.upper[k], std = P$std.all[k], p = P$pvalue[k]))
                }
                R$ptab$setNote("c", "계수는 그래프가 옳을 때에만 직접효과로 읽을 수 있다.")
            }, error = function(e) R$fit$setNote("e", paste0("경로모형을 추정하지 못했다: ", conditionMessage(e))))
        }
        if (o$disc) {
            Z <- D; names(Z) <- unname(g$id[obs]); bl <- NULL
            T <- lapply(.split(o$tiers, "[|]"), .split)
            if (length(T)) {
                a <- unlist(T); if (!setequal(a, obs) || anyDuplicated(a)) return(R$disct$setNote("t", "시간 순서에는 그래프의 관찰한 변수를 모두 한 번씩 적으세요. 예) ses, urban | score | edu"))
                bl <- bnlearn::tiers2blacklist(lapply(T, function(v) unname(g$id[v])))
            }
            b <- suppressWarnings(bnlearn::pc.stable(as.data.frame(lapply(Z, as.numeric)), alpha = o$alpha, blacklist = if (length(bl)) bl else NULL))
            dd <- bnlearn::directed.arcs(b); uu <- bnlearn::undirected.arcs(b); uu <- uu[uu[, 1] < uu[, 2], , drop = FALSE]
            if (length(bl) && nrow(uu)) { tr <- stats::setNames(rep(seq_along(T), lengths(T)), unname(g$id[unlist(T)])); s <- tr[uu[, 1]] != tr[uu[, 2]]  # 순서가 다른 쌍은 앞 → 뒤로 정한다(bnlearn 5.0은 선으로 남기는 일이 있음)
                if (any(s)) { w <- uu[s, , drop = FALSE]; r <- tr[w[, 1]] > tr[w[, 2]]; w[r, ] <- w[r, 2:1]; dd <- rbind(dd, w); uu <- uu[!s, , drop = FALSE] } }
            F <- rbind(if (nrow(dd)) cbind(dd, "->"), if (nrow(uu)) cbind(uu, "--")); E <- g$edges; key <- function(a, b) paste(pmin(a, b), pmax(a, b), sep = "\001")
            have <- character()
            if (!is.null(F)) { F[, 1] <- g$nm[F[, 1]]; F[, 2] <- g$nm[F[, 2]]; dimnames(F) <- NULL
                for (i in seq_len(nrow(F))) {
                    k <- which(key(E[, 1], E[, 2]) == key(F[i, 1], F[i, 2])); have <- c(have, key(F[i, 1], F[i, 2]))
                    R$disct$addRow(i, list(edge = paste(F[i, 1], if (F[i, 3] == "->") "\u2192" else "\u2014", F[i, 2]),
                        dag = if (!length(k)) "없음" else if (F[i, 3] == "--") "있음(방향은 정하지 못함)" else if (E[k[1], 1] == F[i, 1]) "같은 방향" else "반대 방향"))
                }
                R$pplot$setState(list(g = list(nodes = obs, edges = F, pos = { p <- .dagLayout(g); stats::setNames(lapply(seq_len(nrow(p)), function(i) c(p$x[i], p$y[i])), p$name)[obs] }, x = g$x, y = g$y, u = character())))
            }
            lost <- setdiff(key(E[, 1], E[, 2]), have); lost <- lost[E[match(lost, key(E[, 1], E[, 2])), 3] == "->"]
            if (length(lost)) R$disct$setNote("l", paste0("연구자의 그래프에는 있으나 자료에서 찾지 못한 연결: ", paste(gsub("\001", " \u2014 ", lost), collapse = ", ")))
            R$disct$setNote("a", "PC 알고리즘(정규 편상관 검정)은 관찰하지 못한 공통 원인이 없다고 가정한다. 결과는 가설을 떠올리는 자료일 뿐 인과의 증거가 아니다.")
        }
        if (both) { tb <- c(if (o$test && R$ttab$rowCount > 0) list(list(tab = R$ttab, title = "그래프가 예측하는 조건부 독립성의 점검", cols = c("ind", "z", "r", "lo", "hi", "padj", "res"))), if (o$est) list(list(tab = R$estt, title = "조정 집합별 처치효과", cols = c("set", "est", "se", "lo", "hi", "t", "p"))))
            T1 <- if (o$test && R$ttab$rowCount > 0) R$ttab$asDF else NULL
            .apa(self, tb, paste0("인과 그래프가 예측하는 조건부 독립성", if (is.null(T1)) "은 이 자료로 점검할 수 없었다." else paste0(" ", nrow(T1), "가지를 편상관으로 점검한 결과, 크기가 ", o$rmin, " 이상이면서 유의한 어긋남은 ", sum(T1$res == "어긋남"), "가지였다."), " 분석에는 ", n, "명의 자료를 썼다. 자료를 본 뒤에 그래프를 고쳤다면 고치기 전의 그래프와 고친 까닭을 함께 밝힌다.")) }
    },
    .dplot = function(image, ggtheme, theme, ...) { s <- image$state; if (is.null(s)) return(FALSE); print(.dagPlot(s$g)); TRUE },
    .pplot = function(image, ggtheme, theme, ...) { s <- image$state; if (is.null(s)) return(FALSE); print(.dagPlot(s$g)); TRUE }))
