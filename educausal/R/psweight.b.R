psweightClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("psweightClass", inherit = psweightBase, private = list(
    .run = function() {
        o <- self$options; R <- self$results; if (is.null(o$dep) || is.null(o$z) || !length(o$covs)) return()
        y <- .num(self$data[[o$dep]]); tz <- .trt(self$data[[o$z]]); z <- tz$z; L <- .lab(tz$levels); X <- .covs(self$data, o$covs); ok <- .cc(y, z, X); .lost(R, ok); y <- y[ok]; z <- z[ok]; X <- X[ok, , drop = FALSE]; est <- o$estimand
        h <- function(p) switch(est, ATE = rep(1, length(p)), ATT = p, ATU = 1 - p, ATO = p * (1 - p))
        wt <- function(p, z) { w <- h(p) * ifelse(z == 1, 1 / p, 1 / (1 - p)); if (o$trim < 100) { c1 <- stats::quantile(w[z == 1], o$trim / 100); c0 <- stats::quantile(w[z == 0], o$trim / 100); w <- pmin(w, ifelse(z == 1, c1, c0)) }; w }
        g <- function(i) { yi <- y[i]; zi <- z[i]; Xi <- X[i, , drop = FALSE]; p <- pmin(pmax(as.numeric(.ps(Xi, zi)$fitted.values), 1e-6), 1 - 1e-6); w <- wt(p, zi); a <- zi == 1; M <- cbind(1, Xi)
            fit <- function(s) { b <- stats::lm.fit(M[s, , drop = FALSE], yi[s])$coefficients; b[is.na(b)] <- 0; drop(M %*% b) }; m1 <- fit(a); m0 <- fit(!a); ipw <- .wm(yi[a], w[a]) - .wm(yi[!a], w[!a])
            dr <- .wm(m1 - m0, h(p)) + .wm((yi - m1)[a], w[a]) - .wm((yi - m0)[!a], w[!a])
            q <- cut(p, unique(stats::quantile(p, 0:o$strata / o$strata)), include.lowest = TRUE, labels = FALSE); S <- sapply(split(seq_along(yi), q), function(j) c(mean(yi[j][zi[j] == 1]) - mean(yi[j][zi[j] == 0]), sum(h(p)[j]))); u <- is.finite(S[1, ])
            c(mean(yi[a]) - mean(yi[!a]), sum(S[1, u] * S[2, u]) / sum(S[2, u]), ipw, .wm(m1 - m0, h(p)), dr) }
        P <- .ps(X, z); p <- as.numeric(P$fitted.values); if (!is.null(attr(P$fitted.values, "sep"))) .msg(R, "<p style='color:#a33'>성향점수가 0이나 1에 붙은 사람이 있다. 공변량이 처치를 거의 완전히 가르므로 가중치를 믿기 어렵다.</p>")
        p <- pmin(pmax(p, 1e-6), 1 - 1e-6); w <- wt(p, z); e <- g(seq_along(y)); B <- .boot(g, z, o$reps, o$seed); nm <- c("단순 평균 차이", paste0("성향점수 ", o$strata, "층 층화"), "역확률 가중", "회귀 조정(g-계산)", "이중강건(AIPW)"); if (est == "ATO") nm[3] <- "중첩 가중"
        for (k in 1:5) R$eff$addRow(k, c(list(name = nm[k]), .bootci(e[k], B[k, ])[1:4])); full <- c(ATE = "ATE(모든 사람)", ATT = "ATT(처치를 받은 사람)", ATU = "ATU(받지 않은 사람)", ATO = "ATO(두 집단이 겹치는 사람)")[[est]]
        R$eff$setNote("b", paste0("추정 대상 = ", full, ". 성향점수 추정까지 되풀이한 붓스트랩 ", o$reps, "회의 표준오차와 백분위수 신뢰구간이다."))
        for (a in 1:0) { s <- z == a; v <- w[s] * sum(s) / sum(w[s]); R$wts$addRow(2 - a, list(g = L[a + 1], n = sum(s), min = min(v), med = stats::median(v), max = max(v), ess = sum(v)^2 / sum(v^2))) }
        R$wts$setNote("w", paste0("집단마다 평균이 1이 되도록 맞춘 가중치이다.", if (o$trim < 100) paste0(" 위쪽 ", 100 - o$trim, "%의 가중치를 ", o$trim, "백분위수로 잘랐다.")))
        A <- .bal(X, z); C <- .bal(X, z, w); na <- function(v) if (is.na(v)) "" else v; for (i in seq_len(nrow(A))) R$bal$addRow(i, list(var = A$var[i], b = A$smd[i], a = C$smd[i], vb = na(A$vr[i]), va = na(C$vr[i])))
        q <- cut(p, unique(stats::quantile(p, 0:o$strata / o$strata)), include.lowest = TRUE, labels = FALSE); for (k in sort(unique(q))) { j <- q == k; R$str$addRow(k, list(s = k, rng = paste0(.f(min(p[j])), " ~ ", .f(max(p[j]))), n1 = sum(z[j]), n0 = sum(1 - z[j]), d = mean(y[j & z == 1]) - mean(y[j & z == 0]))) }
        R$lplot$setState(data.frame(var = A$var, b = A$smd, a = C$smd)); R$dplot$setState(list(ps = p, z = z, L = L)); r <- .bootci(e[5], B[5, ])
        .apa(self, list(list(tab = R$bal, title = "가중 전후의 균형"), list(tab = R$eff, title = paste0(o$z, "이(가) ", o$dep, "에 미치는 효과: 방법별 비교"), note = paste0("신뢰구간은 붓스트랩 ", o$reps, "회로 구하였다."))),
            paste0(paste(o$covs, collapse = ", "), "을(를) 써서 로지스틱 회귀의 성향점수를 추정하고 ", full, "를 구하는 가중치를 주었다. 공변량의 표준화 평균차는 절댓값으로 최대 ", .f(max(abs(A$smd))), "에서 ", .f(max(abs(C$smd))), "으로 줄었고, 유효 표본 크기는 처치 집단 ", .f(R$wts$asDF$ess[1], 0), "명, 비교 집단 ", .f(R$wts$asDF$ess[2], 0), "명이었다. 이중강건 추정값은 ", .f(e[5]), "이었다(", .cit(r), ")."))
    },
    .lplot = function(image, ggtheme, theme, ...) { if (is.null(image$state)) return(FALSE); print(.love(image$state, ggtheme, "가중 전", "가중 뒤")); TRUE },
    .dplot = function(image, ggtheme, theme, ...) { s <- image$state; if (is.null(s)) return(FALSE); print(.psplot(s$ps, s$z, s$L, ggtheme)); TRUE }))
