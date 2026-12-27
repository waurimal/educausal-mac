psweightClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("psweightClass", inherit = psweightBase, private = list(
    .run = function() {
        o <- self$options; R <- self$results; if (is.null(o$dep) || is.null(o$z) || !length(o$covs)) return()
        y <- .num(self$data[[o$dep]]); tz <- .trt(self$data[[o$z]]); z <- tz$z; L <- .lab(tz$levels); X <- .covs(self$data, o$covs); ml <- !is.null(o$cluster); cl <- if (ml) as.character(self$data[[o$cluster]]) else rep("1", length(y)); ok <- .cc(y, z, X, cl); y <- y[ok]; z <- z[ok]; X <- X[ok, , drop = FALSE]; cl <- cl[ok]; est <- o$estimand
        ms <- if (any(!ok)) paste0("<p>결측이 있는 ", sum(!ok), "명을 빼고 ", sum(ok), "명으로 분석하였다.</p>") else character(); up <- FALSE; ct <- list(); lam <- lay <- NA
        if (ml) { I <- .clinfo(z, cl); if (I$G < 4) stop("군집이 너무 적습니다. 학교나 학급의 번호를 넣었는지 확인하세요.", call. = FALSE); if (all(I$n == 1)) stop("군집마다 한 명뿐입니다. 군집 변수에 학생 번호를 넣지 않았는지 확인하세요.", call. = FALSE)
            ct <- list("군집 수" = paste0(I$G, "개"), "처치와 비교가 모두 있는 군집" = paste0(length(I$mix), "개"), "군집의 크기" = paste0(min(I$n), "~", max(I$n), "명")); icc <- .icc(y, cl); up <- !length(I$mix)
            if (up) { ct[["분석 단위"]] <- "군집(처치가 군집에 통째로 주어짐)"; ms <- c(ms, paste0("<p>한 군집 안에서는 모두 처치를 받았거나 모두 받지 않았다. 군집마다 평균을 내어 ", I$G, "개의 군집을 견주었다. 성향점수 모형의 설정은 쓰지 않으며, 표의 인원은 군집의 수이다.</p>"))
                M <- .clmean(cbind(y, z, X), cl); y <- as.numeric(M[, 1]); z <- as.integer(round(M[, 2])); X <- M[, -(1:2), drop = FALSE]; rownames(X) <- NULL
            } else ct[["군집마다 처치를 받은 비율"]] <- paste0(paste(round(range(I$m) * 100), collapse = "~"), "%")
            ct[["결과 변수의 급내상관(ICC)"]] <- .f(icc) }
        st <- ml && !up; pm <- if (st) o$psmodel else "none"
        if (st) { if (I$G < 20) ms <- c(ms, paste0("<p>군집이 ", I$G, "개뿐이어서 표준오차와 신뢰구간을 믿기 어렵다.</p>"))
            if (pm == "fixed" && length(I$mix) < I$G) { k <- cl %in% I$mix; ms <- c(ms, paste0("<p>고정효과 모형에서는 처치나 비교 한쪽만 있는 군집 ", I$G - length(I$mix), "개(", sum(!k), "명)의 성향점수를 구할 수 없어 뺐다.</p>")); y <- y[k]; z <- z[k]; X <- X[k, , drop = FALSE]; cl <- cl[k] }
            G0 <- match(cl, unique(cl)); if (pm == "fixed") lam <- lay <- 0
            if (pm == "random") { tau <- .tau(X, z, G0); lam <- 1 / tau^2; ct[["성향점수 모형의 군집 표준편차(로짓)"]] <- .f(tau); d <- data.frame(y, z, X); names(d) <- c("y", "z", paste0("x", seq_len(ncol(X)))); d$cl <- factor(cl); h <- y ~ z; h[[3]] <- Reduce(function(a, b) call("+", a, b), lapply(names(d)[-c(1, ncol(d))], as.name))
                v <- as.numeric(nlme::VarCorr(nlme::lme(fixed = h, random = ~ 1 | cl, data = d, control = nlme::lmeControl(returnObject = TRUE, opt = "optim")))[, "Variance"]); lay <- v[2] / max(v[1], 1e-8) } }
        psf <- function(X, z, g) if (pm == "none") as.numeric(.ps(X, z)$fitted.values) else .pirls(X, z, g, lam)$p
        h <- function(p) switch(est, ATE = rep(1, length(p)), ATT = p, ATU = 1 - p, ATO = p * (1 - p))
        wt <- function(p, z) { w <- h(p) * ifelse(z == 1, 1 / p, 1 / (1 - p)); if (o$trim < 100) { c1 <- stats::quantile(w[z == 1], o$trim / 100); c0 <- stats::quantile(w[z == 0], o$trim / 100); w <- pmin(w, ifelse(z == 1, c1, c0)) }; w }
        g <- function(i, gi = if (st) G0) { yi <- y[i]; zi <- z[i]; Xi <- X[i, , drop = FALSE]; p <- pmin(pmax(psf(Xi, zi, gi), 1e-6), 1 - 1e-6); w <- wt(p, zi); a <- zi == 1; M <- cbind(1, Xi)
            fit <- function(s) { b <- stats::lm.fit(M[s, , drop = FALSE], yi[s])$coefficients; b[is.na(b)] <- 0; drop(M %*% b) }; if (pm == "none") { m1 <- fit(a); m0 <- fit(!a) } else { C <- sweep(Xi, 2, colMeans(Xi)); Q <- cbind(zi, zi * C, C); Q <- if (lay > 0) cbind(1, Q) else Q; s <- as.integer(lay > 0); b <- .pwls(Q, yi, rep(1, length(yi)), gi, lay); j <- ncol(C); base <- b$u[gi] + (if (s) b$b[1] else 0) + drop(C %*% b$b[s + 1 + j + seq_len(j)]); m0 <- base; m1 <- base + b$b[s + 1] + drop(C %*% b$b[s + 1 + seq_len(j)]) }; ipw <- .wm(yi[a], w[a]) - .wm(yi[!a], w[!a])
            dr <- .wm(m1 - m0, h(p)) + .wm((yi - m1)[a], w[a]) - .wm((yi - m0)[!a], w[!a])
            q <- cut(p, unique(stats::quantile(p, 0:o$strata / o$strata)), include.lowest = TRUE, labels = FALSE); S <- sapply(split(seq_along(yi), q), function(j) c(mean(yi[j][zi[j] == 1]) - mean(yi[j][zi[j] == 0]), sum(h(p)[j]))); u <- is.finite(S[1, ])
            c(mean(yi[a]) - mean(yi[!a]), sum(S[1, u] * S[2, u]) / sum(S[2, u]), ipw, .wm(m1 - m0, h(p)), dr) }
        p <- psf(X, z, if (st) G0); if (any(p > 1 - 1e-8 | p < 1e-8) || (pm == "none" && !is.null(attr(.ps(X, z)$fitted.values, "sep")))) ms <- c(ms, "<p style='color:#a33'>성향점수가 0이나 1에 붙은 사람이 있다. 공변량이 처치를 거의 완전히 가르므로 가중치를 믿기 어렵다.</p>"); if (length(ms)) .msg(R, paste(ms, collapse = ""))
        p <- pmin(pmax(p, 1e-6), 1 - 1e-6); w <- wt(p, z); e <- g(seq_along(y)); B <- if (st) .bootcl(g, G0, o$reps, o$seed, length(e)) else .boot(g, z, o$reps, o$seed); nm <- c("단순 평균 차이", paste0("성향점수 ", o$strata, "층 층화"), "역확률 가중", "회귀 조정(g-계산)", "이중강건(AIPW)"); if (est == "ATO") nm[3] <- "중첩 가중"
        for (k in 1:5) R$eff$addRow(k, c(list(name = nm[k]), .bootci(e[k], B[k, ])[1:4])); full <- c(ATE = "ATE(모든 사람)", ATT = "ATT(처치를 받은 사람)", ATU = "ATU(받지 않은 사람)", ATO = "ATO(두 집단이 겹치는 사람)")[[est]]
        R$eff$setNote("b", paste0("추정 대상 = ", full, ". 성향점수 추정까지 되풀이한 붓스트랩 ", o$reps, "회의 표준오차와 백분위수 신뢰구간이다.", if (st) paste0(" 붓스트랩에서는 군집을 통째로 뽑았다.", c(none = "", fixed = " 회귀 조정과 이중강건의 결과 모형에도 군집 고정효과를 넣었다.", random = " 회귀 조정과 이중강건의 결과 모형에도 군집의 임의절편을 넣었다.")[[pm]])))
        for (a in 1:0) { s <- z == a; v <- w[s] * sum(s) / sum(w[s]); R$wts$addRow(2 - a, list(g = L[a + 1], n = sum(s), min = min(v), med = stats::median(v), max = max(v), ess = sum(v)^2 / sum(v^2))) }
        R$wts$setNote("w", paste0("집단마다 평균이 1이 되도록 맞춘 가중치이다.", if (o$trim < 100) paste0(" 위쪽 ", 100 - o$trim, "%의 가중치를 ", o$trim, "백분위수로 잘랐다.")))
        if (ml) .cltab(R, ct); XX <- cbind(X, if (st) .clbal(X, cl)); A <- .bal(XX, z); C <- .bal(XX, z, w); na <- function(v) if (is.na(v)) "" else v; for (i in seq_len(nrow(A))) R$bal$addRow(i, list(var = A$var[i], b = A$smd[i], a = C$smd[i], vb = na(A$vr[i]), va = na(C$vr[i])))
        q <- cut(p, unique(stats::quantile(p, 0:o$strata / o$strata)), include.lowest = TRUE, labels = FALSE); for (k in sort(unique(q))) { j <- q == k; R$str$addRow(k, list(s = k, rng = paste0(.f(min(p[j])), " ~ ", .f(max(p[j]))), n1 = sum(z[j]), n0 = sum(1 - z[j]), d = mean(y[j & z == 1]) - mean(y[j & z == 0]))) }
        R$lplot$setState(data.frame(var = A$var, b = A$smd, a = C$smd)); R$dplot$setState(list(ps = p, z = z, L = L)); r <- .bootci(e[5], B[5, ])
        .apa(self, list(list(tab = R$bal, title = "가중 전후의 균형"), list(tab = R$eff, title = paste0(o$z, "이(가) ", o$dep, "에 미치는 효과: 방법별 비교"), note = paste0("신뢰구간은 붓스트랩 ", o$reps, "회로 구하였다."))),
            paste0(if (up) "처치가 군집에 통째로 주어졌으므로 군집 평균을 분석하였다. ", paste(o$covs, collapse = ", "), "을(를) 써서 ", c(none = "", fixed = "군집 고정효과를 넣은 ", random = "군집의 임의절편을 넣은 ")[[pm]], "로지스틱 회귀의 성향점수를 추정하고 ", full, "를 구하는 가중치를 주었다. 공변량의 표준화 평균차는 절댓값으로 최대 ", .f(max(abs(A$smd))), "에서 ", .f(max(abs(C$smd))), "으로 줄었고, 유효 표본 크기는 처치 집단 ", .f(R$wts$asDF$ess[1], 0), if (up) "개 군집" else "명", ", 비교 집단 ", .f(R$wts$asDF$ess[2], 0), if (up) "개 군집" else "명", "이었다. 이중강건 추정값은 ", .f(e[5]), "이었다(", .cit(r), ")."))
    },
    .lplot = function(image, ggtheme, theme, ...) { if (is.null(image$state)) return(FALSE); print(.love(image$state, ggtheme, "가중 전", "가중 뒤")); TRUE },
    .dplot = function(image, ggtheme, theme, ...) { s <- image$state; if (is.null(s)) return(FALSE); print(.psplot(s$ps, s$z, s$L, ggtheme)); TRUE }))
