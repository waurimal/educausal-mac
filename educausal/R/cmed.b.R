# 인과 매개분석: 두 회귀식(매개변수·결과)으로 자연 직접·간접효과를 g-계산으로 구한다. 민감도는 두 회귀식 오차의 상관(rho)
.med_sens <- function(a, e1, e2, rho) { r <- stats::cor(e1, e2); a * stats::sd(e1) / stats::sd(e2) * (r - rho * sqrt((1 - r^2) / (1 - rho^2))) }
cmedClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("cmedClass", inherit = cmedBase, private = list(
    .run = function() {
        o <- self$options; R <- self$results; if (is.null(o$dep) || is.null(o$z) || is.null(o$med)) return()
        if (any(c(o$med, o$z, o$dep) %in% o$covs)) stop("결과·처치·매개변수는 공변량에 다시 넣지 않습니다.", call. = FALSE)
        y <- .num(self$data[[o$dep]]); tz <- .trt(self$data[[o$z]]); z <- tz$z; m <- .num(self$data[[o$med]]); if (is.null(m)) stop("매개변수는 수이거나 값이 두 가지여야 합니다.", call. = FALSE)
        X <- .covs(self$data, o$covs); ok <- if (ncol(X)) .cc(y, z, m, X) else .cc(y, z, m); .lost(R, ok); y <- y[ok]; z <- z[ok]; m <- m[ok]; X <- X[ok, , drop = FALSE]
        if (length(unique(z)) < 2) stop("결측을 빼고 나니 처치 집단이나 비교 집단이 비어 있습니다.", call. = FALSE)
        if (length(unique(m)) < 2) stop("매개변수의 값이 모두 같습니다.", call. = FALSE)
        bin <- all(m %in% 0:1); at <- if (bin) c(0, 1) else mean(m) + c(-1, 0, 1) * stats::sd(m); G <- seq(-.9, .9, .1); f0 <- function(b) { b[is.na(b)] <- 0; b }
        g <- function(i) { yi <- y[i]; zi <- z[i]; mi <- m[i]; C <- cbind(1, X[i, , drop = FALSE]); A <- cbind(zi, C)
            if (bin) { b <- f0(suppressWarnings(stats::glm.fit(A, mi, family = stats::binomial())$coefficients)); m1 <- stats::plogis(drop(cbind(1, C) %*% b)); m0 <- stats::plogis(drop(cbind(0, C) %*% b)) } else { b <- f0(stats::lm.fit(A, mi)$coefficients); m1 <- drop(cbind(1, C) %*% b); m0 <- drop(cbind(0, C) %*% b) }
            v <- f0(stats::lm.fit(cbind(zi, mi, if (o$inter) zi * mi else 0, C), yi)$coefficients); d1 <- mean(m1 - m0)
            i0 <- v[2] * d1; i1 <- (v[2] + v[3]) * d1; e0 <- v[1] + v[3] * mean(m0); e1 <- v[1] + v[3] * mean(m1); tot <- e0 + i1
            u <- stats::lm.fit(A, mi); w <- f0(stats::lm.fit(cbind(mi, A), yi)$coefficients); a0 <- mean(mi[zi == 1]) - mean(mi[zi == 0]); w0 <- f0(stats::lm.fit(cbind(mi, zi, 1), yi)$coefficients)
            c(i0, i1, (i0 + i1) / 2, e0, e1, (e0 + e1) / 2, tot, 100 * (i0 + i1) / 2 / tot, f0(u$coefficients)[1] * w[1], a0 * w0[1], w[2], v[1] + v[3] * at, if (!bin) .med_sens(f0(u$coefficients)[1], stats::lm.fit(A, yi)$residuals, u$residuals, G)) }
        e <- unname(g(seq_along(y))); B <- .boot(g, z, o$reps, o$seed); L <- .lab(tz$levels); add <- function(T, k, lab, j) T$addRow(k, c(list(name = lab), .bootci(e[j], B[j, ])[1:4]))
        lab <- if (o$inter) c(paste0("간접효과 (직접 경로를 ", L[1], " 상태로)"), paste0("간접효과 (직접 경로를 ", L[2], " 상태로)"), "간접효과의 평균", paste0("직접효과 (매개변수를 ", L[1], " 상태로)"), paste0("직접효과 (매개변수를 ", L[2], " 상태로)"), "직접효과의 평균", "전체 효과") else c("", "", "간접효과", "", "", "직접효과", "전체 효과")
        k <- 0; for (j in 1:7) if (nzchar(lab[j])) add(R$eff, k <- k + 1, lab[j], j); add(R$eff, k + 1, "간접효과의 비율(%)", 8)
        R$eff$setNote("b", paste0("n = ", length(y), ". 신뢰구간은 붓스트랩 ", o$reps, "회(백분위수)로 구하였다. 매개변수에는 ", if (bin) "로지스틱" else "선형", " 회귀를 썼다."))
        if (sign(e[3]) != sign(e[7]) || sign(e[6]) != sign(e[7])) R$eff$setNote("p", "직접효과와 간접효과의 방향이 달라 비율은 해석하지 않는다.")
        A <- cbind(z, X); r <- .rob(m, A); v <- .ols(y, cbind(z, m, if (o$inter) z * m, 1, X)); nm <- c(paste0(o$z, " → ", o$dep, if (o$inter) paste0(" (", o$med, " = 0일 때)") else ""), paste0(o$med, " → ", o$dep, if (o$inter) paste0(" (", L[1], ")") else ""), if (o$inter) paste0(o$z, " × ", o$med))
        R$coefs$addRow(1, c(list(name = paste0(o$z, " → ", o$med)), r[c("est", "se", "lo", "hi", "p")])); if (bin) R$coefs$setNote("l", "매개변수가 0·1이면 첫 행은 비율의 차이이다."); if (length(v$b) >= length(nm)) for (j in seq_along(nm)) { q <- .ci(v$b[[j]], sqrt(v$V[j, j]), v$df); R$coefs$addRow(j + 1, c(list(name = nm[j]), q[c("est", "se", "lo", "hi", "p")])) }
        add(R$cmp, 1, "두 회귀계수의 곱 (공변량 없음)", 10); if (ncol(X)) add(R$cmp, 2, "두 회귀계수의 곱 (공변량 있음, 상호작용 없음)", 9); add(R$cmp, 3, "이 분석의 간접효과(평균)", 3)
        for (j in seq_along(at)) add(R$cde, j, if (bin) paste0(o$med, " = ", at[j]) else paste0(o$med, " = ", .f(at[j]), c(" (평균 − 1SD)", " (평균)", " (평균 + 1SD)")[j]), 11 + j)
        if (!o$inter) R$cde$setNote("i", "상호작용을 넣지 않아 어느 값에서나 같다.")
        rt <- NA; if (!bin && o$sens) { s0 <- 11 + length(at); rt <- stats::cor(stats::lm.fit(cbind(A, 1), y)$residuals, stats::lm.fit(cbind(A, 1), m)$residuals); sg <- if (rt >= 0) 1 else -1; S <- data.frame(rho = G, est = e[s0 + seq_along(G)], t(apply(B[s0 + seq_along(G), , drop = FALSE], 1, stats::quantile, c(.025, .975), na.rm = TRUE))); names(S)[3:4] <- c("lo", "hi")
            sh <- S[round(S$rho * sg, 1) >= -.1 & round(S$rho * sg, 1) <= min(.9, ceiling(abs(rt) * 10) / 10 + .1), ]; sh <- sh[order(sh$rho * sg), ]; for (i in seq_len(nrow(sh))) R$sens$addRow(i, as.list(sh[i, ])); z0 <- S$rho[S$lo <= 0 & S$hi >= 0]; z0 <- z0[z0 * sg > -.05]
            R$sens$setNote("r", paste0("ρ = ", .f(rt), "이면 간접효과가 0이 된다. 재지 못한 변수가 ", o$med, "와(과) ", o$dep, "의 남은 분산을 각각 ", .f(100 * abs(rt), 0), "%씩 설명하는 경우에 해당한다. 상호작용이 없다고 보고 계산하였다.")); R$splot$setState(list(S = S, rt = rt)) }
        else if (bin && o$sens) .msg(R, "<p>매개변수가 0·1이면 민감도 분석을 하지 않는다.</p>")
        q <- function(j) .bootci(e[j], B[j, ]); R$dplot$setState(data.frame(name = c("전체 효과", "직접효과", "간접효과"), est = e[c(7, 6, 3)], lo = c(q(7)$lo, q(6)$lo, q(3)$lo), hi = c(q(7)$hi, q(6)$hi, q(3)$hi)))
        .apa(self, list(list(tab = R$eff, title = paste0(o$z, "이(가) ", o$med, "을(를) 거쳐 ", o$dep, "에 미치는 효과"), note = paste0("신뢰구간은 붓스트랩 ", o$reps, "회로 구하였다."))),
            paste0(if (ncol(X)) paste0(paste(o$covs, collapse = ", "), "을(를) 통제하고 ") else "공변량을 통제하지 않고 ", "매개변수와 결과의 회귀식", if (o$inter) "(처치와 매개변수의 상호작용 포함)", "으로 자연 직접효과와 간접효과를 구하였다. 전체 효과는 ", .f(e[7]), "(", .cit(q(7)), ")이고, 이 가운데 ", o$med, "을(를) 거치는 간접효과는 ", .f(e[3]), "(", .cit(q(3)), "), 나머지 직접효과는 ", .f(e[6]), "(", .cit(q(6)), ")이었다.", if (is.finite(rt)) paste0(" 민감도 분석에서 두 회귀식 오차의 상관이 ", .f(rt), "이면 간접효과가 0이 되었다."), " 이 해석은 처치와 매개변수 모두에 재지 못한 혼재가 없고, 처치의 영향을 받은 혼재변수도 없다는 가정에 달려 있다."))
    },
    .dplot = function(image, ggtheme, theme, ...) { d <- image$state; if (is.null(d)) return(FALSE); d$name <- factor(d$name, levels = c("직접효과", "간접효과", "전체 효과"))
        print(ggplot2::ggplot(d, ggplot2::aes(est, name)) + ggplot2::geom_vline(xintercept = 0, linetype = 2, colour = "grey50") + ggplot2::geom_errorbar(ggplot2::aes(xmin = lo, xmax = hi), width = .15, orientation = "y") + ggplot2::geom_point(size = 3) + ggplot2::labs(x = "추정값과 95% 신뢰구간", y = NULL) + ggtheme); TRUE },
    .splot = function(image, ggtheme, theme, ...) { s <- image$state; if (is.null(s)) return(FALSE); d <- s$S
        print(ggplot2::ggplot(d, ggplot2::aes(rho, est)) + ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi), fill = "grey85") + ggplot2::geom_hline(yintercept = 0, colour = "grey50") + ggplot2::geom_vline(xintercept = s$rt, linetype = 2) + ggplot2::geom_line(linewidth = .9) + ggplot2::annotate("point", x = 0, y = d$est[which.min(abs(d$rho))], size = 3) + ggplot2::scale_x_continuous(breaks = seq(-.8, .8, .2)) + ggplot2::labs(x = "두 회귀식 오차의 상관 ρ (점 = 혼재가 없을 때, 점선 = 간접효과가 0)", y = "간접효과") + ggtheme); TRUE }))
