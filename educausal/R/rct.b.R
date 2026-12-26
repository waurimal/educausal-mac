rctClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("rctClass", inherit = rctBase, private = list(
    .run = function() {
        o <- self$options; R <- self$results; if (is.null(o$dep) || is.null(o$z)) return()
        y <- .num(self$data[[o$dep]]); tz <- .trt(self$data[[o$z]]); z <- tz$z; X <- .covs(self$data, o$covs); L <- .lab(tz$levels)
        base <- .cc(z, X); y <- y[base]; z <- z[base]; X <- X[base, , drop = FALSE]; ob <- !is.na(y)
        if (any(!base)) .msg(R, paste0("<p>처치나 공변량에 결측이 있는 ", sum(!base), "명을 뺐다.</p>"))
        # 배정된 모든 사람의 균형
        if (ncol(X)) { B <- .bal(X, z); for (i in seq_len(nrow(B))) R$bal$addRow(i, list(var = B$var[i], m1 = B$m1[i], m0 = B$m0[i], smd = B$smd[i], vr = if (is.na(B$vr[i])) "" else B$vr[i]))
            f1 <- stats::glm.fit(cbind(1, X), z, family = stats::binomial()); ch <- f1$null.deviance - f1$deviance; k <- f1$rank - 1
            R$bal$setNote("a", paste0("모든 변수의 동시 검정: χ²(", k, ") = ", .f(ch), ", p ", sub("&lt;", "<", if (stats::pchisq(ch, k, lower.tail = FALSE) < .001) "< .001" else paste("=", .fp(stats::pchisq(ch, k, lower.tail = FALSE)))), ". 표준화 평균차의 분모는 두 집단의 합동 표준편차이다.")) }
        for (g in 1:0) { s <- z == g; R$att$addRow(2 - g, list(g = L[g + 1], n = sum(s), obs = sum(s & ob), lost = sum(s & !ob), rate = 100 * mean(!ob[s]))) }
        y <- y[ob]; z <- z[ob]; X <- X[ob, , drop = FALSE]; n1 <- sum(z); n0 <- sum(1 - z); if (min(n1, n0) < 2) stop("집단마다 결과가 두 명 이상 있어야 합니다.", call. = FALSE)
        for (g in 1:0) R$desc$addRow(2 - g, list(g = L[g + 1], n = sum(z == g), m = mean(y[z == g]), sd = stats::sd(y[z == g])))
        r0 <- .rob(y, cbind(z)); R$eff$addRow(1, c(list(model = "평균 차이"), r0)); r <- r0
        if (ncol(X)) { r1 <- .rob(y, cbind(z, X)); Xc <- sweep(X, 2, colMeans(X)); r2 <- .rob(y, cbind(z, Xc, Xc * z)); R$eff$addRow(2, c(list(model = "공변량 조정(ANCOVA)"), r1)); R$eff$addRow(3, c(list(model = "공변량 조정 + 상호작용"), r2)); r <- r1
            R$eff$setNote("g", paste0("공변량 조정으로 표준오차가 ", .f(100 * (1 - r1$se / r0$se), 0), "% 줄었다.")) }
        R$eff$setNote("h", paste0("추정값 = ", L[2], " − ", L[1], ". 표준오차는 HC2 강건 표준오차이다."))
        sp <- sqrt(((n1 - 1) * stats::var(y[z == 1]) + (n0 - 1) * stats::var(y[z == 0])) / (n1 + n0 - 2)); J <- 1 - 3 / (4 * (n1 + n0) - 9)
        es <- function(e, s, nm, k) R$es$addRow(k, list(name = nm, est = J * e$est / s, lo = J * e$lo / s, hi = J * e$hi / s))
        es(r0, sp, "Hedges의 g (평균 차이)", 1); if (ncol(X)) es(r, sp, "Hedges의 g (공변량 조정)", 2); R$es$setNote("s", paste0("분모 = 두 집단의 합동 표준편차 ", .f(sp), ". 신뢰구간은 평균 차이의 구간을 분모로 나눈 근사값이다."))
        tx2 <- ""
        if (!is.null(o$recv)) { d <- .trt(self$data[[o$recv]], "실제로 받은 처치")$z[base][ob]; q <- !is.na(d); f <- .rob(d[q], cbind(z, X)[q, , drop = FALSE]); y2 <- y[q]; Z2 <- z[q]
            rr <- .rob(y2, cbind(Z2, X[q, , drop = FALSE])); w <- rr$est / f$est
            W <- cbind(1, X[q, , drop = FALSE]); zr <- stats::lm.fit(W, Z2)$residuals; dr <- stats::lm.fit(W, d[q])$residuals; yr <- stats::lm.fit(W, y2)$residuals; u <- yr - w * dr; se <- sqrt(sum(zr^2 * u^2) / sum(zr * dr)^2 * sum(q) / (sum(q) - ncol(W) - 1))
            R$comp$addRow(1, list(name = paste0(L[2], " 집단에서 실제로 받은 비율(%)"), est = 100 * mean(d[q & z == 1]), se = "", lo = "", hi = "")); R$comp$addRow(2, list(name = paste0(L[1], " 집단에서 실제로 받은 비율(%)"), est = 100 * mean(d[q & z == 0]), se = "", lo = "", hi = ""))
            R$comp$addRow(3, c(list(name = "배정의 효과(ITT)"), rr[1:4])); R$comp$addRow(4, c(list(name = "배정에 따른 사람의 효과(CACE)"), .ci(w, se, sum(q) - ncol(W) - 1)[1:4]))
            R$comp$setNote("c", "CACE = ITT ÷ 배정이 받은 비율을 높인 정도. 배정은 실제로 받는 것을 통해서만 결과에 영향을 준다고 가정한다(15장)."); tx2 <- paste0(" 배정대로 따른 사람의 효과(CACE)는 ", .f(w), "이었다.") }
        R$eplot$setState(list(y = y, z = z, L = L))
        .apa(self, c(list(list(tab = R$desc, title = paste0(o$dep, "의 집단별 기술통계")), list(tab = R$eff, title = paste0(o$z, "의 효과"), cols = c("model", "est", "se", "lo", "hi", "t", "p"), note = "표준오차는 HC2 강건 표준오차이다.")), if (ncol(X)) list(list(tab = R$bal, title = "배정 집단의 사전 특성"))),
            paste0("무작위로 배정된 ", sum(base), "명 가운데 결과가 있는 ", n1 + n0, "명을 배정된 대로 분석하였다(결측 ", .f(100 * mean(!ob), 1), "%). ", if (ncol(X)) paste0("사전 특성의 표준화 평균차는 절댓값으로 최대 ", .f(max(abs(B$smd))), "이었다. ", paste(o$covs, collapse = ", "), "을(를) 조정한 결과, "), L[2], " 집단의 ", o$dep, "은(는) ", L[1], " 집단보다 ", .dir(r), "(", .cit(r), ", ", .pt(r$p), "). 효과크기는 <i>g</i> = ", .f(J * r$est / sp), "이었다.", tx2))
    },
    .eplot = function(image, ggtheme, theme, ...) {
        s <- image$state; if (is.null(s)) return(FALSE); d <- data.frame(y = s$y, g = factor(s$L[s$z + 1], levels = s$L))
        m <- do.call(rbind, lapply(split(d$y, d$g), function(v) { e <- stats::qt(.975, length(v) - 1) * stats::sd(v) / sqrt(length(v)); data.frame(y = mean(v), lo = mean(v) - e, hi = mean(v) + e) })); m$g <- factor(rownames(m), levels = s$L); set.seed(1)
        print(ggplot2::ggplot(d, ggplot2::aes(g, y)) + ggplot2::geom_point(position = ggplot2::position_jitter(width = .13, height = 0), colour = "grey70", size = 1) + ggplot2::geom_errorbar(data = m, ggplot2::aes(ymin = lo, ymax = hi), width = .12, linewidth = .8) + ggplot2::geom_point(data = m, size = 3.4) +
            ggplot2::labs(x = self$options$z, y = self$options$dep) + ggtheme); TRUE
    }))
