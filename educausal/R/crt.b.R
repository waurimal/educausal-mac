crtClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("crtClass", inherit = crtBase, private = list(
    .run = function() {
        o <- self$options; R <- self$results; if (is.null(o$dep) || is.null(o$z) || is.null(o$cluster)) return()
        y <- .num(self$data[[o$dep]]); tz <- .trt(self$data[[o$z]]); z <- tz$z; L <- .lab(tz$levels); cl <- as.character(self$data[[o$cluster]]); X <- .covs(self$data, c(o$covs))
        if (!is.null(o$block)) { b <- factor(self$data[[o$block]]); D <- stats::model.matrix(~b, stats::model.frame(~b, na.action = stats::na.pass))[, -1, drop = FALSE]; colnames(D) <- paste0("block", seq_len(ncol(D))); X <- cbind(X, D) }
        ok <- .cc(y, z, X, cl); .lost(R, ok); y <- y[ok]; z <- z[ok]; X <- X[ok, , drop = FALSE]; cl <- cl[ok]
        zc <- tapply(z, cl, mean); if (any(!zc %in% 0:1)) stop("한 군집 안에 처치와 비교가 섞여 있습니다. 군집을 통째로 배정한 자료가 아니면 '무작위 실험'을 쓰세요.", call. = FALSE)
        G <- length(zc); nj <- as.numeric(table(cl)[names(zc)]); if (min(sum(zc), sum(1 - zc)) < 2) stop("집단마다 군집이 두 개 이상 있어야 합니다.", call. = FALSE)
        for (g in 1:0) R$desc$addRow(2 - g, list(g = L[g + 1], j = sum(zc == g), n = sum(z == g), m = mean(y[z == g]), sd = stats::sd(y[z == g])))
        d <- data.frame(y, z, X); names(d) <- c("y", "z", if (ncol(X)) paste0("x", seq_len(ncol(X)))); d$cl <- factor(cl)
        fit <- function(v) { f <- y ~ 1; f[[3]] <- Reduce(function(a, b) call("+", a, b), lapply(v, as.name)); nlme::lme(fixed = f, random = ~ 1 | cl, data = d, method = "REML", control = nlme::lmeControl(returnObject = TRUE, opt = "optim")) }
        vc <- function(f) { s <- as.numeric(nlme::VarCorr(f)[, "Variance"]); c(s[1], s[2]) }
        m0 <- fit("z"); v0 <- vc(m0); icc <- v0[1] / sum(v0); nb <- (sum(nj) - sum(nj^2) / sum(nj)) / (G - 1); de <- 1 + (nb - 1) * icc
        put <- function(i, q, v) R$iccT$addRow(i, list(q = q, val = v)); put(1, "군집 사이 분산", v0[1]); put(2, "군집 안 분산", v0[2]); put(3, "급내상관(ICC)", icc); put(4, "평균 군집 크기", mean(nj)); put(5, "설계 효과", de); put(6, "유효 표본 크기", sum(nj) / de)
        R$iccT$setNote("i", "처치 여부만 넣은 다층모형에서 구하였다. 설계 효과 = 1 + (군집 크기 − 1) × ICC.")
        add <- function(i, nm, r) R$eff$addRow(i, c(list(model = nm), r[c("est", "se", "lo", "hi", "t", "df", "p")])); XX <- cbind(z, X)
        add(1, "군집을 무시한 회귀", .rob(y, XX, kind = "OLS")); k <- 1
        ag <- rowsum(cbind(y, XX), cl) / as.numeric(table(cl)); am <- .rob(ag[, 1], ag[, -1, drop = FALSE], kind = "OLS"); if (G - ncol(XX) - 1 > 1) add(k <- k + 1, "군집 평균의 회귀", am)
        r2 <- .rob(y, XX, cl = cl, kind = "CR2"); add(k <- k + 1, "군집 강건 표준오차(CR2)", r2)
        mm <- fit(setdiff(names(d), c("y", "cl"))); s <- summary(mm)$tTable["z", ]; r3 <- .ci(s[[1]], s[[2]], s[[3]]); add(k + 1, "다층모형(임의절편)", r3); v1 <- vc(mm)
        R$eff$setNote("e", paste0("추정값 = ", L[2], " − ", L[1], if (length(o$covs)) paste0(". 공변량: ", .join(o$covs)) else "", if (!is.null(o$block)) paste0(". 층: ", o$block) else "", ". CR2는 Satterthwaite 자유도, 다층모형은 군집 수에 따른 자유도를 쓴다."))
        sd0 <- sqrt(sum(v0)); R$es$addRow(1, list(name = "표준화 효과(전체 표준편차)", est = r3$est / sd0, lo = r3$lo / sd0, hi = r3$hi / sd0)); if (G < 20) .msg(R, paste0("<p>군집이 ", G, "개뿐이다. 다층모형보다 자유도를 보정한 결과(CR2나 군집 평균)를 중심으로 해석하는 편이 안전하다.</p>"))
        R$cplot$setState(data.frame(m = as.numeric(tapply(y, cl, mean)), g = factor(L[zc + 1], levels = L), n = nj))
        .apa(self, list(list(tab = R$desc, title = "집단별 군집 수와 기술통계"), list(tab = R$eff, title = paste0(o$z, "의 효과: 분석 방법별 비교"), note = "CR2 = 자유도를 보정한 군집 강건 표준오차.")),
            paste0("군집 ", G, "개(학생 ", length(y), "명)를 통째로 배정한 실험을 임의절편 다층모형으로 분석하였다. 급내상관은 ", sub("^0", "", .f(icc)), ", 설계 효과는 ", .f(de), "이었다. ", L[2], " 집단의 ", o$dep, "은(는) ", L[1], " 집단보다 ", .dir(r3), "(", .cit(r3), ", <i>t</i>(", .f(r3$df, 0), ") = ", .f(r3$t), ", ", .pt(r3$p), "). 군집 강건 표준오차(CR2)로 구한 신뢰구간은 [", .f(r2$lo), ", ", .f(r2$hi), "]이었다."))
    },
    .cplot = function(image, ggtheme, theme, ...) {
        s <- image$state; if (is.null(s)) return(FALSE); set.seed(1)
        print(ggplot2::ggplot(s, ggplot2::aes(g, m)) + ggplot2::geom_point(ggplot2::aes(size = n), shape = 21, fill = "grey80", position = ggplot2::position_jitter(width = .12, height = 0)) + ggplot2::stat_summary(fun = mean, geom = "crossbar", width = .35, linewidth = .5) +
            ggplot2::scale_size(range = c(1.5, 5)) + ggplot2::labs(x = self$options$z, y = paste0("군집 평균 (", self$options$dep, ")"), size = "인원") + ggtheme); TRUE
    }))
