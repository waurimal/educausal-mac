gcompClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("gcompClass", inherit = gcompBase, private = list(
    .run = function() {
        o <- self$options; R <- self$results; if (is.null(o$dep) || is.null(o$z) || !length(o$covs)) return()
        y <- .num(self$data[[o$dep]]); tz <- .trt(self$data[[o$z]]); z <- tz$z; L <- .lab(tz$levels); X <- .covs(self$data, o$covs); ok <- .cc(y, z, X); .lost(R, ok); y <- y[ok]; z <- z[ok]; X <- X[ok, , drop = FALSE]
        bin <- o$family == "logit"; if (bin && any(!y %in% 0:1)) stop("로지스틱 회귀를 쓰려면 결과 변수가 0과 1이어야 합니다.", call. = FALSE)
        con <- apply(X, 2, function(v) length(unique(v)) > 2); W <- X; if (o$quad && any(con)) { S <- sweep(X[, con, drop = FALSE], 2, colMeans(X[, con, drop = FALSE]))^2; colnames(S) <- paste0(colnames(S), "²"); W <- cbind(X, S) }
        fam <- if (bin) stats::binomial() else NULL; ft <- function(M, v) { b <- if (bin) suppressWarnings(stats::glm.fit(M, v, family = fam)$coefficients) else stats::lm.fit(M, v)$coefficients; b[is.na(b)] <- 0; b }; inv <- if (bin) stats::plogis else identity
        g <- function(i) { yi <- y[i]; zi <- z[i]; Wi <- cbind(1, W[i, , drop = FALSE])
            if (o$inter) { p1 <- inv(Wi %*% ft(Wi[zi == 1, , drop = FALSE], yi[zi == 1])); p0 <- inv(Wi %*% ft(Wi[zi == 0, , drop = FALSE], yi[zi == 0])) } else { b <- ft(cbind(zi, Wi), yi); p1 <- inv(cbind(1, Wi) %*% b); p0 <- inv(cbind(0, Wi) %*% b) }
            e <- p1 - p0; c(mean(e), mean(e[zi == 1]), mean(e[zi == 0]), mean(p1), mean(p0), mean(yi[zi == 1]) - mean(yi[zi == 0])) }
        e <- g(seq_along(y)); B <- .boot(g, z, o$reps, o$seed); lab <- c("ATE (모든 사람)", "ATT (처치를 받은 사람)", "ATU (받지 않은 사람)"); r <- NULL
        for (k in 1:3) { q <- .bootci(e[k], B[k, ]); if (k == 1) r <- q; R$eff$addRow(k, c(list(name = lab[k], n = c(length(y), sum(z), sum(1 - z))[k]), q[1:4])) }
        R$eff$setNote("b", paste0("표준오차와 신뢰구간은 붓스트랩 ", o$reps, "회(백분위수)로 구하였다. ", if (o$inter) "처치 집단과 비교 집단에 회귀식을 따로 맞추었다." else "두 집단의 기울기가 같다고 가정하였다(세 효과가 같아진다)."))
        c0 <- .bootci(e[6], B[6, ]); R$cmp$addRow(1, c(list(name = "단순 평균 차이"), c0[1:4])); co <- .rob(y, cbind(z, W)); R$cmp$addRow(2, c(list(name = "회귀계수(기울기가 같다고 가정)"), co[1:4])); R$cmp$addRow(3, c(list(name = "표준화 ATE"), r[1:4]))
        q <- .bootci(e[4], B[4, ]); R$po$addRow(1, c(list(name = paste0("모두 ", L[2])), q[1:4])); q <- .bootci(e[5], B[5, ]); R$po$addRow(2, c(list(name = paste0("모두 ", L[1])), q[1:4]))
        k <- 0; for (j in which(con)) { a <- range(X[z == 1, j]); b <- range(X[z == 0, j]); R$sup$addRow(k <- k + 1, list(var = colnames(X)[j], r1 = paste0(.f(a[1]), " ~ ", .f(a[2])), r0 = paste0(.f(b[1]), " ~ ", .f(b[2])), o1 = 100 * mean(X[z == 1, j] < b[1] | X[z == 1, j] > b[2]), o0 = 100 * mean(X[z == 0, j] < a[1] | X[z == 0, j] > a[2]), smd = .bal(X[, j, drop = FALSE], z)$smd)) }
        if (any(con)) { j <- which(con)[1]; R$fplot$setState(list(x = X[, j], y = y, z = z, L = L, nm = colnames(X)[j], quad = o$quad, bin = bin)) }
        .apa(self, list(list(tab = R$eff, title = paste0(o$z, "이(가) ", o$dep, "에 미치는 평균 효과(g-계산)"), note = paste0("신뢰구간은 붓스트랩 ", o$reps, "회로 구하였다."))),
            paste0(paste(o$covs, collapse = ", "), "을(를) 통제변수로 ", if (o$inter) "처치 집단과 비교 집단에 회귀식을 따로" else "두 집단에 공통인 회귀식을", " 맞추고, 예측한 두 잠재적 결과의 차이를 평균하였다(g-계산). 평균 처치효과(ATE)는 ", .f(e[1]), "(", .cit(r), "), 처치 집단의 평균 효과(ATT)는 ", .f(e[2]), "이었다. 통제하기 전의 평균 차이는 ", .f(e[6]), "이었다. 이 추정값은 통제한 변수 말고는 혼재가 없다는 가정에 달려 있다."))
    },
    .fplot = function(image, ggtheme, theme, ...) {
        s <- image$state; if (is.null(s)) return(FALSE); d <- data.frame(x = s$x, y = s$y, g = factor(s$L[s$z + 1], levels = s$L)); gr <- seq(min(d$x), max(d$x), length.out = 80); P <- NULL
        for (l in s$L) { v <- d[d$g == l, ]; M <- function(x) if (s$quad) cbind(1, x, x^2) else cbind(1, x); b <- if (s$bin) suppressWarnings(stats::glm.fit(M(v$x), v$y, family = stats::binomial())$coefficients) else stats::lm.fit(M(v$x), v$y)$coefficients; p <- drop(M(gr) %*% b); P <- rbind(P, data.frame(x = gr, y = if (s$bin) stats::plogis(p) else p, g = l, inn = ifelse(gr >= min(v$x) & gr <= max(v$x), "자료가 있는 곳", "외삽"))) }
        P$g <- factor(P$g, levels = s$L)
        print(ggplot2::ggplot(d, ggplot2::aes(x, y)) + ggplot2::geom_point(ggplot2::aes(shape = g), colour = "grey55", size = 1.3) + ggplot2::geom_line(data = P, ggplot2::aes(group = interaction(g, inn), linetype = inn), linewidth = .3) + ggplot2::geom_line(data = P[P$inn != "외삽", ], ggplot2::aes(group = g, linewidth = g)) +
            ggplot2::scale_shape_manual(values = c(1, 17)) + ggplot2::scale_linewidth_manual(values = c(.7, 1.5)) + ggplot2::scale_linetype_manual(values = c("외삽" = 2, "자료가 있는 곳" = 1), guide = "none") + ggplot2::labs(x = s$nm, y = self$options$dep, shape = self$options$z, linewidth = self$options$z) + ggtheme); TRUE
    }))
