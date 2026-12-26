adjcompClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("adjcompClass", inherit = adjcompBase, private = list(
    .run = function() {
        o <- self$options; R <- self$results; if (is.null(o$dep) || is.null(o$z)) return()
        y <- .num(self$data[[o$dep]]); tz <- .trt(self$data[[o$z]]); z <- tz$z; cv <- o$covs
        C <- lapply(cv, function(v) { x <- self$data[[v]]; n <- .num(x); if (is.null(n)) stats::model.matrix(~x, stats::model.frame(~x, na.action = stats::na.pass))[, -1, drop = FALSE] else matrix(n, ncol = 1) }); names(C) <- cv
        ok <- stats::complete.cases(data.frame(y, z, if (length(C)) do.call(cbind, C) else z))
        S <- list(character()); if (o$single) S <- c(S, as.list(cv))
        for (s in .split(o$sets, ";")) { v <- .split(s); b <- setdiff(v, cv); if (length(b)) stop(paste0("통제변수 후보에 없는 변수입니다: ", .join(b))); S <- c(S, list(v)) }
        if (length(cv) > 1) S <- c(S, list(cv)); S <- S[!duplicated(lapply(S, sort))]
        P <- NULL
        for (i in seq_along(S)) {
            X <- cbind(z, if (length(S[[i]])) do.call(cbind, C[S[[i]]])); r <- .reg1(y[ok], X[ok, , drop = FALSE]); if (i == 1) r0 <- r$est
            lab <- if (!length(S[[i]])) "없음" else if (length(cv) > 2 && setequal(S[[i]], cv)) "후보 모두" else .join(S[[i]])
            R$tab$addRow(i, c(list(set = lab), r, list(diff = if (i == 1) "" else r$est - r0))); P <- rbind(P, data.frame(lab, est = r$est, lo = r$lo, hi = r$hi))
        }
        R$tab$setNote("z", paste0("추정값 = ", o$z, "의 ", tz$levels[2], " − ", tz$levels[1], ". 통제변수 후보에 결측이 없는 같은 사람들로 모든 모형을 비교하였다."))
        tr <- suppressWarnings(as.numeric(o$truth)); if (length(tr) && is.finite(tr)) R$tab$setNote("t", paste0("참값: ", tr))
        R$cplot$setState(list(P = P, tr = tr))
        .apa(self, list(list(tab = R$tab, title = "통제변수에 따른 처치효과 추정값", cols = c("set", "est", "se", "lo", "hi", "t", "p"))), paste0("통제변수를 달리하여 ", o$z, "의 효과를 비교하였다(<i>n</i> = ", sum(ok), "). 아무것도 통제하지 않은 차이는 ", .f(P$est[1]), "이었고, 통제변수에 따라 추정값은 ", .f(min(P$est)), "에서 ", .f(max(P$est)), "까지 달라졌다. 주된 분석으로 삼은 통제변수와 그렇게 정한 까닭을 인과 그래프로 밝힌다."))
        if (!is.null(o$strata)) { s <- self$data[[o$strata]]; k <- 0
            for (l in if (is.factor(s)) levels(droplevels(s)) else sort(unique(s))) { q <- !is.na(s) & as.character(s) == as.character(l) & !is.na(y) & !is.na(z); k <- k + 1
                m <- function(g) if (any(q & z == g)) mean(y[q & z == g]) else NaN; R$stab$addRow(k, list(s = as.character(l), n0 = sum(q & z == 0), m0 = m(0), n1 = sum(q & z == 1), m1 = m(1), d = m(1) - m(0))) } }
    },
    .cplot = function(image, ggtheme, theme, ...) {
        s <- image$state; if (is.null(s)) return(FALSE); P <- s$P; P$lab <- factor(P$lab, levels = rev(P$lab))
        p <- ggplot2::ggplot(P, ggplot2::aes(est, lab)) + ggplot2::geom_vline(xintercept = 0, colour = "grey60")
        if (length(s$tr) && is.finite(s$tr)) p <- p + ggplot2::geom_vline(xintercept = s$tr, linetype = 2)
        print(p + ggplot2::geom_errorbarh(ggplot2::aes(xmin = lo, xmax = hi), height = .2) + ggplot2::geom_point(size = 2.8) +
            ggplot2::labs(x = paste0("처치효과 추정값", if (length(s$tr) && is.finite(s$tr)) " (점선 = 참값)" else ""), y = "통제한 변수") + ggtheme)
        TRUE
    }))
