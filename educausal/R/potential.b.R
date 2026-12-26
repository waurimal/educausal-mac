potentialClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("potentialClass", inherit = potentialBase, private = list(
    .run = function() {
        o <- self$options; if (is.null(o$y1) || is.null(o$y0) || is.null(o$z)) return()
        d <- data.frame(y1 = .num(self$data[[o$y1]]), y0 = .num(self$data[[o$y0]]), z = .trt(self$data[[o$z]])$z)
        d <- d[stats::complete.cases(d), ]; if (nrow(d) < 4 || length(unique(d$z)) < 2) stop("두 집단에 모두 사람이 있어야 합니다.")
        d$y <- ifelse(d$z == 1, d$y1, d$y0); R <- self$results
        f <- function(v) formatC(v, format = "f", digits = 1); hide <- isTRUE(o$mask)
        for (i in seq_len(min(o$nshow, nrow(d)))) R$people$addRow(i, list(id = i, y1 = if (hide && d$z[i] == 0) "?" else f(d$y1[i]), y0 = if (hide && d$z[i] == 1) "?" else f(d$y0[i]),
            eff = if (hide) "?" else f(d$y1[i] - d$y0[i]), z = d$z[i], y = d$y[i]))
        g <- function(k, nm, who, s) R$effects$addRow(k, list(name = nm, who = who, n = sum(s), m1 = mean(d$y1[s]), m0 = mean(d$y0[s]), eff = mean(d$y1[s] - d$y0[s])))
        t1 <- d$z == 1; g("ate", "ATE", "모든 사람", rep(TRUE, nrow(d))); g("att", "ATT", "처치를 받은 사람", t1); g("atu", "ATU", "처치를 받지 않은 사람", !t1)
        e <- d$y1 - d$y0; ATE <- mean(e); ATT <- mean(e[t1]); ATU <- mean(e[!t1]); sb <- mean(d$y0[t1]) - mean(d$y0[!t1]); nv <- mean(d$y[t1]) - mean(d$y[!t1])
        a <- function(k, p, m, v) R$decomp$addRow(k, list(part = p, form = m, val = v))
        a(1, "단순 평균 차이", "처치 집단 평균 − 비교 집단 평균", nv); a(2, "ATT", "처치를 받은 사람의 평균 효과", ATT); a(3, "선택 편의", "처치 집단의 Y(0) 평균 − 비교 집단의 Y(0) 평균", sb)
        a(4, "ATE", "모든 사람의 평균 효과", ATE); a(5, "효과 차이 편향", "(1 − 처치 비율) × (ATT − ATU)", (1 - mean(t1)) * (ATT - ATU))
        R$decomp$setNote("a", "단순 평균 차이 = ATT + 선택 편의 = ATE + 선택 편의 + 효과 차이 편향")
        if (isTRUE(o$rerand)) {
            set.seed(o$seed); n1 <- sum(t1); n <- nrow(d)
            v <- replicate(o$reps, { s <- sample.int(n, n1); mean(d$y1[s]) - mean(d$y0[-s]) })
            b <- function(k, q, x) R$rr$addRow(k, list(q = q, val = x))
            b(1, "참 ATE", ATE); b(2, "무작위 배정에서 얻은 평균 차이의 평균", mean(v)); b(3, "평균 차이의 표준편차", stats::sd(v)); b(4, "실제 배정에서 얻은 평균 차이", nv)
            R$rplot$setState(list(v = v, ate = ATE, nv = nv))
        }
        .apa(self, list(list(tab = R$effects, title = "추정 대상별 평균 효과"), list(tab = R$decomp, title = "단순 평균 차이의 분해")), paste0("두 잠재적 결과를 모두 아는 가상 자료 ", nrow(d), "명에서 평균 처치효과(ATE)는 ", .f(ATE), ", 처치 집단의 평균 효과(ATT)는 ", .f(ATT), ", 비처치 집단의 평균 효과(ATU)는 ", .f(ATU), "이었다. 실제 배정에서 관찰된 단순 평균 차이는 ", .f(nv), "이었으며, 여기에는 ", .f(sb), "의 선택 편의가 섞여 있다."))
    },
    .rplot = function(image, ggtheme, theme, ...) {
        s <- image$state; if (is.null(s)) return(FALSE)
        print(ggplot2::ggplot(data.frame(v = s$v), ggplot2::aes(v)) + ggplot2::geom_histogram(bins = 35, fill = "grey80", colour = "grey40") +
            ggplot2::geom_vline(xintercept = s$ate, linewidth = 1) + ggplot2::geom_vline(xintercept = s$nv, linetype = 2, linewidth = 1) +
            ggplot2::labs(x = "평균 차이 (실선 = 참 ATE, 점선 = 실제 배정의 평균 차이)", y = "횟수") + ggtheme)
        TRUE
    }))
