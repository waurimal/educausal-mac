psmatchClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("psmatchClass", inherit = psmatchBase, private = list(
    .run = function() {
        o <- self$options; R <- self$results; if (is.null(o$dep) || is.null(o$z) || !length(o$covs)) return()
        y <- .num(self$data[[o$dep]]); tz <- .trt(self$data[[o$z]]); z <- tz$z; L <- .lab(tz$levels); X <- .covs(self$data, o$covs); ok <- .cc(y, z, X); .lost(R, ok); y <- y[ok]; z <- z[ok]; X <- X[ok, , drop = FALSE]; n <- length(y)
        d <- data.frame(z, X); names(d) <- c("z", paste0("x", seq_len(ncol(X)))); f <- z ~ 1; f[[3]] <- Reduce(function(a, b) call("+", a, b), lapply(names(d)[-1], as.name)); att <- o$estimand == "ATT"; ps <- .ps(X, z)$fitted.values
        if (att && !o$replace && sum(z) * o$ratio > sum(1 - z)) .msg(R, "<p>짝지을 비교 집단이 모자란다. 비율을 줄이거나 '다시 쓰기'를 켜는 것을 생각해 보라.</p>")
        set.seed(o$seed); mt <- tryCatch(MatchIt::matchit(f, data = d, method = "nearest", distance = if (o$distance == "mahal") "mahalanobis" else "glm", link = "linear.logit", estimand = o$estimand, ratio = o$ratio, replace = o$replace, m.order = if (o$distance == "mahal") "data" else "largest", caliper = if (o$caliper > 0 && o$distance != "mahal") o$caliper else NULL),
            error = function(e) stop(paste0("매칭을 하지 못했습니다: ", conditionMessage(e)), call. = FALSE), warning = function(w) suppressWarnings(MatchIt::matchit(f, data = d, method = "nearest", distance = if (o$distance == "mahal") "mahalanobis" else "glm", link = "linear.logit", estimand = o$estimand, ratio = o$ratio, replace = o$replace, m.order = if (o$distance == "mahal") "data" else "largest", caliper = if (o$caliper > 0 && o$distance != "mahal") o$caliper else NULL)))
        w <- as.numeric(mt$weights); if (sum(w > 0 & z == 1) < 2) stop("짝을 찾은 사람이 너무 적습니다. 캘리퍼를 넓혀 보세요.", call. = FALSE)
        for (g in 1:0) { s <- z == g; R$nsize$addRow(2 - g, list(g = L[g + 1], all = sum(s), used = sum(s & w > 0), un = sum(s & w == 0), ess = sum(w[s])^2 / sum(w[s]^2))) }
        XX <- cbind(X, 성향점수 = ps); A <- .bal(XX, z); B <- .bal(XX, z, w); na <- function(v) if (is.na(v)) "" else v
        for (i in seq_len(nrow(A))) R$bal$addRow(i, list(var = A$var[i], b = A$smd[i], a = B$smd[i], vb = na(A$vr[i]), va = na(B$vr[i])))
        R$bal$setNote("s", paste0("표준화 평균차의 분모는 매칭 전 두 집단의 합동 표준편차이다. 매칭 뒤 절댓값이 0.1을 넘는 변수: ", .join(B$var[abs(B$smd) > .1 & B$var != "성향점수"]), "."))
        sup <- range(ps[z == 1]); s0 <- range(ps[z == 0]); R$bal$setNote("c", paste0("공통지지 밖의 인원(매칭 전): ", L[2], " ", sum(z == 1 & (ps < s0[1] | ps > s0[2])), "명, ", L[1], " ", sum(z == 0 & (ps < sup[1] | ps > sup[2])), "명."))
        k <- w > 0; cl <- if (o$replace) seq_len(n)[k] else as.character(mt$subclass)[k]; r0 <- .rob(y, cbind(z)); r1 <- .rob(y[k], cbind(z[k]), cl, w[k], "CR1"); r2 <- .rob(y[k], cbind(z, X)[k, , drop = FALSE], cl, w[k], "CR1")
        add <- function(i, nm, r) R$eff$addRow(i, c(list(name = nm), r[c("est", "se", "lo", "hi", "t", "p")])); add(1, "매칭 전 평균 차이", r0); add(2, "매칭 뒤 평균 차이", r1); add(3, "매칭 뒤 공변량 조정", r2)
        lost <- sum(z == (if (att) 1 else 0) & w == 0); R$eff$setNote("e", paste0("추정값 = ", L[2], " − ", L[1], ", 추정 대상 = ", if (att) "ATT" else "ATU", ". ", if (o$replace) "비교 대상을 되풀이해 썼으므로 가중 회귀의 강건 표준오차를 썼다." else "짝을 집락으로 본 강건 표준오차이다."))
        if (lost) R$eff$setNote("l", paste0("짝을 찾지 못한 ", if (att) L[2] else L[1], " 집단 ", lost, "명이 빠졌으므로, 결과는 짝을 찾은 사람의 효과이다."))
        R$lplot$setState(data.frame(var = A$var, b = A$smd, a = B$smd)); R$dplot$setState(list(ps = ps, z = z, w = w, L = L))
        .apa(self, list(list(tab = R$bal, title = "매칭 전후의 균형"), list(tab = R$eff, title = paste0(o$z, "이(가) ", o$dep, "에 미치는 효과"))),
            paste0(paste(o$covs, collapse = ", "), "을(를) 써서 ", if (o$distance == "mahal") "마할라노비스 거리를" else "로지스틱 회귀의 성향점수를", " 구하고 1:", o$ratio, " 최근접 매칭(", if (o$replace) "복원" else "비복원", if (o$caliper > 0 && o$distance != "mahal") paste0(", 캘리퍼 ", o$caliper, " 표준편차"), ")을 실시하였다. ", L[2], " 집단 ", sum(z), "명 가운데 ", sum(z == 1 & k), "명과 ", L[1], " 집단 ", sum(z == 0 & k), "명이 분석에 쓰였다. 공변량의 표준화 평균차는 절댓값으로 최대 ", .f(max(abs(A$smd[-nrow(A)]))), "에서 ", .f(max(abs(B$smd[-nrow(B)]))), "으로 줄었다. 매칭 뒤 공변량까지 조정한 효과는 ", .f(r2$est), "이었다(", .cit(r2), ", ", .pt(r2$p), ")."))
    },
    .lplot = function(image, ggtheme, theme, ...) { if (is.null(image$state)) return(FALSE); print(.love(image$state, ggtheme, "매칭 전", "매칭 뒤")); TRUE },
    .dplot = function(image, ggtheme, theme, ...) {
        s <- image$state; if (is.null(s)) return(FALSE); br <- seq(min(s$ps), max(s$ps), length.out = 26); d <- data.frame(ps = s$ps, g = factor(s$L[s$z + 1], levels = s$L), w = 1, k = "매칭 전"); e <- d; e$w <- s$w; e$k <- "매칭 뒤"; d <- rbind(d, e[e$w > 0, ]); d$k <- factor(d$k, levels = c("매칭 전", "매칭 뒤"))
        print(ggplot2::ggplot(d, ggplot2::aes(ps, weight = w)) + ggplot2::geom_histogram(breaks = br, fill = "grey75", colour = "grey30", linewidth = .3) + ggplot2::facet_grid(g ~ k, scales = "free_y") + ggplot2::labs(x = "성향점수", y = "인원(가중)") + ggtheme); TRUE
    }))
