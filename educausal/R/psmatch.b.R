psmatchClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("psmatchClass", inherit = psmatchBase, private = list(
    .run = function() {
        o <- self$options; R <- self$results; if (is.null(o$dep) || is.null(o$z) || !length(o$covs)) return()
        y <- .num(self$data[[o$dep]]); tz <- .trt(self$data[[o$z]]); z <- tz$z; L <- .lab(tz$levels); X <- .covs(self$data, o$covs); ml <- !is.null(o$cluster); cl <- if (ml) as.character(self$data[[o$cluster]]) else rep("1", length(y)); ok <- .cc(y, z, X, cl); lostn <- sum(!ok); y <- y[ok]; z <- z[ok]; X <- X[ok, , drop = FALSE]; cl <- cl[ok]
        ms <- character(); if (lostn) ms <- paste0("결측이 있는 ", lostn, "명을 빼고 ", sum(ok), "명으로 분석하였다."); unit <- "명"; up <- FALSE; ct <- list()
        if (ml) { I <- .clinfo(z, cl); if (I$G < 4) stop("군집이 너무 적습니다. 학교나 학급의 번호를 넣었는지 확인하세요.", call. = FALSE); if (length(I$n) && all(I$n == 1)) stop("군집마다 한 명뿐입니다. 군집 변수에 학생 번호를 넣지 않았는지 확인하세요.", call. = FALSE); pr <- round(range(I$m) * 100)
            ct <- list("군집 수" = paste0(I$G, "개"), "처치와 비교가 모두 있는 군집" = paste0(length(I$mix), "개"), "군집의 크기" = paste0(min(I$n), "~", max(I$n), "명")); icc <- .icc(y, cl); up <- !length(I$mix)
            if (up) { ct[["분석 단위"]] <- "군집(처치가 군집에 통째로 주어짐)"; ms <- c(ms, paste0("한 군집 안에서는 모두 처치를 받았거나 모두 받지 않았다. 군집마다 평균을 내어 ", I$G, "개의 군집끼리 짝지었다. 성향점수 모형과 짝을 찾는 범위의 설정은 쓰지 않는다."))
                M <- .clmean(cbind(y, z, X), cl); y <- M[, 1]; z <- as.integer(round(M[, 2])); X <- M[, -(1:2), drop = FALSE]; cl <- rownames(M); names(y) <- NULL; rownames(X) <- NULL; unit <- "개 군집"
            } else ct[["군집마다 처치를 받은 비율"]] <- paste0(pr[1], "~", pr[2], "%")
            ct[["결과 변수의 급내상관(ICC)"]] <- .f(icc) }
        st <- ml && !up; att <- o$estimand == "ATT"; foc <- if (att) 1 else 0
        if (st) { if (I$G < 20) ms <- c(ms, paste0("군집이 ", I$G, "개뿐이어서 표준오차와 신뢰구간을 믿기 어렵다."))
            if (o$psmodel == "fixed" && length(I$mix) < I$G) { k <- cl %in% I$mix; ms <- c(ms, paste0("고정효과 모형에서는 처치나 비교 한쪽만 있는 군집 ", I$G - length(I$mix), "개(", sum(!k), "명)의 성향점수를 구할 수 없어 뺐다.")); y <- y[k]; z <- z[k]; X <- X[k, , drop = FALSE]; cl <- cl[k] }
            else if (o$scope == "within" && length(I$mix) < I$G) ms <- c(ms, paste0("처치나 비교 한쪽만 있는 군집 ", I$G - length(I$mix), "개에서는 짝을 찾을 수 없다.")) }
        n <- length(y); d <- data.frame(z, X); names(d) <- c("z", paste0("x", seq_len(ncol(X)))); f <- z ~ 1; f[[3]] <- Reduce(function(a, b) call("+", a, b), lapply(names(d)[-1], as.name)); mah <- o$distance == "mahal"
        if (!st || o$psmodel == "none") { P <- .ps(X, z); ps <- as.numeric(P$fitted.values); eta <- stats::qlogis(pmin(pmax(ps, 1e-12), 1 - 1e-12)) } else { g <- match(cl, unique(cl)); lam <- 0
            if (o$psmodel == "random") { tau <- .tau(X, z, g); lam <- 1 / tau^2; ct[["성향점수 모형의 군집 표준편차(로짓)"]] <- .f(tau) }; q <- .pirls(X, z, g, lam); ps <- q$p; eta <- q$eta }
        if (att && !o$replace && sum(z) * o$ratio > sum(1 - z)) ms <- c(ms, "짝지을 비교 집단이 모자란다. 비율을 줄이거나 '다시 쓰기'를 켜는 것을 생각해 보라.")
        set.seed(o$seed); od <- if (mah) "data" else "largest"
        if (st) { d$cl <- cl; mt <- .mlmatch(d, eta, foc, o$caliper, o$ratio, o$replace, od, o$scope, mah, f, o$estimand); w <- mt$w; sub <- mt$sub; ct[["같은 군집에서 찾은 짝"]] <- paste0(.f(100 * mt$same, 1), "%")
        } else { mt <- tryCatch(MatchIt::matchit(f, data = d, method = "nearest", distance = if (mah) "mahalanobis" else "glm", link = "linear.logit", estimand = o$estimand, ratio = o$ratio, replace = o$replace, m.order = od, caliper = if (o$caliper > 0 && !mah) o$caliper else NULL),
            error = function(e) stop(paste0("매칭을 하지 못했습니다: ", conditionMessage(e)), call. = FALSE), warning = function(w) suppressWarnings(MatchIt::matchit(f, data = d, method = "nearest", distance = if (mah) "mahalanobis" else "glm", link = "linear.logit", estimand = o$estimand, ratio = o$ratio, replace = o$replace, m.order = od, caliper = if (o$caliper > 0 && !mah) o$caliper else NULL)))
            w <- as.numeric(mt$weights); sub <- as.character(mt$subclass) }
        if (length(ms)) .msg(R, paste0("<p>", ms, "</p>", collapse = "")); if (sum(w > 0 & z == 1) < 2) stop("짝을 찾은 사람이 너무 적습니다. 캘리퍼를 넓혀 보세요.", call. = FALSE)
        for (g in 1:0) { s <- z == g; R$nsize$addRow(2 - g, list(g = L[g + 1], all = sum(s), used = sum(s & w > 0), un = sum(s & w == 0), ess = sum(w[s])^2 / sum(w[s]^2))) }
        if (up) R$nsize$setNote("u", "학생이 아니라 군집의 수이다.")
        XX <- cbind(X, if (st) .clbal(X, cl), 성향점수 = ps); A <- .bal(XX, z); B <- .bal(XX, z, w); na <- function(v) if (is.na(v)) "" else v
        for (i in seq_len(nrow(A))) R$bal$addRow(i, list(var = A$var[i], b = A$smd[i], a = B$smd[i], vb = na(A$vr[i]), va = na(B$vr[i])))
        R$bal$setNote("s", paste0("표준화 평균차의 분모는 매칭 전 두 집단의 합동 표준편차이다. 매칭 뒤 절댓값이 0.1을 넘는 변수: ", .join(B$var[abs(B$smd) > .1 & B$var != "성향점수"]), "."))
        sup <- range(ps[z == 1]); s0 <- range(ps[z == 0]); R$bal$setNote("c", paste0("공통지지 밖의 ", if (up) "군집" else "인원", "(매칭 전): ", L[2], " ", sum(z == 1 & (ps < s0[1] | ps > s0[2])), if (up) "개, " else "명, ", L[1], " ", sum(z == 0 & (ps < sup[1] | ps > sup[2])), if (up) "개." else "명."))
        k <- w > 0; pair <- if (o$replace) seq_len(n)[k] else sub[k]; kd <- if (up && !o$replace) "CR2" else "CR1"; c2 <- NULL; if (st) { if (o$replace) pair <- cl[k] else c2 <- cl[k] }
        r0 <- if (st) .rob(y, cbind(z), cl, kind = "CR1") else .rob(y, cbind(z)); r1 <- .rob(y[k], cbind(z[k]), pair, w[k], kd, c2); r2 <- .rob(y[k], cbind(z, X)[k, , drop = FALSE], pair, w[k], kd, c2)
        add <- function(i, nm, r) R$eff$addRow(i, c(list(name = nm), r[c("est", "se", "lo", "hi", "t", "p")])); add(1, "매칭 전 평균 차이", r0); add(2, "매칭 뒤 평균 차이", r1); add(3, "매칭 뒤 공변량 조정", r2); same <- st && all(abs(w[k] - 1) < 1e-8); r3 <- NULL
        if (same) { m <- d[k, ]; m$y <- y[k]; m$cl <- factor(m$cl); names(m) <- sub("^z$", "zz", names(m)); h <- y ~ zz; h[[3]] <- Reduce(function(a, b) call("+", a, b), lapply(setdiff(names(m), c("y", "cl")), as.name)); q <- tryCatch(summary(nlme::lme(fixed = h, random = ~ 1 | cl, data = m, control = nlme::lmeControl(returnObject = TRUE, opt = "optim")))$tTable["zz", ], error = function(e) NULL)
            if (!is.null(q)) { r3 <- .ci(q[[1]], q[[2]], q[[3]]); add(4, "매칭 뒤 공변량 조정 + 다층모형(임의절편)", r3) } }
        lost <- sum(z == foc & w == 0); R$eff$setNote("e", paste0("추정값 = ", L[2], " − ", L[1], ", 추정 대상 = ", if (att) "ATT" else "ATU", ". ", if (st && o$replace) "비교 대상을 되풀이해 썼으므로 군집을 단위로 한 강건 표준오차를 썼다." else if (st) "짝과 군집을 함께 고려한 강건 표준오차이다. 다층모형은 그 모형의 표준오차이다." else if (up && o$replace) "군집 평균을 분석한 가중 회귀의 강건 표준오차이다." else if (up) "군집 평균을 분석하고 짝을 단위로 한 강건 표준오차(CR2)를 썼다. 군집마다 무게가 같은 효과이다." else if (o$replace) "비교 대상을 되풀이해 썼으므로 가중 회귀의 강건 표준오차를 썼다." else "짝을 군집으로 본 강건 표준오차이다."))
        if (st && !same) R$eff$setNote("m", "다층모형은 1:1로 짝짓고 다시 쓰지 않을 때만 보여 준다.")
        if (lost) R$eff$setNote("l", paste0("짝을 찾지 못한 ", if (att) L[2] else L[1], " 집단 ", lost, if (up) "개 군집이" else "명이", " 빠졌으므로, 결과는 짝을 찾은 ", if (up) "군집" else "사람", "의 효과이다."))
        if (ml) .cltab(R, ct); R$lplot$setState(data.frame(var = A$var, b = A$smd, a = B$smd)); R$dplot$setState(list(ps = ps, z = z, w = w, L = L)); na1 <- length(A$smd)
        how <- if (!st) "" else paste0(c(none = "", fixed = "군집 고정효과를 넣은 ", random = "군집의 임의절편을 넣은 ")[[o$psmodel]]); where <- if (!st) "" else c(all = "", within = "같은 군집 안에서 ", prefer = "같은 군집에서 먼저 찾고 없으면 다른 군집에서 찾는 방식으로 ")[[o$scope]]
        .apa(self, list(list(tab = R$bal, title = "매칭 전후의 균형"), list(tab = R$eff, title = paste0(o$z, "이(가) ", o$dep, "에 미치는 효과"))),
            paste0(if (up) paste0("처치가 군집에 통째로 주어졌으므로 군집 평균을 분석하였다. "), paste(o$covs, collapse = ", "), "을(를) 써서 ", if (mah) "마할라노비스 거리를" else paste0(how, "로지스틱 회귀의 성향점수를"), " 구하고 ", where, "1:", o$ratio, " 최근접 매칭(", if (o$replace) "복원" else "비복원", if (o$caliper > 0 && !mah) paste0(", 캘리퍼 ", o$caliper, " 표준편차"), ")을 실시하였다. ", L[2], " 집단 ", sum(z), unit, " 가운데 ", sum(z == 1 & k), if (up) "개와 " else "명과 ", L[1], " 집단 ", sum(z == 0 & k), if (up) "개가" else "명이", " 분석에 쓰였다. 공변량의 표준화 평균차는 절댓값으로 최대 ", .f(max(abs(A$smd[-na1]))), "에서 ", .f(max(abs(B$smd[-na1]))), "으로 줄었다. 매칭 뒤 공변량까지 조정한 효과는 ", .f(r2$est), "이었다(", .cit(r2), ", ", .pt(r2$p), ").", if (st) " 표준오차에는 같은 군집의 학생이 서로 닮은 점을 고려하였다."))
    },
    .lplot = function(image, ggtheme, theme, ...) { if (is.null(image$state)) return(FALSE); print(.love(image$state, ggtheme, "매칭 전", "매칭 뒤")); TRUE },
    .dplot = function(image, ggtheme, theme, ...) {
        s <- image$state; if (is.null(s)) return(FALSE); br <- seq(min(s$ps), max(s$ps), length.out = 26); d <- data.frame(ps = s$ps, g = factor(s$L[s$z + 1], levels = s$L), w = 1, k = "매칭 전"); e <- d; e$w <- s$w; e$k <- "매칭 뒤"; d <- rbind(d, e[e$w > 0, ]); d$k <- factor(d$k, levels = c("매칭 전", "매칭 뒤"))
        print(ggplot2::ggplot(d, ggplot2::aes(ps, weight = w)) + ggplot2::geom_histogram(breaks = br, fill = "grey75", colour = "grey30", linewidth = .3) + ggplot2::facet_grid(g ~ k, scales = "free_y") + ggplot2::labs(x = "성향점수", y = "인원(가중)") + ggtheme); TRUE
    }))
