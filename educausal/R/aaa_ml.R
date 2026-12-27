# 다층 자료의 성향점수(10·11장). 군집 절편을 넣은 회귀: lam = 0이면 고정효과, lam > 0이면 임의절편(벌점)
.pwls <- function(X, y, w, g, lam) {
    if (!ncol(X)) { u <- drop(rowsum(w * y, g)) / (drop(rowsum(w, g)) + lam); return(list(b = numeric(), u = u)) }
    A <- crossprod(X * w, X); B <- rowsum(X * w, g); D <- drop(rowsum(w, g)) + lam; r <- drop(crossprod(X, w * y)); v <- drop(rowsum(w * y, g))
    S <- A - crossprod(B, B / D); s <- r - drop(crossprod(B, v / D)); b <- numeric(ncol(X)); k <- which(diag(S) > 1e-8 * pmax(diag(A), 1e-300))
    if (length(k)) { q <- qr.coef(qr(S[k, k, drop = FALSE]), s[k]); q[is.na(q)] <- 0; b[k] <- q }
    list(b = b, u = drop(v - B %*% b) / D)
}
# 임의절편 모형에는 전체 절편을 넣고, 고정효과 모형에서는 군집의 절편이 그 몫을 한다
.mlx <- function(X, lam) { X <- sweep(X, 2, colMeans(X)); if (lam > 0) cbind(1, X) else X }
.pirls <- function(X, z, g, lam) {
    M <- .mlx(X, lam); e <- stats::qlogis((z + .5) / 2)
    for (i in 1:60) { p <- stats::plogis(e); w <- pmax(p * (1 - p), 1e-10); f <- .pwls(M, e + (z - p) / w, w, g, lam); n <- drop(M %*% f$b) + f$u[g]; n <- pmin(pmax(n, -30), 30); d <- max(abs(n - e)); e <- n; if (d < 1e-8) break }
    list(eta = e, p = stats::plogis(e), u = f$u)
}
# 임의절편의 표준편차: 라플라스 근사(lme4의 glmer에서 nAGQ = 0과 같은 값)
.tau <- function(X, z, g) {
    h <- function(t) { f <- .pirls(X, z, g, 1 / t^2); w <- f$p * (1 - f$p); -2 * sum(ifelse(z == 1, log(f$p), log1p(-f$p))) + sum(f$u^2) / t^2 + sum(log1p(t^2 * drop(rowsum(w, g)))) }
    max(stats::optimize(h, c(.01, 5), tol = 1e-4)$minimum, .01)
}
# 학생 단위 처치에서 한 군집에 두 집단이 다 있는지, 처치가 군집에 통째로 주어졌는지 살핀다
.clinfo <- function(z, cl) { m <- tapply(z, cl, mean); n <- as.numeric(table(cl)[names(m)]); list(m = m, n = n, G = length(m), mix = names(m)[m > 0 & m < 1]) }
.clmean <- function(M, cl) { s <- rowsum(as.matrix(M), cl); s / as.numeric(table(cl)[rownames(s)]) }
.icc <- function(y, cl) tryCatch({ v <- as.numeric(nlme::VarCorr(nlme::lme(y ~ 1, random = ~ 1 | cl, data = data.frame(y, cl = factor(cl)), control = nlme::lmeControl(returnObject = TRUE, opt = "optim")))[, "Variance"]); v[1] / sum(v) }, error = function(e) NA_real_)
.cltab <- function(R, rows) { for (i in seq_along(rows)) R$cltab$addRow(i, list(q = names(rows)[i], val = rows[[i]])); R$cltab$setVisible(TRUE) }
# 학교 평균도 균형표에 넣는다(군집 안에서 달라지는 변수만)
.clbal <- function(X, cl) { M <- .clmean(X, cl)[as.character(cl), , drop = FALSE]; k <- vapply(seq_len(ncol(X)), function(j) max(abs(X[, j] - M[, j])) > 1e-8, NA); colnames(M) <- paste0(colnames(X), "의 군집 평균"); rownames(M) <- NULL; M[, k, drop = FALSE] }
# 초점 집단(ATT = 처치)의 짝: 같은 군집에서 먼저 찾고(scope = within·prefer) 남은 사람은 다른 군집에서 찾는다
.mlmatch <- function(d, eta, foc, cal, ratio, replace, order, scope, mahal, f, estimand) {
    d$cl <- factor(d$cl); rownames(d) <- seq_len(nrow(d)); full <- if (mahal) NULL else eta; wid <- if (cal > 0 && !mahal) cal * stats::sd(eta) else NULL
    go <- function(i, within) { x <- d[i, ]; if (!any(x$z == 1) || !any(x$z == 0)) return(NULL)
        a <- list(f, data = x, method = "nearest", distance = if (mahal) "mahalanobis" else full[i], estimand = estimand, ratio = ratio, replace = replace, m.order = order, caliper = wid, std.caliper = FALSE); if (is.null(wid)) a$caliper <- a$std.caliper <- NULL; if (within) a$exact <- ~cl
        m <- tryCatch(suppressWarnings(do.call(MatchIt::matchit, a)), error = function(e) if (grepl("No (units|matches)|no units", conditionMessage(e))) NULL else stop(paste0("매칭을 하지 못했습니다: ", conditionMessage(e)), call. = FALSE))
        if (is.null(m)) return(NULL); mm <- m$match.matrix; r <- rep(as.integer(rownames(mm)), ncol(mm)); v <- as.integer(mm); k <- !is.na(v); data.frame(i = r[k], j = v[k]) }
    all <- seq_len(nrow(d)); P <- if (scope == "all") go(all, FALSE) else { keep <- d$cl %in% names(which(tapply(d$z, d$cl, function(v) length(unique(v))) == 2)); go(all[keep], TRUE) }
    if (scope == "prefer") { left <- d$z == foc & !all %in% P$i; pool <- d$z != foc & (replace | !all %in% P$j); if (any(left)) P <- rbind(P, go(all[left | pool], FALSE)) }
    if (is.null(P) || !nrow(P)) stop("짝을 찾은 사람이 없습니다. 캘리퍼를 넓히거나 짝을 찾는 범위를 바꿔 보세요.", call. = FALSE)
    w <- numeric(nrow(d)); w[unique(P$i)] <- 1; v <- tapply(1 / as.numeric(table(P$i)[as.character(P$i)]), P$j, sum); j <- as.integer(names(v)); w[j] <- v * length(j) / sum(v)
    s <- rep(NA_character_, nrow(d)); s[unique(P$i)] <- unique(P$i); if (!replace) s[P$j] <- P$i
    list(w = w, sub = s, same = mean(d$cl[P$i] == d$cl[P$j]))
}
# 군집을 통째로 뽑는 붓스트랩. 두 번 뽑힌 군집은 서로 다른 군집으로 본다
.bootcl <- function(f, g, reps, seed, k) { set.seed(seed); id <- split(seq_along(g), g); G <- length(id); n <- lengths(id)
    B <- vapply(seq_len(reps), function(i) { s <- sample.int(G, replace = TRUE); r <- tryCatch(f(unlist(id[s], use.names = FALSE), rep(seq_len(G), n[s])), error = function(e) NULL); if (is.null(r)) rep(NA_real_, k) else r }, numeric(k))
    matrix(B, nrow = k) }
