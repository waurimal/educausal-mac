# 준실험 공통: 계수가 여러 개인 강건 회귀, 고정효과 제거, 비음 최소제곱
.ols <- function(y, X, cl = NULL, absorbed = 0) {
    Q <- qr(X); keep <- sort(Q$pivot[seq_len(Q$rank)]); Z <- X[, keep, drop = FALSE]; n <- length(y); k <- ncol(Z) + absorbed; M <- solve(crossprod(Z)); b <- drop(M %*% crossprod(Z, y)); e <- drop(y - Z %*% b)
    if (is.null(cl)) { V <- M %*% crossprod(Z * e) %*% M * n / (n - k); df <- n - k } else { s <- rowsum(Z * e, as.character(cl)); G <- nrow(s); V <- M %*% crossprod(s) %*% M * G / (G - 1) * (n - 1) / (n - k); df <- G - 1 }
    list(b = b, V = V, e = e, df = df, keep = keep, n = n)
}
.wald <- function(b, V, df) { q <- length(b); f <- drop(t(b) %*% solve(V, b)) / q; list(f = f, q = q, df = df, p = stats::pf(f, q, df, lower.tail = FALSE)) }
.dm <- function(X, id) { X <- as.matrix(X); g <- match(id, unique(id)); X - (rowsum(X, g) / tabulate(g))[g, , drop = FALSE] }
.dum <- function(t, ref) { u <- setdiff(sort(unique(t)), ref); m <- vapply(u, function(k) as.numeric(t == k), numeric(length(t))); matrix(m, nrow = length(t), dimnames = list(NULL, u)) }
.chr <- function(x) if (is.null(x)) NULL else as.character(x)
# Lawson-Hanson 비음 최소제곱
.nnls <- function(A, b) { n <- ncol(A); x <- numeric(n); P <- rep(FALSE, n); w <- drop(crossprod(A, b)); tol <- 1e-10 * max(1, abs(w)); it <- 0
    while (any(!P) && max(w[!P]) > tol && it < 20 * n) { it <- it + 1; j <- which(!P)[which.max(w[!P])]; P[j] <- TRUE
        repeat { s <- numeric(n); v <- qr.coef(qr(A[, P, drop = FALSE]), b); v[is.na(v)] <- 0; s[P] <- v; if (all(s[P] > 0)) break; i <- P & s <= 0; a <- min(x[i] / (x[i] - s[i])); x <- x + a * (s - x); P[P & x <= 1e-12] <- FALSE; x[!P] <- 0; if (!any(P)) { s <- x; break } }
        x <- s; w <- drop(crossprod(A, b - A %*% x)) }
    x }
# 합이 1이고 음수가 아닌 가중치로 x1에 가장 가까운 평균: ||sum w (X0 - x1)||를 최소화
.simplexw <- function(X0, x1) { A <- X0 - x1; s <- sqrt(mean(A^2)); if (s < 1e-12) return(rep(1 / ncol(X0), ncol(X0))); u <- .nnls(rbind(A / s, 1), c(rep(0, nrow(A)), 1)); u / sum(u) }
.evplot <- function(d, xlab, ggtheme, ref = NULL) { d$post <- factor(d$post, levels = c("처치 전", "처치 뒤")); g <- ggplot2::ggplot(d, ggplot2::aes(x, est)) + ggplot2::geom_hline(yintercept = 0, colour = "grey55") + ggplot2::geom_errorbar(ggplot2::aes(ymin = lo, ymax = hi), width = .15) + ggplot2::geom_point(ggplot2::aes(shape = post), size = 3, fill = "white") + ggplot2::scale_shape_manual(values = c(`처치 전` = 21, `처치 뒤` = 16)) + ggplot2::labs(x = xlab, y = "추정값과 95% 신뢰구간", shape = NULL) + ggtheme + ggplot2::theme(legend.position = "top")
    if (!is.null(ref)) g <- g + ggplot2::geom_vline(xintercept = ref, linetype = 2, colour = "grey50"); g + ggplot2::scale_x_continuous(breaks = sort(unique(d$x))) }
