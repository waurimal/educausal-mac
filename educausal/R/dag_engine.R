# 인과 그래프: 글 → 화살표, dagitty 계산, 그림
.dagParse <- function(code) {
    L <- trimws(sub("#.*$", "", unlist(strsplit(code, "[\n;]")))); L <- L[nzchar(L)]
    E <- NULL; pos <- list(); nodes <- character()
    for (l in L) {
        if (grepl("@", l, fixed = TRUE)) {
            p <- trimws(strsplit(l, "@", fixed = TRUE)[[1]]); xy <- suppressWarnings(as.numeric(strsplit(p[2], ",")[[1]]))
            if (length(xy) != 2 || anyNA(xy)) stop(paste0("위치를 읽을 수 없습니다: ", l, "  (예: ses @ 1, 1)"), call. = FALSE)
            pos[[p[1]]] <- xy; nodes <- c(nodes, p[1]); next
        }
        l <- gsub("\u2192", "->", gsub("\u2190", "<-", gsub("\u2194", "<->", l)))
        ops <- regmatches(l, gregexpr("<->|->|<-", l))[[1]]
        nm <- trimws(strsplit(gsub("<->|->|<-", "\001", l), "\001", fixed = TRUE)[[1]])
        nm <- gsub("^[\"'`]|[\"'`]$", "", nm)
        if (length(ops) == 0) { if (grepl(",", l)) stop(paste0("화살표를 읽을 수 없습니다: ", l), call. = FALSE); nodes <- c(nodes, nm); next }
        if (length(nm) != length(ops) + 1 || any(!nzchar(nm))) stop(paste0("화살표를 읽을 수 없습니다: ", l), call. = FALSE)
        for (i in seq_along(ops)) {
            a <- nm[i]; b <- nm[i + 1]
            if (a == b) stop(paste0("자기 자신을 가리키는 화살표가 있습니다: ", l), call. = FALSE)
            E <- rbind(E, switch(ops[i], "->" = c(a, b, "->"), "<-" = c(b, a, "->"), "<->" = c(a, b, "<->")))
        }
        nodes <- c(nodes, nm)
    }
    if (is.null(E)) return(NULL)
    E <- E[!duplicated(apply(E, 1, paste, collapse = "\001")), , drop = FALSE]
    nodes <- unique(nodes)
    bad <- setdiff(names(pos), c(E[, 1], E[, 2]))
    if (length(bad)) stop(paste0("위치만 있고 화살표가 없는 변수입니다: ", .join(bad)), call. = FALSE)
    list(nodes = nodes, edges = E, pos = pos)
}
# 이름에 한글이 있어도 되도록 안에서는 v1, v2, …로 바꾸어 계산한다
.dagMake <- function(o, need = TRUE) {
    if (is.null(o$code) || !nzchar(trimws(o$code))) return(NULL)
    g <- .dagParse(o$code); if (is.null(g)) return(NULL)
    id <- stats::setNames(paste0("v", seq_along(g$nodes)), g$nodes)
    chk <- function(v, what) { b <- setdiff(v, g$nodes); if (length(b)) stop(paste0(what, "가 그래프에 없습니다: ", .join(b)), call. = FALSE); v }
    g$x <- chk(.split(o$treat), "처치 변수"); g$y <- chk(.split(o$outcome), "결과 변수"); g$u <- chk(.split(o$latent), "관찰하지 못한 변수")
    if (length(g$x) > 1 || length(g$y) > 1) stop("처치 변수와 결과 변수는 하나씩만 적으세요.", call. = FALSE)
    if (length(g$x) && identical(g$x, g$y)) stop("처치 변수와 결과 변수가 같습니다.", call. = FALSE)
    if (length(intersect(c(g$x, g$y), g$u))) stop("처치와 결과는 관찰한 변수여야 합니다.", call. = FALSE)
    g$id <- id; g$nm <- stats::setNames(names(id), id)
    E <- g$edges
    g$dg <- dagitty::dagitty(paste0("dag{", paste(id, collapse = ";"), ";", paste(id[E[, 1]], E[, 3], id[E[, 2]], collapse = ";"), "}"))
    if (!dagitty::isAcyclic(g$dg)) stop("화살표가 되돌아오는 순환이 있습니다. 인과 그래프에는 순환이 없어야 합니다.", call. = FALSE)
    if (length(g$u)) dagitty::latents(g$dg) <- unname(id[g$u])
    g
}
.dagSets <- function(g, effect = "total") {
    s <- dagitty::adjustmentSets(g$dg, unname(g$id[g$x]), unname(g$id[g$y]), type = "minimal", effect = effect)
    s <- lapply(s, function(v) sort(unname(g$nm[unlist(v)])))
    s[order(lengths(s), vapply(s, paste, "", collapse = ","))]
}
.dagCI <- function(g) lapply(dagitty::impliedConditionalIndependencies(g$dg), function(i)
    list(x = unname(g$nm[i$X]), y = unname(g$nm[i$Y]), z = unname(g$nm[unlist(i$Z)])))
.dagPaths <- function(g, cond = character()) {
    X <- unname(g$id[g$x]); Y <- unname(g$id[g$y])
    a <- dagitty::paths(g$dg, X, Y, limit = 200)
    if (!length(a$paths)) return(NULL)
    b <- if (length(cond)) dagitty::paths(g$dg, X, Y, Z = unname(g$id[cond]), limit = 200)$open else a$open
    causal <- !grepl("<-", a$paths, fixed = TRUE)
    nice <- function(p) { t <- strsplit(p, " ")[[1]]; k <- t %in% names(g$nm); t[k] <- g$nm[t[k]]; gsub("->", "\u2192", gsub("<-", "\u2190", gsub("<->", "\u2194", paste(t, collapse = " "), fixed = TRUE), fixed = TRUE), fixed = TRUE) }
    d <- data.frame(path = vapply(a$paths, nice, ""), causal = causal, raw = a$open, con = b, stringsAsFactors = FALSE)
    d[order(!d$causal, nchar(d$path)), ]
}
.dagRole <- function(g, v) {
    D <- function(a) setdiff(unname(g$nm[dagitty::descendants(g$dg, unname(g$id[a]))]), a)
    An <- function(a) setdiff(unname(g$nm[dagitty::ancestors(g$dg, unname(g$id[a]))]), a)
    x <- g$x; y <- g$y
    if (v %in% c(x, y)) return("처치 또는 결과 자신")
    if (v %in% D(x) && v %in% An(y)) return("매개변수: 총효과의 일부를 없앤다")
    if (v %in% D(x) && v %in% D(y)) return("처치와 결과의 공통 결과(충돌변수 또는 그 후손): 편향을 만든다")
    if (v %in% D(x)) return("처치의 결과: 통제하지 않는 것이 원칙")
    if (v %in% D(y)) return("결과의 후손: 편향을 만든다")
    # 처치를 거치지 않고도 결과에 이르는 조상이면 혼입변수
    ax <- v %in% An(x); g2 <- g$edges[g$edges[, 1] != x & g$edges[, 2] != x, , drop = FALSE]
    r <- v; repeat { n <- unique(c(r, g2[g2[, 3] == "->" & g2[, 1] %in% r, 2])); if (length(n) == length(r)) break; r <- n }
    ay <- y %in% r
    if (ax && ay) return("혼입변수(공통 원인)")
    if (ax) return("처치에만 영향: 통제해도 혼입이 줄지 않는다")
    if (ay) return("결과에만 영향: 추정이 정밀해진다")
    "그 밖의 변수(충돌변수일 수 있으므로 경로 표를 확인)"
}
.dagLayout <- function(g) {
    n <- g$nodes; E <- g$edges[g$edges[, 3] == "->", , drop = FALSE]; lay <- stats::setNames(rep(0, length(n)), n)
    for (k in seq_along(n)) for (i in seq_len(nrow(E))) lay[E[i, 2]] <- max(lay[E[i, 2]], lay[E[i, 1]] + 1)
    y <- lay * 0
    for (l in unique(lay)) { w <- n[lay == l]; w <- w[order(w %in% c(g$x, g$y))]; y[w] <- (length(w) + 1) / 2 - seq_along(w) + if (length(w) == 1 && !w %in% c(g$x, g$y)) .8 else 0 }
    P <- data.frame(name = n, x = unname(lay) * 1.2, y = unname(y), stringsAsFactors = FALSE)
    for (v in names(g$pos)) P[P$name == v, c("x", "y")] <- g$pos[[v]]
    P
}
.dagPlot <- function(g, cond = character(), ggtheme = NULL, undirected = NULL) {
    P <- .dagLayout(g); rownames(P) <- P$name
    chars <- vapply(P$name, function(s) sum(ifelse(utf8ToInt(s) > 255, 2, 1)), 0); hw <- stats::setNames(.17 * chars + .25, P$name); hh <- .42
    # 위치를 적지 않은 상자가 다른 상자와 겹치면 위나 아래로 옮긴다(처치와 결과는 그대로 둔다). 겹침과 상자를 뚫고 지나는 화살표가 가장 적은 자리를 고른다
    free <- setdiff(P$name, c(names(g$pos), g$x, g$y)); E <- g$edges
    bad <- function(P) {
        x <- stats::setNames((P$x - min(P$x)) / max(diff(range(P$x)), 1) * 10, P$name); y <- stats::setNames((P$y - min(P$y)) / max(diff(range(P$y)), .8) * 6, P$name)
        U <- utils::combn(P$name, 2); hit <- abs(x[U[1, ]] - x[U[2, ]]) < hw[U[1, ]] + hw[U[2, ]] + .5 & abs(y[U[1, ]] - y[U[2, ]]) < 2 * hh + .2
        thru <- sum(vapply(seq_len(nrow(E)), function(i) { s <- seq(0, 1, .02); px <- x[[E[i, 1]]] + s * (x[[E[i, 2]]] - x[[E[i, 1]]]); py <- y[[E[i, 1]]] + s * (y[[E[i, 2]]] - y[[E[i, 1]]])
            sum(vapply(setdiff(P$name, E[i, 1:2]), function(v) any(abs(px - x[[v]]) < hw[[v]] + .1 & abs(py - y[[v]]) < hh + .1), NA)) }, 0))
        list(pair = U[, hit, drop = FALSE], n = sum(hit), score = 10 * sum(hit) + thru)
    }
    if (nrow(P) > 1) for (k in seq_len(2 * nrow(P))) {
        now <- bad(P); v <- intersect(as.vector(now$pair), free); if (!now$n || !length(v)) break
        best <- NULL; bs <- now$score
        for (w in v) for (d in c(.8, -.8, 1.6, -1.6)) { Q <- P; Q[w, "y"] <- Q[w, "y"] + d; s <- bad(Q)$score + abs(d) / 10; if (s < bs) { bs <- s; best <- Q } }
        if (is.null(best)) break
        P <- best
    }
    rx <- max(diff(range(P$x)), 1); ry <- max(diff(range(P$y)), .8)
    # 화면 비율에 맞춘 좌표에서 상자 가장자리까지만 화살표를 긋는다
    W <- 10; H <- 6; X <- (P$x - min(P$x)) / rx * W; Y <- (P$y - min(P$y)) / ry * H
    if (diff(range(P$y)) == 0) Y <- Y + H / 2
    names(X) <- names(Y) <- P$name
    S <- do.call(rbind, lapply(seq_len(nrow(g$edges)), function(i) {
        a <- g$edges[i, 1]; b <- g$edges[i, 2]; dx <- X[[b]] - X[[a]]; dy <- Y[[b]] - Y[[a]]; L <- sqrt(dx^2 + dy^2)
        cut <- function(v) min(if (dx == 0) Inf else (hw[[v]] + .08) / abs(dx), if (dy == 0) Inf else (hh + .08) / abs(dy))
        o <- setdiff(P$name, c(a, b)); t <- vapply(o, function(v) ((X[[v]] - X[[a]]) * dx + (Y[[v]] - Y[[a]]) * dy) / L^2, 0)
        dd <- abs((X[o] - X[[a]]) * dy - (Y[o] - Y[[a]]) * dx) / L
        ta <- cut(a); tb <- 1 - cut(b)
        data.frame(x = X[[a]] + ta * dx, y = Y[[a]] + ta * dy, xend = X[[a]] + tb * dx, yend = Y[[a]] + tb * dy, type = g$edges[i, 3], bend = any(t > .02 & t < .98 & dd < .6))
    }))
    N <- data.frame(x = X, y = Y, name = P$name, hw = hw, kind = ifelse(P$name %in% g$u, "u", ifelse(P$name %in% c(g$x, g$y), "xy", "o")), cond = P$name %in% cond)
    ar <- function(e) grid::arrow(length = grid::unit(.13, "inches"), type = "closed", ends = e)
    p <- ggplot2::ggplot()
    for (ty in c("->", "<->", "--")) for (bd in c(FALSE, TRUE)) {
        s <- S[S$type == ty & S$bend == bd, ]; if (!nrow(s)) next
        m <- ggplot2::aes(x = x, y = y, xend = xend, yend = yend); a <- if (ty == "--") NULL else ar(if (ty == "->") "last" else "both"); lt <- if (ty == "<->") 2 else 1
        p <- p + if (bd) ggplot2::geom_curve(m, data = s, curvature = .28, arrow = a, linetype = lt, linewidth = .6, arrow.fill = "black") else
            ggplot2::geom_segment(m, data = s, arrow = a, linetype = lt, linewidth = .6, arrow.fill = "black")
    }
    N$fill <- ifelse(N$kind == "xy", "grey82", "white"); N$lty <- ifelse(N$kind == "u", 2, 1); N$lwd <- ifelse(N$cond, 1.5, .5)
    p + ggplot2::geom_rect(ggplot2::aes(xmin = x - hw, xmax = x + hw, ymin = y - hh, ymax = y + hh), data = N, fill = N$fill, colour = "black", linetype = N$lty, linewidth = N$lwd) +
        ggplot2::geom_text(ggplot2::aes(x = x, y = y, label = name), data = N, size = 4.4) +
        ggplot2::coord_cartesian(xlim = c(-max(hw) - .3, W + max(hw) + .3), ylim = c(-1, H + 1), clip = "off") + ggplot2::theme_void()
}
.ecErr <- function(self, e) { self$results$msg$setContent(paste0("<p style='color:#a33'>", .esc(conditionMessage(e)), "</p>")); self$results$msg$setVisible(TRUE) }
.ecMsg <- function(self, s) { self$results$msg$setContent(paste0("<p>", s, "</p>")); self$results$msg$setVisible(TRUE) }
