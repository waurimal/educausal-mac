dagClass <- if (requireNamespace('jmvcore', quietly = TRUE)) R6::R6Class("dagClass", inherit = dagBase, private = list(
    .run = function() {
        o <- self$options; R <- self$results
        for (k in c("ptab", "stab", "ctab", "itab", "dtab", "etab")) NULL
        R$ctab$setVisible(FALSE)
        g <- tryCatch(.dagMake(o), error = function(e) { .ecErr(self, e); NULL })
        if (is.null(g)) { if (!nzchar(trimws(o$code))) .ecMsg(self, "화살표를 적고 <b>실행</b>을 누르세요. 예) ses -&gt; program"); return() }
        cond <- .split(o$cond); bad <- setdiff(cond, g$nodes)
        if (length(bad)) return(.ecErr(self, simpleError(paste0("통제한 변수가 그래프에 없습니다: ", .join(bad)))))
        if (length(intersect(cond, c(g$x, g$y)))) return(.ecErr(self, simpleError("처치와 결과는 통제할 수 없습니다.")))
        if (length(intersect(cond, g$u))) return(.ecErr(self, simpleError("관찰하지 못한 변수는 통제할 수 없습니다.")))
        R$dplot$setState(list(g = g[c("nodes", "edges", "pos", "x", "y", "u")], cond = cond))
        both <- length(g$x) && length(g$y)
        if (!both) .ecMsg(self, "처치 변수와 결과 변수의 이름을 적으면 경로와 조정 집합을 보여 줍니다.")
        if (both && o$paths) {
            P <- .dagPaths(g, cond)
            if (is.null(P)) R$ptab$setNote("n", "처치와 결과를 잇는 경로가 없다.")
            else for (i in seq_len(nrow(P))) R$ptab$addRow(i, list(path = P$path[i], kind = if (P$causal[i]) "인과 경로" else "비인과 경로", raw = if (P$raw[i]) "열림" else "막힘", con = if (P$con[i]) "열림" else "막힘"))
            R$ptab$setNote("c", paste0("통제한 변수: ", .join(cond), ". 열린 비인과 경로가 남아 있으면 처치와 결과의 관련성에 편향이 섞인다."))
        }
        if (both && o$sets) {
            s <- .dagSets(g, o$effect)
            if (!length(s)) R$stab$setNote("n", "관찰한 변수를 통제하는 것만으로는 이 효과를 식별할 수 없다.")
            for (i in seq_along(s)) R$stab$addRow(i, list(no = i, set = if (length(s[[i]])) .join(s[[i]]) else "없음(통제하지 않아도 됨)"))
            if (length(cond)) {
                ok <- dagitty::isAdjustmentSet(g$dg, unname(g$id[cond]), unname(g$id[g$x]), unname(g$id[g$y]))
                R$stab$setNote("ok", paste0("통제한 변수(", .join(cond), ")는 총효과를 식별하는 데 ", if (ok) "충분하다." else "알맞지 않다."))
            }
        }
        if (both && length(cond)) { R$ctab$setVisible(TRUE); for (v in cond) R$ctab$addRow(v, list(var = v, role = .dagRole(g, v))) }
        if (both && o$iv) {
            v <- dagitty::instrumentalVariables(g$dg, unname(g$id[g$x]), unname(g$id[g$y]))
            if (!length(v)) R$itab$setNote("n", "그래프에서 도구변수를 찾지 못했다.")
            for (i in seq_along(v)) R$itab$addRow(i, list(iv = unname(g$nm[v[[i]]$I]), z = .join(unname(g$nm[unlist(v[[i]]$Z)]))))
        }
        if (o$indep) {
            v <- .dagCI(g); if (!length(v)) R$dtab$setNote("n", "이 그래프에는 관찰한 변수만으로 검증할 수 있는 독립성이 없다.")
            for (i in seq_along(v)) R$dtab$addRow(i, list(no = i, ind = paste(v[[i]]$x, "\u22a5", v[[i]]$y), z = .join(v[[i]]$z)))
        }
        if (o$equiv) {
            if (any(g$edges[, 3] == "<->") || length(g$u)) R$etab$setNote("n", "관찰하지 못한 변수가 있는 그래프에서는 계산하지 않는다.")
            else {
                e <- dagitty::edges(dagitty::equivalenceClass(g$dg)); e <- e[e$e == "--", ]
                if (!nrow(e)) R$etab$setNote("n", "모든 화살표의 방향이 독립성 관계로 정해진다.")
                for (i in seq_len(nrow(e))) R$etab$addRow(i, list(edge = paste(g$nm[as.character(e$v[i])], "\u2014", g$nm[as.character(e$w[i])]), note = "방향을 바꾸어도 같은 독립성을 뜻하는 그래프가 있다"))
            }
        }
        if (both) { S <- .dagSets(g, o$effect); .apa(self, c(if (o$paths) list(list(tab = R$ptab, title = paste0(g$x, "와(과) ", g$y, "을(를) 잇는 경로"))), if (o$indep) list(list(tab = R$dtab, title = "그래프가 예측하는 조건부 독립성"))),
            if (length(S)) paste0("인과 그래프에서 ", g$x, "이(가) ", g$y, "에 미치는 ", if (o$effect == "total") "총효과" else "직접효과", "를 식별하는 최소 조정 집합은 ", paste0("{", vapply(S, function(v) if (length(v)) paste(v, collapse = ", ") else "공집합", ""), "}", collapse = ", "), "이었다. 이 결론은 그래프가 옳다는 가정에 달려 있으므로, 화살표를 넣거나 뺀 근거를 함께 적는다.") else paste0("이 그래프에서는 관찰한 변수를 통제하는 것만으로 ", g$x, "이(가) ", g$y, "에 미치는 효과를 식별할 수 없었다.", if (length(g$u)) paste0(" 관찰하지 못한 변수: ", .join(g$u), "."))) }
    },
    .dplot = function(image, ggtheme, theme, ...) { s <- image$state; if (is.null(s)) return(FALSE); print(.dagPlot(s$g, s$cond)); TRUE }))
