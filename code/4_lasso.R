source("code/functions.R")
suppressPackageStartupMessages(library(glmnet))

TW <- list(lights = c(2012, 2018), buildings = c(2016, 2018), ndvi = c(2012, 2018))

support <- function(X, m, k = 50) vapply(seq_len(ncol(X)), function(j) { z <- X[m, j]; t <- tabulate(match(z, unique(z))); sum(t) - max(t) >= k }, logical(1))
demean <- function(X, m, cols, f) {
  fi <- as.integer(factor(f)); n <- tabulate(fi)
  M <- matrix(0, sum(m), length(cols), dimnames = list(NULL, colnames(X)[cols]))
  for (k in seq_along(cols)) { z <- X[m, cols[k]]; M[, k] <- z - (rowsum(z, fi, reorder = TRUE)[, 1] / n)[fi] }
  M
}
plugin <- function(y, X, cl, c0 = 1.1, maxit = 50, tol = 1e-4) {
  n <- nrow(X); p <- ncol(X); lam <- 2 * c0 * sqrt(n) * qnorm(1 - 0.1 / log(n) / (2 * p))
  load <- function(e) { o <- numeric(p)
    for (b in split(seq_len(p), ceiling(seq_len(p) / 250))) { S <- rowsum(X[, b, drop = FALSE] * e, cl, reorder = FALSE); o[b] <- sqrt(colSums(S^2) / n) }
    o }
  top <- order(-abs(drop(cor(X, y))))[1:min(5, p)]
  e <- residuals(lm.fit(cbind(1, X[, top, drop = FALSE]), y)); psi <- load(e); sel <- integer(0); hist <- list(); conv <- FALSE
  for (it in seq_len(maxit)) {
    psi[psi <= 0] <- 1e-12
    fit <- glmnet(X, y, lambda = lam * sum(psi) / (2 * n * p), penalty.factor = psi, standardize = FALSE, intercept = TRUE, thresh = 1e-10)
    new <- which(as.numeric(coef(fit))[-1] != 0)
    e <- if (length(new)) residuals(lm.fit(cbind(1, X[, new, drop = FALSE]), y)) else y - mean(y)
    pn <- load(e); conv <- max(abs(pn - psi) / psi) < tol && setequal(new, sel)
    hist[[it]] <- sort(new); psi <- pn; sel <- new
    if (conv) break
  }
  k <- length(hist)
  if (!conv && k >= 2) sel <- sort(union(hist[[k]], hist[[k - 1]]))
  sel
}

SEL <- list(); RES <- list()
for (oc in OC) {
  d <- sample_cs(oc, "in25 == TRUE", TREAT)$d
  U <- unique(d[, .(unit, g, state, district)], by = "unit"); setkey(U, unit)
  W <- dcast(d[year %in% TW[[oc]]], unit ~ year, value.var = "y"); setkey(W, unit)
  pool <- fread(file.path(DATA, sprintf("pool_%s.csv.gz", oc))); setkey(pool, unit)
  stopifnot(identical(pool$unit, U$unit), identical(W$unit, U$unit))
  Xm <- as.matrix(pool[, -"unit"]); storage.mode(Xm) <- "double"
  m1 <- U$g == 0 | U$g > min(d$year); t1 <- as.numeric(U$g[m1] > 0)
  X1 <- demean(Xm, m1, which(support(Xm, m1)), U$state[m1]); t1 <- t1 - ave(t1, U$state[m1])
  X1 <- X1[, apply(X1, 2, sd) > 1e-10, drop = FALSE]
  s1 <- colnames(X1)[plugin(t1, X1, U$district[m1])]; rm(X1)
  m2 <- U$g == 0
  dy <- W[[as.character(TW[[oc]][2])]][m2] - W[[as.character(TW[[oc]][1])]][m2]
  X2 <- demean(Xm, m2, which(support(Xm, m2)), U$state[m2]); dy <- dy - ave(dy, U$state[m2])
  X2 <- X2[, apply(X2, 2, sd) > 1e-10, drop = FALSE]
  s2 <- colnames(X2)[plugin(dy, X2, U$district[m2])]; rm(X2)
  sel <- union(s1, s2)
  SEL[[oc]] <- data.table(outcome = oc, feature = sel, upgrading = sel %in% s1, trend = sel %in% s2)
  mg <- fread(file.path(DATA, sprintf("pool_missing_groups_%s.csv", oc)))
  full <- union(sel, mg$group[vapply(strsplit(mg$members, ";"), function(m) any(sel %in% m), logical(1))])
  xc <- pool[, c("unit", full), with = FALSE]
  RES[[oc]] <- cs(paste0("lasso_", oc), oc, "in25 == TRUE", TREAT, xcov = xc)
  if (oc == "lights") {
    RES$lt1 <- cs("lasso_lt1_lights", oc, "in25 == TRUE", paste(TREAT, "& poly_dist < 1"), xcov = xc)
    RES$ge1 <- cs("lasso_ge1_lights", oc, "in25 == TRUE", paste(TREAT, "& poly_dist >= 1"), xcov = xc)
  }
}
res <- rbindlist(lapply(RES, `[[`, "row"))
res[, `:=`(mbar_cons = sapply(RES, function(r) breakdown(r$hd, "cons")), mbar_after = sapply(RES, function(r) breakdown(r$hd, "ben")))]
fwrite(res, file.path(OUT, "lasso_cs.csv"))
fwrite(rbindlist(SEL), file.path(OUT, "lasso_selected.csv"))
